(*
 * TuringMachineGraphics.ml
 *
 * This file is part of the OFLAT app
 *
 * LEAFS project (partially supported by the OCaml Software Foundation) [2020/21]
 * FACTOR project (partially supported by the Tezos Foundation) [2019/20]
 *
 * NOVA LINCS - NOVA Laboratory for Computer Science and Informatics
 * Dept. de Informatica, FCT, Universidade Nova de Lisboa.
 *
 * This software is distributed under the terms of the GPLv3 license.
 * See the included LICENSE file for details.
 *
 * Written by (added for TM support) Cursor agent
 *)
 
open OCamlFlat
open BasicTypes
open Js_of_ocaml
open JS
open Cytoscape
open Lang

module rec TuringMachineGraphics : sig
  type transition = state * symbol * state * symbol * direction
  type transitions = transition set
  type t = TurMachTypes.t
  type tx = TurMachTypes.tx

  val modelDesignation : unit -> string

  class model :
    (t, tx) Arg.alternatives ->
      object
        method id : Entity.t
        method errors : string list
        method handleErrors : unit
        method toJSon : JSon.t
        method representation : t
        method representationx : tx
        method validate : unit
        method example : JSon.t

        method tracing : unit

        method accept : word -> bool
        method generate : int -> words

        method checkProperty : string -> bool
        method checkExercise : Exercise.exercise -> bool
        method checkExerciseFailures :
          Exercise.exercise -> words * words * properties

        method moduleName : string
        method xTypeName : string
        method xTypeDeclString : string
        method toDisplayString : string -> string

        (** UI helpers **)
        method numberStates : int
        method numberTransitions : int
        method drawExample : Cytoscape.cytoscape Js.t -> unit

        (** Editing helpers (graph-driven) **)
        method addNode : state -> TuringMachineGraphics.model
        method addInitialNode : state -> TuringMachineGraphics.model
        method addFinalNode : state -> TuringMachineGraphics.model
        method eliminateNode : state -> TuringMachineGraphics.model
        method changeToFinal : state -> TuringMachineGraphics.model
        method removeFinal : state -> TuringMachineGraphics.model
        method newTransition : transition -> TuringMachineGraphics.model
        method eliminateTransition : transition -> TuringMachineGraphics.model
        method renameState : state -> string -> TuringMachineGraphics.model

        (** Step-by-step evaluation (FA-like) **)
        val mutable position : int
        val mutable isOver : bool
        method isOver : bool
        method newSentence1 : string
        method startAccept : Cytoscape.cytoscape Js.t -> word -> unit
        method next : Cytoscape.cytoscape Js.t -> unit
        method back : Cytoscape.cytoscape Js.t -> unit

        (** State-evaluation over the TM state graph (FA-analogue) **)
        method reachable : state -> states
        method productive : states
        method getUsefulStates : states
        method getUselessStates : states
        method areAllStatesUseful : bool
        method cleanUselessStates1 : Cytoscape.cytoscape Js.t -> TuringMachineGraphics.model
        method productivePainting : Cytoscape.cytoscape Js.t -> unit
        method reachablePainting : Cytoscape.cytoscape Js.t -> unit
        method usefulPainting : Cytoscape.cytoscape Js.t -> unit
      end
end =
struct
  type transition = state * symbol * state * symbol * direction
  type transitions = transition set
  type t = TurMachTypes.t
  type tx = TurMachTypes.tx

  let modelDesignation () = "turing machine"

  let dir2str = function
    | L -> "L"
    | R -> "R"

  let tmLabel (read_symb : symbol) (write_symb : symbol) (d : direction) : string =
    (* Keep labels compact; merge-able across parallel edges. *)
    (symb2str read_symb) ^ "/" ^ (symb2str write_symb) ^ "," ^ (dir2str d)

  (* Combine TM transitions between the same (src,trg) into one edge label. *)
  let groupedEdgeLabels (trs : transitions) : (state * state * string) list =
    let table : ((state * state), string list) Hashtbl.t = Hashtbl.create 97 in
    Set.iter
      (fun (src, r, trg, w, d) ->
        let k = (src, trg) in
        let lbl = tmLabel r w d in
        let prev = match Hashtbl.find_opt table k with None -> [] | Some l -> l in
        Hashtbl.replace table k (lbl :: prev))
      trs;
    Hashtbl.fold
      (fun (src, trg) labels acc ->
        let labels = List.rev labels in
        let text = String.concat " ; " labels in
        (src, trg, text) :: acc)
      table
      []

  (* A minimal deterministic TM simulator (single tape, blank = '~').
     Acceptance: halts-and-accept when reaching an accept state.
     Rejection: no transition applicable, or max steps exceeded. *)
  let simulate ~(max_steps:int) (rep : t) (input : word) : bool =
    let blank = epsilon in
    let transitions_list = Set.toList rep.transitions in

    let rec find_transition (st:state) (read_symb:symbol) =
      (* Deterministic choice: first matching transition. *)
      List.find_opt (fun (s, r, _t, _w, _d) -> s = st && r = read_symb) transitions_list
    in

    (* tape zipper: left (reversed), head, right *)
    let init_head, init_right =
      match input with
      | [] -> (blank, [])
      | x :: xs -> (x, xs)
    in

    let rec step n (st:state) (left:symbol list) (head:symbol) (right:symbol list) =
      if n <= 0 then false
      else if Set.belongs st rep.acceptStates then true
      else
        match find_transition st head with
        | None -> false
        | Some (_s, _r, st', write_symb, dir) ->
            let head' = write_symb in
            begin match dir with
            | R ->
                let left' = head' :: left in
                let next_head, right' =
                  match right with
                  | [] -> (blank, [])
                  | x :: xs -> (x, xs)
                in
                step (n-1) st' left' next_head right'
            | L ->
                let right' = head' :: right in
                let next_head, left' =
                  match left with
                  | [] -> (blank, [])
                  | x :: xs -> (x, xs)
                in
                step (n-1) st' left' next_head right'
            end
    in
    step max_steps rep.initialState [] init_head init_right

  class model (arg : (t, tx) Arg.alternatives) =
    object (self)
      inherit TuringMachine.model arg as super

      method accept (w: word) : bool =
        (* Delegate to OCamlFlat's evaluator (halts in accept). *)
        super#accept w

      method generate (n:int) : words =
        (* Not implemented yet. *)
        ignore n; Set.empty

      method numberStates : int =
        Set.size self#representation.states

      method numberTransitions : int =
        Set.size self#representation.transitions

      method drawExample (cy : Cytoscape.cytoscape Js.t) : unit =
        (* Use FA-like conventions: "transparent" node for start arrow. *)
        Cytoscape.resetStyle cy Cytoscape.faStyle;
        Cytoscape.resetFaElems cy;
        (* Nodes *)
        Set.iter
          (fun st ->
            Cytoscape.addNode cy st
              (st = self#representation.initialState)
              (Set.belongs st self#representation.acceptStates))
          self#representation.states;
        (* Edges *)
        let edges = groupedEdgeLabels self#representation.transitions in
        List.iter
          (fun (src, trg, lbl) ->
            let edge_id = src ^ "_" ^ trg ^ "_tm" in
            Cytoscape.add_edge cy ~id:edge_id src trg lbl)
          edges

      method addNode (node: state) : TuringMachineGraphics.model =
        let rep: t = self#representation in
        new TuringMachineGraphics.model (Representation {
          alphabet = rep.alphabet;
          states = Set.add node rep.states;
          initialState = if rep.initialState = "" then node else rep.initialState;
          transitions = rep.transitions;
          acceptStates = rep.acceptStates
        })

      method addInitialNode (node: state) : TuringMachineGraphics.model =
        let rep: t = self#representation in
        new TuringMachineGraphics.model (Representation {
          alphabet = rep.alphabet;
          states = Set.add node rep.states;
          initialState = node;
          transitions = rep.transitions;
          acceptStates = rep.acceptStates
        })

      method addFinalNode (node: state) : TuringMachineGraphics.model =
        let rep: t = self#representation in
        new TuringMachineGraphics.model (Representation {
          alphabet = rep.alphabet;
          states = Set.add node rep.states;
          initialState = rep.initialState;
          transitions = rep.transitions;
          acceptStates = Set.add node rep.acceptStates
        })

      method changeToFinal (node: state) : TuringMachineGraphics.model =
        self#addFinalNode node

      method removeFinal (node: state) : TuringMachineGraphics.model =
        let rep: t = self#representation in
        new TuringMachineGraphics.model (Representation {
          alphabet = rep.alphabet;
          states = rep.states;
          initialState = rep.initialState;
          transitions = rep.transitions;
          acceptStates = Set.remove node rep.acceptStates
        })

      method eliminateNode (node: state) : TuringMachineGraphics.model =
        let rep: t = self#representation in
        let transitions =
          Set.filter (fun (s, _r, t, _w, _d) -> s <> node && t <> node) rep.transitions
        in
        let initialState = if rep.initialState = node then "" else rep.initialState in
        new TuringMachineGraphics.model (Representation {
          alphabet = rep.alphabet;
          states = Set.remove node rep.states;
          initialState;
          transitions;
          acceptStates = Set.remove node rep.acceptStates
        })

      method newTransition ((s, r, t, w, d) : transition) : TuringMachineGraphics.model =
        let rep: t = self#representation in
        let alphabet =
          rep.alphabet
          |> (fun a -> if r = epsilon then a else Set.add r a)
          |> (fun a -> if w = epsilon then a else Set.add w a)
        in
        new TuringMachineGraphics.model (Representation {
          alphabet;
          states = Set.add s (Set.add t rep.states);
          initialState = rep.initialState;
          transitions = Set.add (s, r, t, w, d) rep.transitions;
          acceptStates = rep.acceptStates
        })

      method eliminateTransition ((s, r, t, w, d) : transition) : TuringMachineGraphics.model =
        let rep: t = self#representation in
        new TuringMachineGraphics.model (Representation {
          alphabet = rep.alphabet;
          states = rep.states;
          initialState = rep.initialState;
          transitions = Set.remove (s, r, t, w, d) rep.transitions;
          acceptStates = rep.acceptStates
        })

      method renameState (state: state) (name: string) : TuringMachineGraphics.model =
        let rep: t = self#representation in
        let initialState = if state = rep.initialState then name else rep.initialState in
        let newStates = Set.remove state (Set.add name rep.states) in
        let newTransitions =
          Set.map (fun (s, r, t, w, d) ->
            let s' = if s = state then name else s in
            let t' = if t = state then name else t in
            (s', r, t', w, d)
          ) rep.transitions
        in
        let newAcceptStates = Set.map (fun s -> if s = state then name else s) rep.acceptStates in
        new TuringMachineGraphics.model (Representation {
          alphabet = rep.alphabet;
          states = newStates;
          initialState;
          transitions = newTransitions;
          acceptStates = newAcceptStates
        })

      (* ---------------- Step-by-step evaluation (FA-like) ---------------- *)

      val mutable position : int = 0
      val mutable isOver : bool = false
      val mutable steps : TuringMachine.config array = [||]
      val mutable lastOutcome : TuringMachine.outcome option = None
      val mutable tapeStr : string = ""

      method isOver : bool = isOver

      method newSentence1 : string = tapeStr

      method private paintCurrent (cy : Cytoscape.cytoscape Js.t) : unit =
        if Array.length steps = 0 then ()
        else (
          Cytoscape.resetStyle cy Cytoscape.faStyle;
          let cfg = steps.(position) in
          let st = TuringMachine.configState cfg in
          let color =
            if isOver then
              match lastOutcome with
              | Some TuringMachine.Accepted -> "#6ff0c4"
              | Some TuringMachine.Rejected -> "#ff6b81"
              | Some TuringMachine.DidNotHalt -> "#ffc46b"
              | None -> "#46e0ff"
            else "#46e0ff"
          in
          Cytoscape.paintNode cy st color
        )

      method startAccept (cy : Cytoscape.cytoscape Js.t) (w : word) : unit =
        (* Keep UI responsive: cap trace length. *)
        let max_steps = 1000 in
        position <- 0;
        isOver <- false;
        try
          let (outc, trace) = TuringMachine.evalWithTrace ~max_steps self#representation w in
          lastOutcome <- Some outc;
          steps <- Array.of_list trace;
          isOver <- (Array.length steps <= 1);
          tapeStr <-
            if Array.length steps = 0 then ""
            else TuringMachine.configTapeToString steps.(0);
          self#paintCurrent cy
        with _ ->
          (* Determinism/validation issues. *)
          steps <- [||];
          lastOutcome <- None;
          tapeStr <- "";
          isOver <- true;
          JS.alertStr "Could not start step-by-step evaluation. Check determinism and transitions."

      method next (cy : Cytoscape.cytoscape Js.t) : unit =
        if Array.length steps = 0 then
          JS.alertStr (Lang.i18nAlertNoMoreStates ())
        else if isOver then
          JS.alertStr (Lang.i18nAlertNoMoreStates ())
        else (
          position <- position + 1;
          if position >= Array.length steps - 1 then isOver <- true;
          tapeStr <- TuringMachine.configTapeToString steps.(position);
          self#paintCurrent cy
        )

      method back (cy : Cytoscape.cytoscape Js.t) : unit =
        if Array.length steps = 0 then
          JS.alertStr (Lang.i18nAlertArrivedInitial ())
        else (
          position <- position - 1;
          isOver <- false;
          if position < 0 then (
            position <- 0;
            JS.alertStr (Lang.i18nAlertArrivedInitial ())
          );
          tapeStr <- TuringMachine.configTapeToString steps.(position);
          self#paintCurrent cy
        )

      (* ---------------- State-evaluation over TM state graph ---------------- *)

      method private neighbours (st: state) : states =
        let trs = self#representation.transitions in
        let out = Set.filter (fun (s, _r, _t, _w, _d) -> s = st) trs in
        Set.map (fun (_s, _r, t, _w, _d) -> t) out

      method reachable (s: state) : states =
        let rec bfs (frontier: states) (visited: states) =
          if frontier = Set.empty then visited
          else
            let next = Set.flatMap (fun st -> self#neighbours st) frontier in
            let new_frontier = Set.diff next visited in
            bfs new_frontier (Set.union visited new_frontier)
        in
        bfs (Set.make [s]) (Set.make [s])

      method productive : states =
        (* states that can reach an accept state (reverse graph reachability) *)
        let trs = self#representation.transitions in
        let revNeighbours (st: state) : states =
          let inc = Set.filter (fun (_s, _r, t, _w, _d) -> t = st) trs in
          Set.map (fun (s, _r, _t, _w, _d) -> s) inc
        in
        let rec bfs (frontier: states) (visited: states) =
          if frontier = Set.empty then visited
          else
            let next = Set.flatMap revNeighbours frontier in
            let new_frontier = Set.diff next visited in
            bfs new_frontier (Set.union visited new_frontier)
        in
        bfs self#representation.acceptStates self#representation.acceptStates

      method getUsefulStates : states =
        Set.inter self#productive (self#reachable self#representation.initialState)

      method getUselessStates : states =
        Set.diff self#representation.states self#getUsefulStates

      method areAllStatesUseful : bool =
        Set.size self#getUselessStates = 0

      method cleanUselessStates1 (cy: Cytoscape.cytoscape Js.t) : TuringMachineGraphics.model =
        Cytoscape.resetStyle cy Cytoscape.faStyle;
        let useless = self#getUselessStates in
        Set.iter (fun st -> Cytoscape.paintNode cy st "#b49bff") useless;
        let useful = self#getUsefulStates in
        let rep = self#representation in
        let newTransitions =
          Set.filter (fun (s, r, t, w, d) ->
            Set.belongs s useful && Set.belongs t useful
          ) rep.transitions
        in
        let newAccept = Set.inter rep.acceptStates useful in
        new TuringMachineGraphics.model (Representation {
          alphabet = rep.alphabet;
          states = useful;
          initialState = rep.initialState;
          transitions = newTransitions;
          acceptStates = newAccept
        })

      method productivePainting (cy: Cytoscape.cytoscape Js.t) : unit =
        Cytoscape.resetStyle cy Cytoscape.faStyle;
        Set.iter (fun st -> Cytoscape.paintNode cy st "#ffc46b") self#productive

      method reachablePainting (cy: Cytoscape.cytoscape Js.t) : unit =
        Cytoscape.resetStyle cy Cytoscape.faStyle;
        Set.iter (fun st -> Cytoscape.paintNode cy st "#ffe45e") (self#reachable self#representation.initialState)

      method usefulPainting (cy: Cytoscape.cytoscape Js.t) : unit =
        Cytoscape.resetStyle cy Cytoscape.faStyle;
        Set.iter (fun st -> Cytoscape.paintNode cy st "#b49bff") self#getUsefulStates
    end
end

