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
        (* Override the current stub implementation in OCamlFlat. *)
        simulate ~max_steps:5000 self#representation w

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
    end
end

