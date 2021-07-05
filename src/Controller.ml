(*
 * Controller.ml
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
 *  Written by Rita Macedo
 *)

(* 
 * Description: Controller component of the application.
 *)


open OCamlFlat
open BasicTypes
open Js_of_ocaml
open JS
open Graphics
open FiniteAutomatonGraphics
open RegularExpressionGraphics
open Lang
open Listeners
open HtmlPageClient
open StateVariables
open String

module Controller: sig 
  val defineRegularExpression: RegularExpressionGraphics.model -> unit
  val startGraph: unit -> unit

  val addNode: state -> unit
  val createTransition: state * symbol * state -> unit
  val addFinalNode: state -> unit
  val addInitialNode: state -> unit
  val eliminateTransition: state * symbol * state -> unit
  val turnFinalNode: state -> unit
  val removeFinalNode: state -> unit
  val eliminateNode: state -> unit 

  val getWords: int -> unit
  val accept: string -> unit
  val startStep: string -> unit
  val nextStep: unit -> unit
  val backStep: unit -> unit
  val acceptRegularExpression: string -> unit

  val getNewSentence: unit -> Js.js_string Js.t

  val automatonToRegExp: unit -> unit
  val fromExpressionToAutomaton: unit -> unit

  val printErrors: unit -> unit

  val about: unit -> unit 
  val feedback: unit -> unit

  val getAutomaton: unit -> string
  val createFromLearn: Js_of_ocaml.Js.js_string Js_of_ocaml.Js.t -> unit

end 
=
  struct
    let listColors = [|"Red"; "Yellow"; "Cyan"; "Green"; "Indigo"; "Blue"; "Magenta"; "Sienna"; "Violet"; "Orange"; "Lime"; "Teal"; "SteelBlue"; "Silver"; "Olive"; "Salmon"; "Crimson"; "Purple"; "DarkKhaki"; "PowderBlue"|]
    let listColorsBig: string array ref = ref [||];;

    Listeners.closeRightListener := 
      fun () -> HtmlPageClient.oneBox();
                StateVariables.cleanCy2Type ();
                HtmlPageClient.clearBox2();
                if (StateVariables.getCy1Type() = StateVariables.getAutomatonType()) then
                  Graphics.resetStyle();;

    Listeners.defineInformationBoxListener :=
      fun () -> (let automaton = StateVariables.returnAutomata() in 
      HtmlPageClient.defineInformationBoxAutomaton();
      let deter = automaton#isDeterministic in 
        HtmlPageClient.getDeterminim deter;
      let min = automaton#isMinimized in 
        HtmlPageClient.getMinimism min;
      let useful = automaton#areAllStatesUseful in
      let uStates = automaton#getUselessStates in 
        HtmlPageClient.getHasUselessStates useful uStates;
      let nStates = automaton#numberStates in 
        HtmlPageClient.getNumberStates nStates;
      let nTransitions = automaton#numberTransitions in
        HtmlPageClient.getNumberTransitions nTransitions);;

    let startGraph () =
      StateVariables.changeCy1ToAutomaton();
      if StateVariables.getCy2Type() <> StateVariables.getEnumerationType() then
        (HtmlPageClient.oneBox();
        HtmlPageClient.defineMainTitle (StateVariables.getCy1Type()));
      HtmlPageClient.clearBox1();
      HtmlPageClient.disableButtons (StateVariables.getCy1Type());
      HtmlPageClient.enableAllButtons (StateVariables.getCy1Type());
      Graphics.destroyGraph ();
      HtmlPageClient.putCyAutomataButtons();
      HtmlPageClient.closeBoxRegex ();
      Graphics.startGraph ();
      let example = new FiniteAutomatonGraphics.model (Representation {
        alphabet = Set.empty;
        states = Set.make ["START"]; 
        initialState = "START";
        transitions = Set.empty;
        acceptStates = Set.empty
      }) in 
      StateVariables.changeAutomata example;
      (StateVariables.returnAutomata())#drawExample;
      !Listeners.defineInformationBoxListener()

    let cut s = (String.get s 0, String.sub s 1 ((String.length s)-1))

    let rec stringAsList s =
        if s = "" then []
        else
            let (x,xs) = cut s in
                x::stringAsList xs
    
    let rec changeQuotation l1  =
      match l1 with
        [] -> []
        | x::xs -> ((*if x == '"' then [(String.get "'" 0)] 
                  else*) if x == '\n' then [' '] 
                  else [x]) @ changeQuotation xs

      let rec find x lst =
        match lst with
          | [] -> 0
          | h :: t -> if x = h then 0 else 1 + find x t

    let getAutomaton () =
      if StateVariables.getCy1Type() = FiniteAutomaton.modelDesignation then
        (StateVariables.returnAutomata())#toDisplayString "solution"
      else 
        (StateVariables.returnRe())#toDisplayString "solution"
      (*let test = stringAsList blah in
      let b = changeQuotation test in
      String.concat "" (List.map (String.make 1) b)*)


    let defineExample example =
      StateVariables.changeCy1ToAutomaton();
      if StateVariables.getCy2Type() <> StateVariables.getEnumerationType() then
        (HtmlPageClient.oneBox();
        HtmlPageClient.defineMainTitle (StateVariables.getCy1Type()));
      HtmlPageClient.clearBox1();
      HtmlPageClient.disableButtons (StateVariables.getCy1Type());
      HtmlPageClient.enableAllButtons (StateVariables.getCy1Type());
      Graphics.destroyGraph();
      HtmlPageClient.putCyAutomataButtons ();
      HtmlPageClient.closeBoxRegex ();
      Graphics.startGraph();
      StateVariables.changeAutomata example;
      (StateVariables.returnAutomata())#drawExample;
      !Listeners.defineInformationBoxListener()

    let createFromLearn0 info =
        let st = Js.to_string info in 
        let str = stringAsList st in
        let first = find '{' str + 2 in
        let last = (find '}' str) - first in 
        let stri = (String.sub st first last) ^ "}" in 
        let j = JSon.from_string stri in
        (let fa = new FiniteAutomatonGraphics.model (JSon j) in 
          defineExample fa)

    let defineEnum e =
      HtmlPageClient.twoBoxes ();
      HtmlPageClient.clearBox2();
      StateVariables.changeEnum e;
      StateVariables.changeCy2ToEnumeration();
      HtmlPageClient.defineMainTitle (StateVariables.getCy2Type());
      HtmlPageClient.putEnumButton ();
      HtmlPageClient.addEnumTitle();
      let prob = (StateVariables.returnEnum())#representation.problem in
        HtmlPageClient.defineEnumProblem prob;
      HtmlPageClient.addPropertiesBox ();
      Set.iter (fun el -> JS.log (el)) (StateVariables.returnEnum())#representation.properties;
      Set.iter (fun el -> HtmlPageClient.createPropertiesList el "nothing" "properties") (StateVariables.returnEnum())#representation.properties;
      HtmlPageClient.addAcceptedTitle ();
      Set.iter (fun el -> HtmlPageClient.createSpanList el "nothing" "inside") (StateVariables.returnEnum())#representation.inside;
      HtmlPageClient.addNonAcceptTitle ();
      Set.iter (fun el -> HtmlPageClient.createSpanList el "nothing" "outside") (StateVariables.returnEnum())#representation.outside;
      HtmlPageClient.addEnumCheckButton ()

    let rec func (re: RegExpSyntax.t) = 
      match re with
        | Plus (l, r) -> "+" ^ func l ^ func r
        | Seq (l, r) -> "." ^ func l ^ func r
        | Star (re) -> "*" ^ func re
        | Symb (b) -> String.make 1 b
        | Empty -> "E"
        | Zero -> "Z"

    let defineRegularExpression example =
      StateVariables.changeCy1ToRegex ();
      if StateVariables.getCy2Type() <> StateVariables.getEnumerationType() then
        (HtmlPageClient.oneBox();
        HtmlPageClient.defineMainTitle (StateVariables.getCy1Type()));
      HtmlPageClient.clearBox1();
      HtmlPageClient.disableButtons (StateVariables.getCy1Type());
      HtmlPageClient.enableAllButtons (StateVariables.getCy1Type());
      StateVariables.changeRe example;
      Graphics.destroyGraph();
      HtmlPageClient.putCyREButtons();
      HtmlPageClient.fitBoxRegex ();
      let test = RegExpSyntax.toString (StateVariables.returnRe())#representation in
      HtmlPageClient.defineRE test;
      let test1 = func ((StateVariables.returnRe())#representation) in 
      let text = (Js.string test1) in
      Graphics.startGraph2(text)  

      let createFromLearn info =
        let st = Js.to_string info in 
        let j = LearnOCaml.decl2json st in
        if j = JSon.JNull then
          JS.alertStr "Invalid format"
        else 
          let kind = JSon.field_string j "kind" in
            if FiniteAutomaton.modelDesignation = kind then
              let fa = new FiniteAutomatonGraphics.model (JSon j) in 
                defineExample fa
            else
              let re = new RegularExpressionGraphics.model (JSon j) in 
                defineRegularExpression re

    let addNode node =
      if StateVariables.getCy1Type() = StateVariables.getAutomatonType() then
        (if (Set.belongs node (StateVariables.returnAutomata())#representation.states) then 
          (JS.alertStr (Lang.i18nAlertExists ()))
        else 
          (StateVariables.changeAutomata ( (StateVariables.returnAutomata())#addNode node false);
          Graphics.createNode node false false;
          !Listeners.defineInformationBoxListener()))
      else
        (if StateVariables.getCy2Type() <> StateVariables.getEnumerationType() then
          StateVariables.changeCy1ToAutomaton ();
          HtmlPageClient.disableButtons (StateVariables.getCy1Type());
          StateVariables.changeAutomata ( (StateVariables.returnAutomata())#addInitialNode node true false);
          Graphics.startGraph ();
          Graphics.createNode node true false;
          !Listeners.defineInformationBoxListener())
      
    let createTransition (v1, c3, v2) =
      if (StateVariables.getCy1Type() <> StateVariables.getAutomatonType()) then
        JS.alertStr (Lang.i18nAlertUnexistentState ())
      else
        if (Set.belongs (v1, c3, v2) (StateVariables.returnAutomata())#representation.transitions) then
          JS.alertStr ((Lang.i18nAlertTheTransition ()) ^ "(" ^ v1 ^ ", " ^ String.make 1 c3 ^ ", " ^ v2 ^ ")" ^ (Lang.i18nAlertAlreadyExists ())) 
        else 
          (if (Set.belongs v1 (StateVariables.returnAutomata())#representation.states) != true then
            JS.alertStr (Lang.i18nAlertStartState ())
          else 
            if (Set.belongs v2 (StateVariables.returnAutomata())#representation.states) != true then
              JS.alertStr (Lang.i18nAlertArrivalState ())
            else 
              if c3 == '~' then 
                (ignore (StateVariables.changeAutomata ((StateVariables.returnAutomata())#newEpsylonTransition (v1, c3, v2))))
              else 
                (ignore (StateVariables.changeAutomata ((StateVariables.returnAutomata())#newTransition (v1, c3, v2))));
              Graphics.createEdge (v1, c3, v2);
              !Listeners.defineInformationBoxListener())
      
    let addFinalNode node =
      if StateVariables.getCy1Type() = StateVariables.getAutomatonType() then 
        (if (Set.belongs node (StateVariables.returnAutomata())#representation.states) then
          (JS.alertStr (Lang.i18nAlertExists ()))
        else 
          (StateVariables.changeAutomata ( (StateVariables.returnAutomata())#addFinalNode node false false);
          Graphics.createNode node false true))
      else
        (JS.alertStr (Lang.i18nAlertWorkingWithAutomata ()));
      !Listeners.defineInformationBoxListener()

    let addInitialNode node =
      if StateVariables.getCy1Type() = StateVariables.getAutomatonType() then
        let stateExists = Set.belongs node (StateVariables.returnAutomata())#representation.states in 
          StateVariables.changeAutomata ((StateVariables.returnAutomata())#addInitialNode node false stateExists);
        Graphics.destroyGraph ();
        Graphics.startGraph ();
        (StateVariables.returnAutomata())#drawExample
      else 
        (if StateVariables.getCy2Type() <> StateVariables.getEnumerationType() then
          (HtmlPageClient.oneBox());
        HtmlPageClient.clearBox1();
        StateVariables.changeCy1ToAutomaton ();
        HtmlPageClient.disableButtons (StateVariables.getCy1Type());
        HtmlPageClient.putCyAutomataButtons();
        StateVariables.changeAutomata ((StateVariables.returnAutomata())#addInitialNode node true false);
        Graphics.startGraph ();
        Graphics.createNode node true false);
      !Listeners.defineInformationBoxListener()

    let eliminateTransition (v1, c3, v2) =
      if (Set.belongs (v1, c3, v2) (StateVariables.returnAutomata())#representation.transitions) then
        (StateVariables.changeAutomata ((StateVariables.returnAutomata())#eliminateTransition(v1, c3, v2));
        Graphics.eliminateEdge (v1, c3, v2);
        !Listeners.defineInformationBoxListener())
      else 
        JS.alertStr ((Lang.i18nAlertTheTransition ()) ^ "(" ^ v1 ^ ", " ^ String.make 1 c3 ^ ", " ^ v2 ^ ")" ^ (Lang.i18nAlertDoNotExists ())) 

    let turnFinalNode node =
      (if (Set.belongs node (StateVariables.returnAutomata())#representation.acceptStates) then
        (JS.alertStr (Lang.i18nAlertAlreadyFinal ()))
      else
        (StateVariables.changeAutomata ((StateVariables.returnAutomata())#changeToFinal node);
        Graphics.turnFinal (node));
      !Listeners.defineInformationBoxListener()
      )

    let removeFinalNode node =
      (if (Set.belongs node (StateVariables.returnAutomata())#representation.acceptStates) then
        (StateVariables.changeAutomata ((StateVariables.returnAutomata())#removeFinal node);
        Graphics.removeFinal (node))
      else
        (JS.alertStr (Lang.i18nAlertNonFinal ())); 
      !Listeners.defineInformationBoxListener()
      )

    let eliminateNodeTransitions (a, b, c) node = 
      if (a = node || c = node) then
        (StateVariables.changeAutomata ((StateVariables.returnAutomata())#eliminateTransition (a, b, c));
        !Listeners.defineInformationBoxListener())
  
    let eliminateNode node =
      if (node = (StateVariables.returnAutomata())#representation.initialState) then 
        JS.alertStr (Lang.i18nAlertDelete ()) 
      else 
        if (Set.belongs node (StateVariables.returnAutomata())#representation.states) then 
          (let isFinal = Set.belongs node (StateVariables.returnAutomata())#representation.acceptStates in 
          StateVariables.changeAutomata ((StateVariables.returnAutomata())#eliminateNode node false isFinal);
          Set.iter (fun el -> (eliminateNodeTransitions el node)) (StateVariables.returnAutomata())#representation.transitions;
          Graphics.eliminateNode (node);
          !Listeners.defineInformationBoxListener())
        else 
          JS.alertStr (Lang.i18nAlertUnexistentState ());;

    Listeners.paintAllProductivesListener :=
      fun () -> (Graphics.resetStyle ();
      (StateVariables.returnAutomata())#productivePainting);;

    Listeners.paintAllReachableListener := 
      fun () -> Graphics.resetStyle ();
      (StateVariables.returnAutomata())#reachablePainting;;

    Listeners.paintAllUsefulListener :=
      fun () -> Graphics.resetStyle ();
      (StateVariables.returnAutomata())#usefulPainting;;

    Listeners.cleanUselessListener :=
      fun () -> if ((StateVariables.returnAutomata())#areAllStatesUseful) then 
                  JS.alertStr (Lang.i18nAlertClean ())
                else 
                  (HtmlPageClient.twoBoxes();
                  HtmlPageClient.putCy2Buttons ();
                  StateVariables.changeCy2ToAutomaton ();
                  Graphics.startGraph1 ();
                  StateVariables.changeAutomata1 ((StateVariables.returnAutomata())#cleanUselessStates1);
                  (StateVariables.returnAutomata1())#drawExample1);;
  
    Listeners.getDeterministicListener :=
      fun () -> if ((StateVariables.returnAutomata())#isDeterministic) then 
                  JS.alertStr (Lang.i18nAlertDeterministic ())
                else 
                  (HtmlPageClient.twoBoxes ();
                  Graphics.destroyGraph1 ();
                  StateVariables.changeCy2ToAutomaton ();
                  HtmlPageClient.putCy2Buttons ();
                  Graphics.startGraph1 ();
                  Graphics.fit ();
                  StateVariables.changeAutomata1 ((StateVariables.returnAutomata())#toDeterministic1);
                  (StateVariables.returnAutomata1())#drawExample1);;

    let setColor number =
      if (number <= 20) then 
        listColorsBig := listColors
      else 
        (for i=0 to 19 do 
          Array.set !listColorsBig i (Array.get listColors i)
          done;
        for i=20 to number-1 do
          let newColor = Graphics.getRandom() in 
            Array.set !listColorsBig i newColor
        done);;

    Listeners.defineMinimizedListener :=
      fun () -> if ((StateVariables.returnAutomata())#isDeterministic) then
                  if ((StateVariables.returnAutomata())#isMinimized) then 
                    JS.alertStr (Lang.i18nAlertMinimum ())
                  else 
                    (HtmlPageClient.twoBoxes();
                    StateVariables.changeCy2ToAutomaton();
                    HtmlPageClient.putCy2Buttons ();
                    let number = (StateVariables.returnAutomata())#getColors in
                      setColor number;
                    Graphics.startGraph1();
                    Graphics.fit();
                    (StateVariables.returnAutomata())#paintMinimization !listColorsBig;
                    StateVariables.changeAutomata1 ((StateVariables.returnAutomata())#minimize1);
                    (StateVariables.returnAutomata1())#drawMinimize !listColorsBig number)
                else 
                  JS.alertStr (Lang.i18nAlertNeedsDeterministic ());;

    Listeners.createTextListener :=
      fun () -> (let txt = !Listeners.text in
        let j = JSon.from_string txt in
          let kind = JSon.field_string j "kind" in
            if FiniteAutomaton.modelDesignation = kind then
              (let fa = new FiniteAutomatonGraphics.model (JSon j) in 
                defineExample fa)
            else
              if RegularExpressionGraphics.modelDesignation() = kind then
                (let re = new RegularExpressionGraphics.model (JSon j) in 
                  defineRegularExpression re)
              else 
                ( let enu = new Exercise.exercise (JSon j) in 
                  defineEnum enu));;

    Listeners.changeListener := 
      fun () -> if (StateVariables.getCy2Type() = StateVariables.getAutomatonType()) then
                    (HtmlPageClient.oneBox();
                    HtmlPageClient.clearBox1();
                    StateVariables.changeCy1ToAutomaton ();
                    HtmlPageClient.defineMainTitle (StateVariables.getCy1Type());
                    HtmlPageClient.disableButtons (StateVariables.getCy1Type());
                    Graphics.destroyGraph();
                    HtmlPageClient.putCyAutomataButtons();
                    Graphics.startGraph();
                    StateVariables.changeAutomata (StateVariables.returnAutomata1());
                    (StateVariables.returnAutomata())#drawExample;
                    !Listeners.defineInformationBoxListener();
                    HtmlPageClient.clearBox2();
                    let rexp = Dom_html.getElementById "regExp" in
                      rexp##.innerHTML := Js.string "";
                    StateVariables.cleanCy2Type ())
                else 
                  (HtmlPageClient.oneBox ();
                  let cy = Dom_html.getElementById "buttonBox" in
                    cy##.innerHTML := Js.string "";
                  let rexp = Dom_html.getElementById "regExp" in
                    rexp##.innerHTML := Js.string "";
                  let infoBox = Dom_html.getElementById "infoBox" in
                    infoBox##.innerHTML := Js.string "";
                  let title = Dom_html.getElementById "mainTitle" in
                    title##.innerHTML := Js.string "";
                  Graphics.destroyGraph ();
                  StateVariables.cleanCy1Type ();
                  StateVariables.cleanCy2Type ());
                HtmlPageClient.disableButtons (StateVariables.getCy1Type());;

    Listeners.getCompleteAutomatonListener := 
      fun () -> HtmlPageClient.twoBoxes ();
                HtmlPageClient.clearBox2();
                StateVariables.changeCy2ToInfo ();
                HtmlPageClient.closeInfo();
                let getInfo = JSon.to_string ((StateVariables.returnAutomata())#toJSon) in
                  HtmlPageClient.putInfoAutomata getInfo;
                Graphics.fit();;
      
    Listeners.closeCompleteAutomatonListener :=
      fun () -> HtmlPageClient.oneBox ();
                StateVariables.cleanCy2Type ();
                Graphics.fit();;

    let getWords v = 
      StateVariables.changeCy2ToInfo ();
      HtmlPageClient.twoBoxes();
      HtmlPageClient.putCy2Buttons ();
      let var =
        if (StateVariables.getCy1Type() = StateVariables.getAutomatonType()) then
          (StateVariables.returnAutomata())#generateUntil v
        else 
          (StateVariables.returnRe())#generate v in 
            HtmlPageClient.putWords var

    let acceptAutomaton word = 
      let w = (StateVariables.returnAutomata())#stringAsList1 word in
        (StateVariables.returnAutomata())#accept3 w

    let wordAsList = ref [];;

    Listeners.resultCountListener := 
      fun () -> 
        if StateVariables.returnResultTree()  then 
          HtmlPageClient.putTreeResult (Lang.i18nWordAccepted ())
        else 
          (HtmlPageClient.putTreeResult (Lang.i18nWordNotAccepted ()));
          let (right, wrong) = (StateVariables.returnRe())#countRightTrees !wordAsList in 
            let textt = (Lang.i18nExists ()) ^ (string_of_int (right)) ^ (Lang.i18nGoodDerivations ()) in
              HtmlPageClient.putTreeGoodDerivations textt;
            let textt1 = (Lang.i18nExists ()) ^ (string_of_int (wrong)) ^ (Lang.i18nBadDerivations ()) in
              HtmlPageClient.putTreeBadDerivations textt1;;
        
    Listeners.defineNumberTreesListener :=
      fun () -> 
        let pos = (StateVariables.returnRe())#position in 
        let leng = (StateVariables.returnRe())#length in 
        let textt = (string_of_int (pos)) ^ (Lang.i18nBy ()) ^ (string_of_int (leng)) in 
          HtmlPageClient.putTreeResult textt;;
    
    Listeners.previousTreeListener :=
      fun () -> HtmlPageClient.twoBoxes ();
      Graphics.destroyGraph1();
      HtmlPageClient.putCy2Buttons ();
      let back = (StateVariables.returnRe())#back  in
      let text = (StateVariables.returnRe())#printTree back in 
        !Listeners.resultCountListener();
        !Listeners.defineNumberTreesListener ();
      HtmlPageClient.defineTreeButtons ();
      Graphics.startGraph3 (text);;
    
    Listeners.nextTreeListener := 
      fun () -> HtmlPageClient.twoBoxes ();
      HtmlPageClient.clearBox2();
      HtmlPageClient.putCy2Buttons();
      let next = (StateVariables.returnRe())#next  in
      let text = (StateVariables.returnRe())#printTree next in 
        !Listeners.resultCountListener ();
        !Listeners.defineNumberTreesListener ();
      HtmlPageClient.defineTreeButtons ();  
      Graphics.startGraph3 (text);;


    let acceptRegularExpression word = 
      StateVariables.changeCy2ToVerify ();
      let w = (StateVariables.returnRe())#stringAsList1 word in
        wordAsList := w;
      HtmlPageClient.clearBox2();
      HtmlPageClient.twoBoxes ();
      HtmlPageClient.putCy2ButtonsRE ();
      (StateVariables.returnRe())#startAllTrees w;
      StateVariables.changeResultTree ((StateVariables.returnRe())#accept w);
      if (StateVariables.returnResultTree()) then
        (!Listeners.resultCountListener ();
        let right = (StateVariables.returnRe())#getRightTrees in 
        let text = (StateVariables.returnRe())#printTree right in 
        !Listeners.defineNumberTreesListener ();
        HtmlPageClient.defineTreeButtons ();
        Graphics.startGraph3 (text))
      else 
        (!Listeners.resultCountListener();
        let wrong = (StateVariables.returnRe())#getWrongTrees in 
        let text = (StateVariables.returnRe())#printTree wrong in 
        !Listeners.defineNumberTreesListener ();
        HtmlPageClient.defineTreeButtons ();
        Graphics.startGraph3 (text))

    let accept word =
      if StateVariables.getCy1Type() = StateVariables.getAutomatonType() then
        ignore (acceptAutomaton word)
      else
        acceptRegularExpression word

    let getNewSentence () = 
      Js.string (StateVariables.returnAutomata())#newSentence1

    let startStep word =
	  HtmlPageClient.fitBoxRegex ();
      (StateVariables.returnAutomata())#changeTheTestingSentence word;
      (StateVariables.returnAutomata())#startAccept

    let nextStep () =
      (StateVariables.returnAutomata())#next
      
    let backStep () = 
      (StateVariables.returnAutomata())#back

    let defineRegularExpression1 example =
      HtmlPageClient.twoBoxes ();
      HtmlPageClient.clearBox2 ();
      StateVariables.changeCy2ToRegex ();
      HtmlPageClient.putCy2Buttons();
      let text = RegExpSyntax.toString example#representation in
        HtmlPageClient.putCy2Text text

    let automatonToRegExp() =
      if StateVariables.getCy1Type() = StateVariables.getRegexType() then
        JS.alertStr (Lang.i18nAlertRegex ())
      else
        (StateVariables.changeCy2ToRegex ();
        let rep = (StateVariables.returnAutomata())#representation in 
        let auto = new FiniteAutomaton.model (Representation {
          alphabet = rep.alphabet;
          states = rep.states;
          initialState = rep.initialState;
          transitions = rep.transitions;
          acceptStates = rep.acceptStates
        }) in 
        let reg = PolyModel.fa2re (auto) in
          let r = reg#simplify in 
          let rep = r#representation in 
          let re = new RegularExpressionGraphics.model (Representation (rep)) in
            defineRegularExpression1 re)

    let fromExpressionToAutomaton () =
      if StateVariables.getCy1Type() = StateVariables.getAutomatonType() then 
        JS.alertStr (Lang.i18nAlertAutomaton ())
      else
        (HtmlPageClient.twoBoxes ();
        HtmlPageClient.clearBox2();
        StateVariables.changeCy2ToAutomaton ();
        HtmlPageClient.putCy2Buttons ();
        Graphics.startGraph1();
        Graphics.fit();
        let rep = (StateVariables.returnRe())#representation in 
        let exp = new RegularExpression.model (Representation rep) in 
        let auto = PolyModel.re2fa exp in 
          let maton = auto#representation in
            StateVariables.changeAutomata1 (new FiniteAutomatonGraphics.model (Representation (maton)));
            (StateVariables.returnAutomata1())#drawExample1)

    let checkHelper isWhat = 
      let result = isWhat#checkExercise (StateVariables.returnEnum()) in 
        HtmlPageClient.defineResult result;
        let (insideErrors, outsideErrors, properties) = isWhat#checkExerciseFailures (StateVariables.returnEnum()) in 
          Set.iter (fun el -> 
            if Set.belongs el properties then HtmlPageClient.createPropertiesList el "error" "properties" 
            else HtmlPageClient.createPropertiesList el "right" "properties") (StateVariables.returnEnum())#representation.properties;
          Set.iter (fun el -> 
            if Set.belongs el insideErrors then HtmlPageClient.createSpanList el "error" "inside" 
            else HtmlPageClient.createSpanList el "right" "inside") (StateVariables.returnEnum())#representation.inside;
          Set.iter (fun el -> 
            if Set.belongs el outsideErrors then HtmlPageClient.createSpanList el "error" "outside" 
            else HtmlPageClient.createSpanList el "right" "outside") (StateVariables.returnEnum())#representation.outside;;
                
    Listeners.checkExerciseListener :=
      fun () -> (if StateVariables.getCy1Type() = StateVariables.getRegexType() && StateVariables.getCy2Type() = StateVariables.getEnumerationType() then
        checkHelper (StateVariables.returnRe())
      else
        checkHelper (StateVariables.returnAutomata()));;

    Listeners.clearExerciseListener :=
      fun () -> (if StateVariables.getCy2Type() = StateVariables.getEnumerationType() then
        StateVariables.cleanCy2Type ();
        HtmlPageClient.oneBox ();
        let element = Dom_html.getElementById "cy2" in
          element##.innerHTML := Js.string "");;


    let printErrors () =
      let errors = (StateVariables.returnAutomata())#errors in
        if errors = [] then 
          ()
        else 
          JS.alertStr (String.concat "\n" errors)

  let feedback () =
    HtmlPageClient.oneBox ();
    StateVariables.changeCy1ToFeedback ();
    HtmlPageClient.disableButtons (StateVariables.getCy1Type());
    Graphics.destroyGraph();
    HtmlPageClient.feedback()

  let about () =
    HtmlPageClient.oneBox ();
    StateVariables.changeCy1ToText();
    Graphics.destroyGraph();
    HtmlPageClient.disableButtons (StateVariables.getCy1Type());
    HtmlPageClient.about();;

  Listeners.changeDirectionListener :=  fun () -> Graphics.changeDirection();;
    

  end
