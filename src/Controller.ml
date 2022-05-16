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
open ContextFreeGrammarGraphics
open Lang
open Listeners
open HtmlPageClient
open StateVariables
open String
open Random

    let changeToTextCtrlRight = ref (fun () -> ())
    let changeToControllerCtrlRight = ref (fun () -> ())
    let changeToControllerCtrlLeft = ref (fun () -> ())

    let oneBox cy = 
      !changeToControllerCtrlRight();
      HtmlPageClient.oneBox();
      Cytoscape.fit cy
      
    let twoBoxes cy =
      HtmlPageClient.twoBoxes();
      Cytoscape.fit cy

    class virtual controller =
    object(self)

      val mutable layoutDir = None
      val virtual cy : Cytoscape.cytoscape Js_of_ocaml.Js.t option

      val listOnlyAutomataButtons = ["backwards"; "start"; "forward"; "clearAuto"; "selectRegex"]
      val listOnlyExpressionButtons = ["selectAutomaton"]
      val listOnlyCFGButtons = ["testing"; "generate"; "backwards"; "start"; "forward"]
      val listOtherButtons = ["testing"; "generate"; "fitGraph"; "editModel"]

      method hasModel : bool = failwith "hasModel"
      method locked : bool = false
	    method addNode (st: state) : unit = failwith "addNode"
      method eliminateNode (st: state) : unit = failwith "eliminateNode"
      method startGraph : unit = failwith "startGraph"
      method defineExample : unit = failwith "defineExample"
      method defineExample2 : unit = failwith "define Example cy 2"
      method automatonToRegExp : RegularExpressionGraphics.model = failwith "automaton to regex"
      method fromExpressionToAutomaton : FiniteAutomatonGraphics.model = failwith "Regex to automaton"
      method createTransition : unit = failwith "createTransition"
      method eliminateTransition ((c1: state), (c2: symbol), (c3: state)): unit = failwith "eliminateTransition"
      method defineMinimize (listColors: string array) (number : int) : unit = failwith "minimize"
      method addFinalNode (st: state): unit = failwith "addFinalNode"
      method turnFinalNode (st: state): unit = failwith "turnFinalNode"
      method removeFinalNode (st: state): unit = failwith "removeFinalNode"
      method addInitialNode (st: state) : unit = failwith "addInitialNode"
      method accept (st:string) : bool Lwt.t = failwith "accept"
      method getModel : string = ""
      method getWords (number: int): unit = failwith "getWords"
      method getNewSentence = Js.string ("")
      method startStep (word: string): unit = failwith "startStep"
      method nextStep: unit  = failwith "nextStep"  
      method backStep: unit = failwith "backStep"
      method model: Model.model = failwith "model"
      
      method getCy: Cytoscape.cytoscape Js_of_ocaml.Js.t = 
        match cy with
          | None -> failwith "getCy"
          | Some cy -> cy
      method getCy_opt = cy

      method feedback = ()
      method about = ()

      method printErrors =
        let errors = [] in
          if errors = [] then 
            ()
          else 
            JS.alertStr (String.concat "\n" errors)

      method clearExerciseAction = 
        HtmlPageClient.oneBox ();
        HtmlPageClient.clearBox2 ();
        let element = Dom_html.getElementById "cy2" in
          element##.innerHTML := Js.string ""

	    method updateButtons = 
        List.iter (fun el -> HtmlPageClient.disableButton el) listOnlyExpressionButtons;
        List.iter (fun el -> HtmlPageClient.disableButton el) listOnlyAutomataButtons;
        List.iter (fun el -> HtmlPageClient.disableButton el) listOnlyCFGButtons;
        List.iter (fun el -> HtmlPageClient.disableButton el) listOtherButtons

      method setTitle: unit = HtmlPageClient.defineMainTitle ("")

      method checkHelper (result: bool) ((insideErrors: word set), (outsideErrors: word set), (properties: property set)) : unit = failwith "checkHelper"

      method changeLayoutDir newLayout =
        layoutDir <- Some (newLayout)

      method getLayoutDir : string = 
        match layoutDir with
          | None -> ""
          | Some layoutDir -> layoutDir
        

      method closeRightAction = 
        HtmlPageClient.oneBox ();
        HtmlPageClient.clearBox2 ();
        !changeToControllerCtrlRight ()

      method resetStyle = ()

      method returnType = ""

      method operation opName modelKind: unit =
        Js.Unsafe.global##logEntry (Js.string opName) (Js.string modelKind)
      

      method getFA : FiniteAutomatonGraphics.model = failwith "get automata"
      method getRE : RegularExpressionGraphics.model = failwith "get RE"
      method getCFG : ContextFreeGrammarGraphics.model = failwith "get CFG"
      method getExercise : Exercise.exercise = failwith "get RE"
      method getResultTree : bool = failwith "get Result Tree"
      method getWordAsList () : word = failwith "get word as list"

      method editModel : unit = failwith "edit model"
      
      method box2CFGShow (f : ContextFreeGrammarGraphics.transformation) = ()
      method getCFGInfo (g : ContextFreeGrammarGraphics.model) = ""
      
      method renameState : unit = failwith "rename state"
    end

  class textController = 
    object(self) inherit controller as super

    val cy = None

    method hasModel = false

    method returnType = ""

    method feedback =
      super#operation "Feedback" "Feedback";
      HtmlPageClient.oneBox ();
      HtmlPageClient.disableButtons (self#returnType);
      HtmlPageClient.feedback()
  
    method about =
    super#operation "About" "About";
      HtmlPageClient.oneBox ();
      StateVariables.changeCy1ToText();
      HtmlPageClient.disableButtons (self#returnType);
      HtmlPageClient.about()

  end
	   
let zeroCtrl = new textController
let textCtrl = new textController

let ctrlL = ref zeroCtrl
let ctrlR = ref zeroCtrl
  
let changeCtrlL (nc: controller) =
	ctrlL := nc;;

let changeCtrlR (nc: controller) =
    ctrlR := nc;;

let _ = changeCtrlL (zeroCtrl);
        changeCtrlR (zeroCtrl);;

changeToTextCtrlRight := fun () -> (changeCtrlR (textCtrl :> controller));;
changeToControllerCtrlRight := fun () -> (changeCtrlR (zeroCtrl));;
changeToControllerCtrlLeft := fun () -> (changeCtrlL (zeroCtrl));;

class faController (fa: FiniteAutomatonGraphics.model) (s: bool)=
  object(self) inherit controller as super

    val mutable myFA = fa

    val side = s
    val cy = Some (if s then Cytoscape.initFaCy "cy2" else Cytoscape.initFaCy "cy")

    method hasModel = true

    method operationFA opName : unit =
        super#operation opName "FA"

    method model: Model.model = 
      (myFA :> Model.model) 

    method resetStyle = 
      Cytoscape.resetStyle self#getCy Cytoscape.faStyle

    method getFA =
      myFA

    method changeAutomata res =
      myFA <- res

    method getModel = 
      myFA#toDisplayString "solution"


	  method addNode (st: state) : unit = 
      self#operationFA "add Node";
      JS.log myFA#representation.states;
      if (Set.belongs st myFA#representation.states) then 
        (JS.alertStr (Lang.i18nAlertExists ()))
      else 
        (myFA <- myFA#addNode st false;
        Cytoscape.addNode self#getCy st false false;
        !Listeners.defineInformationBoxListener())

    method setTitle = 
      oneBox self#getCy_opt;
      HtmlPageClient.defineMainTitle (FiniteAutomaton.modelDesignation)

    method returnType = FiniteAutomaton.modelDesignation

    method startGraph = self#defineExample (*TODO Remove this call, call defineExample directly*)

    method defineExample =
      self#operationFA "create example";
      self#updateButtons;
      HtmlPageClient.putCyAutomataButtons ();
      HtmlPageClient.closeBoxRegex ();
      myFA#drawExample self#getCy;
      !Listeners.defineInformationBoxListener();
      Cytoscape.fit self#getCy_opt

    method defineExample2 = 
      myFA#drawExample self#getCy
(*      !Listeners.defineInformationBoxListener()*)

    method createTransition =
      self#operationFA "add transition";
      let promptResult = (JS.prompt (Lang.i18nTextEnterStartState ()) "A") in
      match Js.Opt.to_option promptResult with
      | None -> ()
      | Some v1 -> 
        let v1 = Js.to_string v1 in
        if Set.belongs v1 (myFA#representation.states) != true
        then JS.alertStr (Lang.i18nAlertStartState ())
        else (
          let promptResult = (JS.prompt (Lang.i18nTextEnterEndState ()) "A") in
          match Js.Opt.to_option promptResult with
          | None -> ()
          | Some v2 -> 
            let v2 = Js.to_string v2 in
            if (Set.belongs v2 (myFA#representation.states)) != true
            then JS.alertStr (Lang.i18nAlertArrivalState ())
            else (
              let promptResult = (JS.prompt (Lang.i18nTextEnterTransition ()) "c") in
              match Js.Opt.to_option promptResult with
              | None -> ()
              | Some c3 -> 
                  let c3 = symb (Js.to_string c3) in
                  if c3 = epsilon then 
                    (ignore (myFA <- myFA#newEpsylonTransition (v1, c3, v2)))
                  else 
                    (ignore (myFA <- (myFA#newTransition (v1, c3, v2))));
                  Cytoscape.addEdge self#getCy (v1, c3, v2);
                  !Listeners.defineInformationBoxListener()
            )
        )
      
    method addFinalNode node =
      self#operationFA "add final node";
      if (Set.belongs node myFA#representation.states) then
        (JS.alertStr (Lang.i18nAlertExists ()))
      else 
        Cytoscape.addNode self#getCy node false true;
      !Listeners.defineInformationBoxListener()

    method addInitialNode node =
      self#operationFA "make node initial";
      let stateExists = Set.belongs node myFA#representation.states in 
          myFA <- (myFA#addInitialNode node false stateExists);
          let cy = self#getCy in
          Cytoscape.resetFaElems cy;
          myFA#drawExample cy;
          !Listeners.defineInformationBoxListener()

    method eliminateTransition (v1, c3, v2) =
      self#operationFA "erase transition";
      if (Set.belongs (v1, c3, v2) myFA#representation.transitions) then
        (myFA <- (myFA#eliminateTransition(v1, c3, v2));
      Cytoscape.removeEdge self#getCy v1 (symb2str c3) v2;
        !Listeners.defineInformationBoxListener())
      else 
        JS.alertStr ((Lang.i18nAlertTheTransition ()) ^ "(" ^ v1 ^ ", " ^ symb2str c3 ^ ", " ^ v2 ^ ")" ^ (Lang.i18nAlertDoNotExists ()))
    
     method turnFinalNode node =
      self#operationFA "make node final";
      if (Set.belongs node myFA#representation.acceptStates) then
          (JS.alertStr (Lang.i18nAlertAlreadyFinal ()))
      else
        (myFA <- (myFA#changeToFinal node);
        Cytoscape.turnFinal self#getCy node);
      !Listeners.defineInformationBoxListener()
    
    method removeFinalNode node =
      self#operationFA "make node not final";
      if (Set.belongs node myFA#representation.acceptStates) then
        (myFA <- (myFA#removeFinal node);
        Cytoscape.removeFinal self#getCy node)
      else
        (JS.alertStr (Lang.i18nAlertNonFinal ())); 
      !Listeners.defineInformationBoxListener()
      
    method eliminateNode node =
      self#operationFA "eliminate node";
      let eliminateNodeTransitions (a, b, c) node = 
        if (a = node || c = node) then
          (myFA <- (myFA#eliminateTransition (a, b, c));
      !Listeners.defineInformationBoxListener()) in 
        if (node = myFA#representation.initialState )then 
          JS.alertStr (Lang.i18nAlertDelete ()) 
        else 
          if (Set.belongs node myFA#representation.states) then 
            (let isFinal = Set.belongs node myFA#representation.acceptStates in 
            myFA <- myFA#eliminateNode node false isFinal;
            Set.iter (fun el -> (eliminateNodeTransitions el node)) myFA#representation.transitions;
            Cytoscape.removeNode self#getCy node;
            !Listeners.defineInformationBoxListener())
          else 
            JS.alertStr (Lang.i18nAlertUnexistentState ())

    method renameState =
      self#operationFA "rename node";
      let node = JS.prompt (Lang.i18nRenameState ()) "A" in 
      match Js.Opt.to_option node with
      | None -> ()
      | Some v -> 
        let state = Js.to_string v in 
        if Set.belongs state myFA#representation.states
        then 
          let newName = JS.prompt ("TODO What will be the new name of the state?") "A" in (*TODO put in LANG*)
          match Js.Opt.to_option newName with
          | None -> ()
          | Some n -> myFA <- myFA#renameState state (Js.to_string n);
                      Cytoscape.resetFaElems self#getCy;
                      self#defineExample
        else JS.alertStr ("TODO There is no node " ^ (Js.to_string v)) (*TODO put in LANG*)
        
    method accept word = 
      self#operationFA "accept";
        let w = str2word word in
        myFA#accept3 self#getCy w

	  method updateButtons =
      List.iter (fun el -> HtmlPageClient.disableButton el) listOnlyExpressionButtons;
      List.iter (fun el -> HtmlPageClient.disableButton el) listOnlyCFGButtons;
      List.iter (fun el -> HtmlPageClient.enableButton el) listOnlyAutomataButtons;
      List.iter (fun el -> HtmlPageClient.enableButton el) listOtherButtons


    method getWords v = 
      self#operationFA "accepted words";
      let var = myFA#generateUntil v in 
        HtmlPageClient.putWords var

    method getNewSentence = 
      Js.string myFA#newSentence1

    method startStep word =
      self#operationFA "accept start";
      HtmlPageClient.fitBoxRegex ();
      myFA#changeTheTestingSentence word;
      myFA#startAccept self#getCy 
    
    method nextStep =
      self#operationFA "accept next";
      myFA#next self#getCy 
          
    method backStep = 
      self#operationFA "accept back";
      myFA#back self#getCy 

    method automatonToRegExp =
      self#operationFA "conversion";
      let rep = myFA#representation in 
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
        new RegularExpressionGraphics.model (Representation (rep))

    method defineMinimize listColors number =
      myFA#paintMinimization self#getCy listColors;
      myFA#drawMinimize self#getCy listColors number;
      Cytoscape.fit self#getCy_opt
    
    method editModel = 
      !ListenersFA.editModelListener(); ()
    
    method printErrors =
          let errors = myFA#errors in
            if errors = [] then 
              ()
            else 
              JS.alertStr (String.concat "\n" errors)
  end
      
  class reController (re: RegularExpressionGraphics.model) (s: bool) =
    object(self) inherit controller as super

    val re1 = re

    val side = s
    val cy = Some (if s then Cytoscape.startTree "cy2" else Cytoscape.startTree "cy")

    val mutable step = 0
  
    val mutable re = new RegularExpressionGraphics.model (Representation Empty)
    val mutable resultTree = false
    val mutable wordAsList : word = []

    method hasModel = if s then false else true

    method model: Model.model = 
      (re1 :> Model.model) 

    method getWordAsList () =
      wordAsList

    method getRE =
      re1

    method getResultTree =
      resultTree

    method setRe newRe = 
      re <- newRe

    method getModel = 
      re1#toDisplayString "solution"

    method setTitle = 
      oneBox self#getCy_opt;
      HtmlPageClient.defineMainTitle (RegularExpression.modelDesignation)

    method operationRE opName : unit =
      super#operation opName "RE"

    method returnType = RegularExpression.modelDesignation

    method defineExample =
      self#operationRE "create";
      let nGetName = ref 0 in
      let genName () = 
        let prefix = "N" in 
        nGetName := !nGetName + 1;
        prefix ^ (string_of_int !nGetName)
      in
      let cy = self#getCy in
      let rec makeTree (re: RegExpSyntax.t) =
        match re with
          | Plus (l, r) ->  let rootName = genName () in 
                            let rootL = makeTree l in 
                            let rootR = makeTree r in
                              Cytoscape.makeTreeNode cy rootName "+"; 
                              Cytoscape.makeTreeEdge cy rootName rootL;
                              Cytoscape.makeTreeEdge cy rootName rootR;
                              rootName
          | Seq (l, r) -> let rootName = genName () in 
                          let rootL = makeTree l in 
                          let rootR = makeTree r in
                            Cytoscape.makeTreeNode cy rootName "."; 
                            Cytoscape.makeTreeEdge cy rootName rootL;
                            Cytoscape.makeTreeEdge cy rootName rootR;
                            rootName
            | Star (re) -> let rootName = genName () in 
                            let root = makeTree re  in 
                              Cytoscape.makeTreeNode cy rootName "*"; 
                              Cytoscape.makeTreeEdge cy rootName root;
                              rootName
            | Symb (b) -> let rootName = genName () in 
                            Cytoscape.makeTreeNode cy rootName (symb2str b);
                            rootName
            | Empty -> "Empty"
            | Zero -> "Zero" in 
        
        ignore (makeTree re1#representation);
        self#updateButtons;
        HtmlPageClient.putCyREButtons(); (*TODO VER DE SEGUIDA*)
        HtmlPageClient.fitBoxRegex ();
        Cytoscape.fit self#getCy_opt;
        let test = RegExpSyntax.toString re1#representation in
          HtmlPageClient.defineRE test

    method accept word = 
      self#operationRE "accept";
      let w = str2word word in
        wordAsList <- w;
        twoBoxes self#getCy_opt;
        re1#startAllTrees w;
        resultTree <- re1#accept w;
        changeCtrlR ((new reController (self#getRE) true) :> controller );
        if (resultTree) then
          (!ListenersRE.resultCountListener ();
          let right = re1#getRightTrees in 
          ignore (re1#printTree right (!ctrlR#getCy));
            !ListenersRE.defineNumberTreesListener ();
            HtmlPageClient.defineTreeButtons ();
            Lwt.return_true)
        else 
          (!ListenersRE.resultCountListener();
          let wrong = re1#getWrongTrees in 
          ignore(re1#printTree wrong (!ctrlR#getCy));
            !ListenersRE.defineNumberTreesListener ();
            HtmlPageClient.defineTreeButtons ();
            Lwt.return_false)

    method fromExpressionToAutomaton =
      self#operationRE "conversion";
      let rep = re1#representation in 
      let exp = new RegularExpression.model (Representation rep) in 
      let auto = PolyModel.re2fa exp in 
      let maton = auto#representation in 
        new FiniteAutomatonGraphics.model (Representation (maton))

	  method updateButtons = 
      List.iter (fun el -> HtmlPageClient.disableButton el) listOnlyAutomataButtons;
      List.iter (fun el -> HtmlPageClient.enableButton el) listOnlyExpressionButtons;
      List.iter (fun el -> HtmlPageClient.disableButton el) listOnlyCFGButtons;
      List.iter (fun el -> HtmlPageClient.enableButton el) listOtherButtons
    
    method getWords v = 
      self#operationRE "accepted words";
        let var = re1#generate v in 
          HtmlPageClient.putWords var

    method defineExample2 =
      twoBoxes self#getCy_opt;
      let text = RegExpSyntax.toString re1#representation in
        HtmlPageClient.putCy2Text text

    method editModel =
      !ListenersRE.editModelListener(); ()

    method printErrors =
      let errors = re1#errors in
        if errors = [] then 
          ()
        else 
          JS.alertStr (String.concat "\n" errors)
    end

  class cfgController (cfg: ContextFreeGrammarGraphics.model) (s:bool) =
    object(self) inherit controller as super
    
    val mutable myCFG = cfg
    
    val side = s
    val cy = if s then None else Some (Cytoscape.initLL1Cy "cy");
   
    method hasModel = true
    
    method operationCFG opName: unit =
      (*FIXME super#operation opName "CFG"*) ()
    
    method model: Model.model =
      (myCFG :> Model.model)
    
    method getCFG = myCFG
    
    method changeCFG res = myCFG <- res
    
    method getModel =
      myCFG#toDisplayString "solution"

    method setTitle =
      oneBox self#getCy_opt;
      HtmlPageClient.defineMainTitle (ContextFreeGrammar.modelDesignation)
  
    method returnType = ContextFreeGrammar.modelDesignation
    
    method defineExample = 
      self#operationCFG "create example";
      self#updateButtons;
      HtmlPageClient.putCyCFGButtons();
      HtmlPageClient.cfgBoxRegex();
      HtmlPageClient.cfgCyClose();
      HtmlPageClient.defineCFG();
      myCFG#createGrammarTableHtml "";
      !ListenersCFG.defineCFGInformationBoxListener()

    method box2CFGShow (f : ContextFreeGrammarGraphics.transformation) =
      self#operationCFG "create example2";
      (*StateVariables.changeCy2ToCFG ();*)
      twoBoxes self#getCy_opt;
      HtmlPageClient.printCFG2Grammar (self#getCFGInfo f.grammar) f.tType (ContextFreeGrammarGraphics.productionsTableId2());
      f.grammar#createGrammarTableHtml (ContextFreeGrammarGraphics.productionsTableId2())

    (*TODO Code with same result but this time for box2*)
    method getCFGInfo cfg =
      let ll1 = cfg#isLL1 in
      let lr = cfg#isLeftRecursive in
      let lf = cfg#isLeftFactoring in
      let pConf = cfg#hasParsingTableConflict in
      let c = cfg#isClean in
      let prod = cfg#isFullyProductive in
      let access = cfg#isFullyAccessible in
        "<span id=\"isLL1\">" ^ (if ll1 then Lang.i18nIsLL1 () else Lang.i18nIsNotLL1 ()) ^ "</span>" ^
        "<span id=\"isLeftRecursive\">" ^ (if lr then Lang.i18nIsLeftRecursive () else Lang.i18nIsNotLeftRecursive ()) ^ "</span>" ^
        "<span id=\"isLeftFactoring\">" ^ (if lf then Lang.i18nIsLeftFactoring () else Lang.i18nIsNotLeftFactoring ()) ^ "</span>" ^
        "<span id=\"hasParsingTableConflict\">" ^ (if pConf then Lang.i18nHasParsingTableConflict () else Lang.i18nHasNotParsingTableConflict ()) ^ "</span>" ^
        "<span id=\"isCFGClean\">" ^ (if c then Lang.i18nIsCFGClean () else Lang.i18nIsNotCFGClean()
                        ^ (if not prod then Lang.i18nNotProd() else "")
                        ^ (if not access then Lang.i18nNotAccess() else "")) ^ "</span>"

    method accept word =
      self#operationCFG "accept";
      if myCFG#isLL1
      then (self#acceptCFGLL1 word; Lwt.return_true)
      else (JS.alertStr (Lang.i18nIsNotLL1()); Lwt.return_false)      

    method private acceptCFGLL1 word = 
      self#startStep word;
      let steps = myCFG#nSteps - 1 in
      let rec tic n =
        match n with
        | 0 -> Lwt.return()
        | _ -> Lwt.bind 
                  (Js_of_ocaml_lwt.Lwt_js.sleep 1.0)
                  (fun () -> self#nextStep; tic (n-1))
      in
      ignore (tic steps)

    method getWords v = 
      self#operationCFG "accepted words";
      let var = myCFG#generate v in 
        HtmlPageClient.putWords var


    method startStep word =
      self#operationCFG "accept start";
      twoBoxes self#getCy_opt;
      HtmlPageClient.cfgCyOpen();
      HtmlPageClient.prepareCFG2Tables ();
      match cy with
        | None -> ();
        | Some cy -> Cytoscape.removeAllElements cy;
      myCFG#createFirstAndFollowTableHtml;
      myCFG#createParsingTableHtml;
      if myCFG#isLL1
        then myCFG#startAccept self#getCy (str2word word)
        else JS.alertStr (Lang.i18nIsNotLL1())
    
    method nextStep =
      self#operationCFG "accept next";
      myCFG#next self#getCy
          
    method backStep = 
      self#operationCFG "accept back";
      myCFG#back self#getCy

    method editModel =
      !ListenersCFG.editModelListener(); ()

  	method updateButtons = 
      List.iter (fun el -> HtmlPageClient.disableButton el) listOnlyAutomataButtons;
      List.iter (fun el -> HtmlPageClient.disableButton el) listOnlyExpressionButtons;
      List.iter (fun el -> HtmlPageClient.enableButton el) listOnlyCFGButtons;
      List.iter (fun el -> HtmlPageClient.enableButton el) listOtherButtons
  
  end

  class exerController (exer: Exercise.exercise) (on: bool) (title: string) =
    object(self) inherit controller as super

      val exer1 = exer

      val title1 = title
      
      val cy = Some (Cytoscape.initCy "cy2") (*TODO Check if needed*)

      method hasModel = false
      
      method locked = true (*Exercises always located on the right*)

      method getExercise =
        exer1

      method setTitle = 
        HtmlPageClient.defineMainTitle (title1)

      method operationEXER opName : unit =
        super#operation opName "Exercise"

      method returnType = RegularExpression.modelDesignation

      method defineExample2 =
        self#operationEXER "create";
        twoBoxes !ctrlL#getCy_opt;
        HtmlPageClient.addEnumTitle();
        let prob = exer1#representation.problem in
          HtmlPageClient.defineEnumProblem prob;
        HtmlPageClient.addPropertiesBox ();
        Set.iter (fun el -> HtmlPageClient.createPropertiesList el "nothing" "properties") exer1#representation.properties;
        HtmlPageClient.addAcceptedTitle ();
        Set.iter (fun el -> HtmlPageClient.createSpanList el "nothing" "inside") exer1#representation.inside;
        HtmlPageClient.addNonAcceptTitle ();
        Set.iter (fun el -> HtmlPageClient.createSpanList el "nothing" "outside") exer1#representation.outside;
        HtmlPageClient.addEnumCheckButton ()

     method checkHelper result (insideErrors, outsideErrors, properties) = 
      self#operationEXER "check exercise";
            HtmlPageClient.defineResult result;
              Set.iter (fun el -> 
                if Set.belongs el properties then HtmlPageClient.createPropertiesList el "error" "properties" 
                else HtmlPageClient.createPropertiesList el "right" "properties") exer1#representation.properties;
              Set.iter (fun el -> 
                if Set.belongs el insideErrors then HtmlPageClient.createSpanList el "error" "inside" 
                else HtmlPageClient.createSpanList el "right" "inside") exer1#representation.inside;
              Set.iter (fun el -> 
                if Set.belongs el outsideErrors then HtmlPageClient.createSpanList el "error" "outside" 
                else HtmlPageClient.createSpanList el "right" "outside") exer1#representation.outside

    end

let createFAController fa lr =
  let c = new faController fa lr in
    if lr then begin 
      ctrlR := (c :> controller);
    end
    else begin 
      ctrlL := (c :> controller);
    end

let createREController re lr =
  let c = new reController re lr in
    if lr then begin 
      ctrlR := (c :> controller);
    end
    else begin 
      ctrlL := (c :> controller);
    end

let createCFGController cfg lr =
  let c = new cfgController cfg lr in
    if lr then begin
      ctrlR := (c :> controller);
    end
    else begin
      ctrlL := (c :> controller);
    end

let createExerController ex lr title =
  let c = new exerController ex lr title in
    if lr then begin 
      ctrlR := (c :> controller);
    end
    else begin 
      ctrlL := (c :> controller);
    end


module Controller
=
  struct
    let listColors = [|"Red"; "Yellow"; "Cyan"; "Green"; "Indigo"; "Blue"; "Magenta"; "Sienna"; "Violet"; "Orange"; "Lime"; "Teal"; "SteelBlue"; "Silver"; "Olive"; "Salmon"; "Crimson"; "Purple"; "DarkKhaki"; "PowderBlue"|]
    let listColorsBig: string array ref = ref [||];;

    let setTitle () =
      if !ctrlR#locked then 
        !ctrlR#setTitle
      else 
        !ctrlL#setTitle

    let closeLeftAction () =
      match !ctrlR#locked with
      | false -> 
        HtmlPageClient.clearBox1 ();
        (match !ctrlR#hasModel with
        | true -> (*passa para a esquerda*)
          let kind = !ctrlR#model#id.kind in
          (if kind = FiniteAutomatonGraphics.modelDesignation()
          then createFAController !ctrlR#getFA false
          else if kind = ContextFreeGrammarGraphics.modelDesignation()
          then createCFGController !ctrlR#getCFG false
          else ());
          !ctrlL#defineExample
        | false -> (*apagar esquerda e direita*)
          !changeToControllerCtrlLeft ()
        );
        oneBox !ctrlL#getCy_opt;
      | true -> (*apagar apenas esquerda*)
        HtmlPageClient.clearBox1 ();
        !changeToControllerCtrlLeft ();
      !ctrlL#updateButtons;
      setTitle();;
      
   let conversionTo n =
    twoBoxes !ctrlL#getCy_opt;
    match n with
    | 1 -> let re = !ctrlL#automatonToRegExp in 
            createREController re true;
            !ctrlR#defineExample2
    | 2 -> let aut = !ctrlL#fromExpressionToAutomaton in
            createFAController aut true;
            !ctrlR#defineExample2;
            Cytoscape.fit !ctrlR#getCy_opt;;
   
    Listeners.closeRightListener := 
      fun () -> !ctrlR#closeRightAction;
                !ctrlL#resetStyle;
                oneBox (!ctrlL#getCy_opt);
                setTitle();;

    Listeners.defineInformationBoxListener :=
      fun () -> ( let automaton = !ctrlL#getFA in 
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

    ListenersFA.paintAllProductivesListener :=
      fun () -> (!ctrlL#resetStyle;
      (!ctrlL#getFA)#productivePainting !ctrlL#getCy);;

    ListenersFA.paintAllReachableListener := 
      fun () -> !ctrlL#resetStyle;
      (!ctrlL#getFA)#reachablePainting !ctrlL#getCy;;

    ListenersFA.paintAllUsefulListener :=
      fun () -> !ctrlL#resetStyle;
      (!ctrlL#getFA)#usefulPainting !ctrlL#getCy;;

    ListenersFA.cleanUselessListener :=
      fun () -> if ((!ctrlL#getFA)#areAllStatesUseful) then 
                  JS.alertStr (Lang.i18nAlertClean ())
                else 
                  (let auto = (!ctrlL#getFA)#cleanUselessStates1 !ctrlL#getCy in 
                  twoBoxes !ctrlL#getCy_opt;
                  createFAController auto true;
                  !ctrlR#defineExample2;
                  Cytoscape.fit !ctrlR#getCy_opt;);;
  
    ListenersFA.getDeterministicListener :=
      fun () -> if ((!ctrlL#getFA)#isDeterministic) then 
                  JS.alertStr (Lang.i18nAlertDeterministic ())
                else 
                  (let auto = (!ctrlL#getFA)#toDeterministic1 in 
                  twoBoxes !ctrlL#getCy_opt;
                  createFAController auto true;
                  !ctrlR#defineExample2;
                  Cytoscape.fit !ctrlR#getCy_opt);;

    let getRandom() = 
      let test = Random.int 16777215 in
      Printf.sprintf "#%06x" test

    let setColor number =
      if (number <= 20) then 
        listColorsBig := listColors
      else 
        (for i=0 to 19 do 
          Array.set !listColorsBig i (Array.get listColors i)
          done;
        for i=20 to number-1 do
          let newColor = getRandom () in 
            Array.set !listColorsBig i newColor
        done);;

    ListenersFA.defineMinimizedListener :=
      fun () -> if ((!ctrlL#getFA)#isDeterministic) then
                  if ((!ctrlL#getFA)#isMinimized) then 
                    JS.alertStr (Lang.i18nAlertMinimum ())
                  else 
                    (let auto = (!ctrlL#getFA)#minimize1 in 
                    twoBoxes !ctrlL#getCy_opt;
                    createFAController auto true;
                    let number = (!ctrlL#getFA)#getColors in
                      setColor number;
                    !ctrlR#defineMinimize !listColorsBig number;)
                else 
                  JS.alertStr (Lang.i18nAlertNeedsDeterministic ());;

    Listeners.createTextListener :=
      fun () -> (let txt = !Listeners.text in
        let j = JSon.parse txt in
          let kind = JSon.fieldString j "kind" in
            if FiniteAutomaton.modelDesignation = kind then
              (HtmlPageClient.clearBox1 ();
                let fa = new FiniteAutomatonGraphics.model (JSon j) in 
                createFAController fa false;
              !ctrlL#defineExample)
            else
              if RegularExpressionGraphics.modelDesignation() = kind then
                (HtmlPageClient.clearBox1 ();
                  let re = new RegularExpressionGraphics.model (JSon j) in 
                  createREController re false;
                  !ctrlL#defineExample)
              else
                if ContextFreeGrammarGraphics.modelDesignation() = kind then
                  (HtmlPageClient.clearBox1 ();
                    let cfg = new ContextFreeGrammarGraphics.model (JSon j) in 
                    createCFGController cfg false;
                    !ctrlL#defineExample)
                else 
                  (HtmlPageClient.clearBox2 ();
                    let enu = new Exercise.exercise (JSon j) in 
                    createExerController enu true "exercise";
                    !ctrlR#defineExample2);
              setTitle();
              !ctrlL#printErrors);;

    Listeners.closeLeftListener := 
    fun () -> 
      (closeLeftAction ();
      setTitle () );;
           
    Listeners.showModelListener := 
      fun () -> HtmlPageClient.twoBoxes ();
                changeCtrlR (textCtrl :> controller);
                let getInfo = JSon.toString ((!ctrlL#model)#toJSon) in
                HtmlPageClient.showModelInfo getInfo;
                Cytoscape.fit !ctrlL#getCy_opt;;

    ListenersRE.resultCountListener := 
      fun () -> 
        if (!ctrlL#getResultTree)  then 
          HtmlPageClient.putTreeResult (Lang.i18nWordAccepted ())
        else 
          (HtmlPageClient.putTreeResult (Lang.i18nWordNotAccepted ()));
          let blah = !ctrlL#getRE in 
          let blah2 = !ctrlL#getWordAsList() in 
          let (right, wrong) = blah#countRightTrees blah2 in 
            let textt = (Lang.i18nExists ()) ^ (string_of_int (right)) ^ (Lang.i18nGoodDerivations ()) in
              HtmlPageClient.putTreeGoodDerivations textt;
            let textt1 = (Lang.i18nExists ()) ^ (string_of_int (wrong)) ^ (Lang.i18nBadDerivations ()) in
              HtmlPageClient.putTreeBadDerivations textt1;;
        
    ListenersRE.defineNumberTreesListener :=
      fun () -> 
        let pos = (!ctrlL#getRE)#position in 
        let leng = (!ctrlL#getRE)#length in 
        let textt = (string_of_int (pos)) ^ (Lang.i18nBy ()) ^ (string_of_int (leng)) in 
          HtmlPageClient.putTreeNumbers textt;;
    
    ListenersRE.previousTreeListener :=
      fun () -> 
        let back = (!ctrlL#getRE)#back in
        let cy = !ctrlR#getCy in
        Cytoscape.removeAllElements cy;
        ignore ((!ctrlL#getRE)#printTree back cy);
          !ListenersRE.defineNumberTreesListener ();;
    
    ListenersRE.nextTreeListener := 
      fun () ->
        let next = (!ctrlL#getRE)#next in
        let cy = !ctrlR#getCy in
        Cytoscape.removeAllElements cy;
        ignore ((!ctrlL#getRE)#printTree next cy); 
          !ListenersRE.defineNumberTreesListener ();;
                
    ListenersEXER.checkExerciseListener :=
      fun () -> (
          let model = !ctrlL#model in 
          JS.log (model);
          let result = model#checkExercise (!ctrlR#getExercise) in
          let (insideErrors, outsideErrors, properties) = model#checkExerciseFailures (!ctrlR#getExercise) in 
            !ctrlR#checkHelper result (insideErrors, outsideErrors, properties);
      );;
        
    ListenersEXER.clearExerciseListener :=
      fun () -> (
        HtmlPageClient.oneBox ();
        let element = Dom_html.getElementById "cy2" in
          element##.innerHTML := Js.string "";
        changeCtrlR (zeroCtrl);
        JS.log ("antes");
        setTitle ();
        JS.log ("depois")
        );;

  ListenersRE.changeDirectionListener :=  fun () -> 
    let newDir = (Cytoscape.changeDirection !ctrlL#getCy !ctrlL#getLayoutDir) in
    !ctrlL#changeLayoutDir newDir;;

  ListenersFA.removeNode := fun () -> !ctrlL#eliminateNode !Listeners.elementId;;

  ListenersFA.turnFinal := fun () -> JS.log ("Veio mais à frente"); !ctrlL#turnFinalNode !Listeners.elementId;;

  ListenersFA.addNode := fun () -> !ctrlL#addNode !Listeners.elementId;;

  ListenersFA.removeTypeFinal := fun () -> !ctrlL#removeFinalNode !Listeners.elementId;;

  ListenersFA.turnNodeInitial := fun () -> !ctrlL#addInitialNode !Listeners.elementId;;

  ListenersFA.addInitialNode := fun () -> !ctrlL#addInitialNode !Listeners.elementId;;

  ListenersFA.addFinalNode := fun () -> !ctrlL#addFinalNode !Listeners.elementId;;

  ListenersFA.addTransition := fun () -> !ctrlL#createTransition ;;
  
  ListenersCFG.defineCFGInformationBoxListener :=
    fun () -> (let cfg = !ctrlL#getCFG in 
    HtmlPageClient.defineInformationBoxAutomaton();
    let ll1 = cfg#isLL1 in 
      HtmlPageClient.getIsLL1 ll1;
    let lr = cfg#isLeftRecursive in 
      HtmlPageClient.getIsLeftRecursive lr;
    let lf = cfg#isLeftFactoring in 
      HtmlPageClient.getIsLeftFactoring lf;
    let pConf = cfg#hasParsingTableConflict in
      HtmlPageClient.getHasParsingTableConflict pConf;
    let c = cfg#isClean in
    let prod = cfg#isFullyProductive in
    let access = cfg#isFullyAccessible in
      HtmlPageClient.getIsCFGClean c prod access);;

      
    ListenersCFG.cleanCFGListener :=
      fun () -> let cfg = !ctrlL#getCFG in
                if ( not cfg#isClean ) 
                then ( let newCfg = cfg#clean1 in
                  createCFGController newCfg.grammar true;
                  !ctrlL#box2CFGShow newCfg)
                else JS.alertStr (Lang.i18nAlertIsClean());;
    
    ListenersCFG.previousNewCFGListener :=
      fun () -> let newCFG = (!ctrlL#getCFG)#getPreviousTransformed in
                createCFGController newCFG.grammar true;
                HtmlPageClient.printCFG2Grammar (!ctrlL#getCFGInfo newCFG.grammar) newCFG.tType (ContextFreeGrammarGraphics.productionsTableId2());
                newCFG.grammar#createGrammarTableHtml (ContextFreeGrammarGraphics.productionsTableId2());;

    ListenersCFG.nextNewCFGListener :=
      fun () -> let newCFG = (!ctrlL#getCFG)#getNextTransformed in
                createCFGController newCFG.grammar true;
                HtmlPageClient.printCFG2Grammar (!ctrlL#getCFGInfo newCFG.grammar) newCFG.tType (ContextFreeGrammarGraphics.productionsTableId2());
                newCFG.grammar#createGrammarTableHtml (ContextFreeGrammarGraphics.productionsTableId2());;

    ListenersCFG.removeLeftRecursionListener :=
      fun () -> let cfg = !ctrlL#getCFG in
                if cfg#isLeftRecursive
                then ( let newCfg = cfg#removeLeftRecursion1 in
                  createCFGController newCfg.grammar true;
                  !ctrlL#box2CFGShow newCfg)
                else JS.alertStr (Lang.i18nAlertNotLeftRecursive());;
      
    ListenersCFG.leftFactoringListener :=
      fun () -> let cfg = !ctrlL#getCFG in
                if cfg#isLeftFactoring
                then ( let newCfg = cfg#leftFactoring1 in
                  createCFGController newCfg.grammar true;
                  !ctrlL#box2CFGShow newCfg)
                else JS.alertStr (Lang.i18nAlertNotLeftFactoring());;
    
    ListenersCFG.removeEpsilonListener :=
      fun () -> let cfg = !ctrlL#getCFG in
                if cfg#hasEmptyProductions
                then ( let newCfg = cfg#removeEmptyProductions1 in
                  createCFGController newCfg.grammar true;
                  !ctrlL#box2CFGShow newCfg)
                else JS.alertStr (Lang.i18nAlertNoEmptyProductions());;

    ListenersCFG.removeUnitListener :=
      fun () -> let cfg = !ctrlL#getCFG in
                if cfg#hasUnitProductions
                then ( let newCfg = cfg#removeUnitProductions1 in
                  createCFGController newCfg.grammar true;
                  !ctrlL#box2CFGShow newCfg)
                else JS.alertStr (Lang.i18nAlertNoUnitProductions());;

    ListenersCFG.transformLL1Listener :=
      fun () -> let cfg = !ctrlL#getCFG in
                if not cfg#isLL1
                then ( let newCfg = cfg#transformToLL1X in
                  createCFGController newCfg.grammar true;
                  !ctrlL#box2CFGShow newCfg)
                else JS.alertStr (Lang.i18nAlertIsLL1());;

    ListenersCFG.tablesListener :=
      fun () -> let cfg = !ctrlL#getCFG in
                (*FIXME StateVariables.changeCy2ToCFGTables ();*)
                twoBoxes !ctrlL#getCy_opt;
                HtmlPageClient.prepareCFG2Tables ();
                cfg#createFirstAndFollowTableHtml;
                cfg#createParsingTableHtml;;
    
    ListenersCFG.recursiveDescedentParserListener :=
      fun () -> let cfg = !ctrlL#getCFG in
                if not cfg#isLL1
                then JS.alertStr (Lang.i18nIsNotLL1())
                else  (
                  (*FIXME StateVariables.changeCy2RDParser ();*)
                  twoBoxes !ctrlL#getCy_opt;
                  let optsList = cfg#rdparserOpts in
                  HtmlPageClient.prepareCFG2RecursiveDescedentParser optsList (!ctrlL#getCFG#generateRecursiveDescendentParser));;
    
		ListenersCFG.simpleToggleListener :=
			fun () -> let cfg = !ctrlL#getCFG in
								cfg#toggleSimplified;
                let elem = Dom_html.getElementById_opt (ContextFreeGrammarGraphics.firstFollowTableId()) in
                match elem with
                | None -> ()
                | Some e -> let otherE = Dom_html.getElementById (ContextFreeGrammarGraphics.parsingTableId()) in
                            e##.innerHTML := Js.string "";
                            otherE##.innerHTML := Js.string "";
                            cfg#createFirstAndFollowTableHtml;
                            cfg#createParsingTableHtml;;

    ListenersFA.removeTransition := fun () -> 
      (if String.length !Listeners.symb > 1 then
        (let text = JS.prompt (Lang.i18nWhichTransition ()) "c" in 
        match Js.Opt.to_option text with
        | None -> ()
        | Some v -> let symbFromString = symb (Js.to_string v)  in 
                    !ctrlL#eliminateTransition (!Listeners.startId, symbFromString, !Listeners.endId)
        )
      else 
        (let c4 = symb !Listeners.symb in
          !ctrlL#eliminateTransition (!Listeners.startId, c4, !Listeners.endId)));;

    let createModelPrep titleTxt otherTxt textAreaString okAction =
      let modelContent = HtmlPageClient.editModelContent titleTxt otherTxt textAreaString okAction in
      HtmlPageClient.setModal (Js.Unsafe.coerce modelContent);
      HtmlPageClient.showModalWindow ()
    
    let createModelPrepFA textAreaString okAction =
      createModelPrep (Lang.i18nMainTitle1()) (Lang.i18nInstructionsFA()) textAreaString okAction
    
    let createModelPrepRE textAreaString okAction =
      createModelPrep (Lang.i18nMainTitle2()) "" textAreaString okAction
      
    let createModelPrepCFG textAreaString okAction =
      createModelPrep (Lang.i18nMainTitle4()) (Lang.i18nInstructionsCFG()) textAreaString okAction
    
    let createFA () =
      createModelPrepFA "START" (fun () -> !ListenersFA.createModelListener())
      

    let createRE () =
      createModelPrepRE "ab" (fun () -> !ListenersRE.createModelListener())

    let createCFG () =
      createModelPrepCFG "S -> [ S ] | A\nA -> a" (fun () -> !ListenersCFG.createModelListener())
    
    let extractStringFromTextArea () =
      match Dom_html.getElementById_coerce "modelStringContainer" Dom_html.CoerceTo.textarea with
                | None -> ""
                | Some textarea -> Js.to_string textarea##.value;;
    
    Listeners.createModelListener :=
      fun () -> match Dom_html.getElementById_coerce "selectNewModel" Dom_html.CoerceTo.select with
                | None -> ()
                | Some select -> let value = Js.to_string select##.value in
                                  JS.log value;
                                  if value = "optionNewAutomaton" then createFA () else
                                  if value = "optionNewRegularExpression" then createRE () else
                                  if value = "optionNewContextFreeGrammar" then createCFG ();
                                  select##.selectedIndex := 0;;

    let cfgStr2Model str = (*TODO Where to put this?*)
      let open CFGSyntax in
      let splitStr = String.split_on_char '\n' str in
      let initialRule = Set.make [List.hd splitStr] in
      let otherRules = Set.make (List.tl splitStr) in
      let initialParsedRule = CFGSyntax.parse initialRule in
      let initial = (Set.nth initialParsedRule 0).head in
      let parsedRules = CFGSyntax.parse (Set.union initialRule otherRules) in
      let variables = Set.add initial (Set.map (fun {head = h; _} -> h) parsedRules) in
      let alphabet = Set.flatMap (fun {head = h; body = b} -> Set.make (List.filter (fun s -> not (Set.belongs s variables)) b) ) parsedRules in
      new ContextFreeGrammarGraphics.model (Arg.Representation {
	      alphabet = alphabet;
	      variables = variables;
	      initial = initial;
	      rules = parsedRules
	    } );;

    let grammar2Str (rep:ContextFreeGrammarGraphics.t) = (*TODO Where to put this?*)
      let open CFGSyntax in
      let initialRules = Set.filter (fun {head = h; _} -> h = rep.initial) rep.rules in
      let nonInitialRules = Set.filter (fun {head = h; _} -> h <> rep.initial) rep.rules in
      let initialRulesStrLst = CFGSyntax.toStringList initialRules in
      let nonInitialRulesStrLst = CFGSyntax.toStringList nonInitialRules in
      let rulesList = initialRulesStrLst @ nonInitialRulesStrLst in
      let rec toString l =
        match l with
        | [] -> ""
        | x::xs -> x ^ "\n" ^ (toString xs)
      in
        toString rulesList;;

    ListenersFA.createModelListener := 
      fun () -> try
                  let str = extractStringFromTextArea() in
                  let defaultFA = new FiniteAutomatonGraphics.model (Representation {
                    alphabet = Set.empty;
                    states = Set.make [str]; 
                    initialState = str;
                    transitions = Set.empty;
                    acceptStates = Set.empty
                    }) in
                  HtmlPageClient.hideModalWindow();
                  oneBox !ctrlL#getCy_opt;
                  HtmlPageClient.clearBox1();
                  createFAController defaultFA false;
                  !ctrlL#defineExample;
                  setTitle()
                with
                  _ -> JS.alert (Lang.i18nErrorParsing());;
                  
    ListenersRE.createModelListener :=
      fun () ->try
                  let str = extractStringFromTextArea() in
                  let reStr = new RegularExpressionGraphics.model (Representation (RegExpSyntax.parse str)) in
                  HtmlPageClient.hideModalWindow();
                  oneBox !ctrlL#getCy_opt;
                  HtmlPageClient.clearBox1();
                  createREController reStr false;
                  !ctrlL#defineExample;
                  setTitle()
                with
                  _ -> JS.alert (Lang.i18nErrorParsing());;
    
    ListenersCFG.createModelListener :=
      fun () -> try 
                  let str = extractStringFromTextArea() in
                  let cfgModel = cfgStr2Model str in
                  HtmlPageClient.hideModalWindow();
                  oneBox !ctrlL#getCy_opt;
                  HtmlPageClient.clearBox1();
                  createCFGController cfgModel false;
                  !ctrlL#defineExample;
                  setTitle()
                with
                  _ -> JS.alert (Lang.i18nErrorParsing());;

    Listeners.editModelListener :=
      fun () -> !ctrlL#editModel;;

    ListenersFA.editModelListener :=
      fun () -> JS.alert (Lang.i18nModelEditFA());;
    
    ListenersRE.editModelListener :=
      fun () -> createModelPrepRE (RegExpSyntax.toString !ctrlL#getRE#representation) (fun () -> !ListenersRE.createModelListener());;
    
    ListenersCFG.editModelListener :=
      fun () -> createModelPrepCFG (grammar2Str !ctrlL#getCFG#representation) (fun () -> !ListenersCFG.createModelListener());;
    
    ListenersFA.renameNodeListener :=
      fun () -> !ctrlL#renameState
  end
