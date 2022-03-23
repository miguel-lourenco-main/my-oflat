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

    class virtual controller =
    object(self)

      val mutable cy = None
      val mutable cy2 = None
      val mutable layoutDir = None
(*      val virtual cy : Cytoscape.cytoscape Js_of_ocaml.Js.t*)
(*      val virtual side : bool (*false = left; true = right*)*)

      val listOnlyAutomataButtons = ["backwards"; "start"; "forward"; "clearAuto"; "selectRegex"]
      val listOnlyExpressionButtons = ["selectAutomaton"]
      val listOnlyCFGButtons = ["testing"; "generate"; "backwards"; "start"; "forward"]
      val listOtherButtons = ["testing"; "generate"; "fitGraph"]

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
      
      (*TODO Change to only one immutable cy*)
      method getCy: Cytoscape.cytoscape Js_of_ocaml.Js.t = 
        match cy with
          | None -> failwith "getCy"
          | Some cy -> cy
      method getCy2: Cytoscape.cytoscape Js_of_ocaml.Js.t = 
        match cy2 with
          | None -> failwith "getCy2"
          | Some cy2 -> cy2
      method getCy2_1: Cytoscape.cytoscape Js_of_ocaml.Js.t option = cy2
      method getCy_1: Cytoscape.cytoscape Js_of_ocaml.Js.t option = cy
      method setCy2 cy =
        cy2 <- Some (cy)
      
(*      method getCy = cy*)
      method oneBox (cy : Cytoscape.cytoscape Js_of_ocaml.Js.t) : unit =
        HtmlPageClient.oneBox();
        Cytoscape.fit cy
      method twoBoxes (cy : Cytoscape.cytoscape Js_of_ocaml.Js.t) : unit  = 
        HtmlPageClient.twoBoxes();
        Cytoscape.fit cy
(*      method getCyContainer =*)
(*        match side with*)
(*        | false -> "cy"*)
(*        | true -> "cy2"*)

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
      

      method returnAutomata : FiniteAutomatonGraphics.model = failwith "return automata"
      method getFA : FiniteAutomatonGraphics.model = failwith "get automata"
      method getRE : RegularExpressionGraphics.model = failwith "get RE"
      method returnCFG : ContextFreeGrammarGraphics.model = failwith "get CFG"
      method getExercise : Exercise.exercise = failwith "get RE"
      method getResultTree : bool = failwith "get Result Tree"
      method getWordAsList () : char list = failwith "get word as list"

      method createModel : unit = failwith "create model"
      
      method box2CFGShow (f : ContextFreeGrammarGraphics.transformation) = ()
      method getCFGInfo (g : ContextFreeGrammarGraphics.model) = ""
    end

class faController (fa: FiniteAutomatonGraphics.model) (s: bool)=
  object(self) inherit controller as super

    val mutable myFA = fa

    val side = s

    method hasModel = true

    method operationFA opName : unit =
        super#operation opName "FA"

    method model: Model.model = 
      (myFA :> Model.model) 

    method resetStyle = 
      Graphics.resetStyle()

    method returnAutomata =
      myFA

    method changeAutomata res =
      myFA <- res

    method getModel = 
      myFA#toDisplayString "solution"
      
    method initGraph () = 
      if side then
        cy2 <- Some (Cytoscape.initCy2())
      else 
      cy <- Some (Cytoscape.initCy())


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
      self#oneBox self#getCy;
      HtmlPageClient.defineMainTitle (FiniteAutomaton.modelDesignation)

    method returnType = FiniteAutomaton.modelDesignation

    method startGraph = self#defineExample (*TODO Remove this call, call defineExample directly*)

    method defineExample =
      self#operationFA "create example";
      self#updateButtons;
      HtmlPageClient.putCyAutomataButtons ();
      HtmlPageClient.closeBoxRegex ();
      self#initGraph();
      myFA#drawExample self#getCy;
      !Listeners.defineInformationBoxListener();
      Cytoscape.fit self#getCy

    method defineExample2 = 
      JS.log "[defineExample2] 1";
      self#initGraph();
      JS.log "[defineExample2] 2";
      myFA#drawExample1 self#getCy2;
      JS.log "[defineExample2] 3";
      !Listeners.defineInformationBoxListener()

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
                  let c3 = String.get (Js.to_string c3) 0 in
                  if c3 == '~' then 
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
          Cytoscape.destroyGraph cy;
          let cy = self#getCy in 
          myFA#drawExample cy;
          !Listeners.defineInformationBoxListener()

    method eliminateTransition (v1, c3, v2) =
      self#operationFA "erase transition";
      if (Set.belongs (v1, c3, v2) myFA#representation.transitions) then
        (myFA <- (myFA#eliminateTransition(v1, c3, v2));
      Cytoscape.removeEdge self#getCy v1 (String.make 1 c3) v2;
        !Listeners.defineInformationBoxListener())
      else 
        JS.alertStr ((Lang.i18nAlertTheTransition ()) ^ "(" ^ v1 ^ ", " ^ String.make 1 c3 ^ ", " ^ v2 ^ ")" ^ (Lang.i18nAlertDoNotExists ()))
    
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

    method accept word = 
      self#operationFA "accept";
        let w = myFA#stringAsList1 word in
        myFA#accept3 w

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
      myFA#startAccept
    
    method nextStep =
      self#operationFA "accept next";
      myFA#next
          
    method backStep = 
      self#operationFA "accept back";
      myFA#back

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
      self#initGraph ();
      myFA#paintMinimization listColors;
      myFA#drawMinimize self#getCy2 listColors number;
        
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

      val mutable step = 0
    
      val mutable re = new RegularExpressionGraphics.model (Representation Empty)
      val mutable resultTree = false
      val mutable wordAsList = []

    method hasModel = true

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

    method initGraph () = 
      if side then
        cy2 <- Some (Cytoscape.startTree1())
      else 
      cy <- Some (Cytoscape.startTree())

    method setTitle = 
      self#oneBox self#getCy;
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
      self#initGraph();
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
                            Cytoscape.makeTreeNode cy rootName (String.make 1 b);
                            rootName
            | Empty -> "Empty"
            | Zero -> "Zero" in 
        
        ignore (makeTree re1#representation);
        self#updateButtons;
        HtmlPageClient.putCyREButtons();
        HtmlPageClient.fitBoxRegex ();
        Cytoscape.fit self#getCy;
        let test = RegExpSyntax.toString re1#representation in
          HtmlPageClient.defineRE test

    method accept word = 
      self#operationRE "accept";
      let w = (re1#stringAsList1 word) in
        wordAsList <- w;
        self#twoBoxes self#getCy;
        cy2 <- Some (Cytoscape.startTree1 ());
        re1#startAllTrees w;
        resultTree <- re1#accept w;
        Cytoscape.fit self#getCy;
        Cytoscape.fit self#getCy2;
        if (resultTree) then
          (!Listeners.resultCountListener ();
          let right = re1#getRightTrees in 
          ignore (re1#printTree right (self#getCy2));
            !Listeners.defineNumberTreesListener ();
            HtmlPageClient.defineTreeButtons ();
            Lwt.return_true)
        else 
          (!Listeners.resultCountListener();
          let wrong = re1#getWrongTrees in 
          ignore(re1#printTree wrong (self#getCy2));
            !Listeners.defineNumberTreesListener ();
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
      self#twoBoxes self#getCy;
      let text = RegExpSyntax.toString re1#representation in
        HtmlPageClient.putCy2Text text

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
   
    method hasModel = true
    
    method operationCFG opName: unit =
      (*FIXME super#operation opName "CFG"*) ()
    
    method model: Model.model =
      (myCFG :> Model.model)
    
    method returnCFG = myCFG
    
    method changeCFG res = myCFG <- res
    
    (*TODO What is this?*)
    method getModel =
      myCFG#toDisplayString "solution"
      
    method initGraph =
      cy <- Some (Cytoscape.initCy())

    method setTitle =
      self#oneBox self#getCy;
      HtmlPageClient.defineMainTitle (ContextFreeGrammar.modelDesignation)
  
    method returnType = ContextFreeGrammar.modelDesignation
   
    
    method defineExample = 
      self#operationCFG "create example";
      self#updateButtons;
      HtmlPageClient.putCyCFGButtons();
      HtmlPageClient.cfgBoxRegex();
      HtmlPageClient.cfgCyClose();
      HtmlPageClient.defineCFG();
      self#initGraph;
      myCFG#createGrammarTableHtml "";
      !ListenersCFG.defineCFGInformationBoxListener()
      
    method box2CFGShow (f : ContextFreeGrammarGraphics.transformation) =
      self#operationCFG "create example2";
      (*StateVariables.changeCy2ToCFG ();*)
      self#twoBoxes self#getCy;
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
      JS.log "ENTREI no ACCEPT!";
      if myCFG#isLL1
      then (self#acceptCFGLL1 word; Lwt.return_true)
      else (JS.alertStr (Lang.i18nIsNotLL1()); Lwt.return_false)      

    method private acceptCFGLL1 word = 
      JS.log "ENTREI no ACCEPTCFGLL1!";
      self#startStep word;
      let steps = myCFG#nSteps - 1 in
      let rec tic n =
        match n with
        | 0 -> Lwt.return()
        | _ -> Lwt.bind 
                  (Js_of_ocaml_lwt.Lwt_js.sleep 1.0)
                  (fun () -> self#nextStep; tic (n-1))
      in
(*      ignore (tic steps)*) ()

    method getWords v = 
      self#operationCFG "accepted words";
      let var = myCFG#generate v in 
        HtmlPageClient.putWords var

(*    method private printCFGStep cfg = *)
(*      HtmlPageClient.prepareCFG2Tables ();*)
(*(*      myCFG#createFirstAndFollowTableHtml;*)*)
(*(*      myCFG#createParsingTableHtml*)*)


    method startStep word =
      self#operationCFG "accept start";
      self#twoBoxes self#getCy;
      HtmlPageClient.cfgCyOpen();
      HtmlPageClient.prepareCFG2Tables ();
      myCFG#createFirstAndFollowTableHtml;
      myCFG#createParsingTableHtml;
      if myCFG#isLL1
        then (myCFG#startAccept (Util.str2word word)
              (*self#printCFGStep myCFG*))
        else JS.alertStr (Lang.i18nIsNotLL1())
    
    method nextStep =
      self#operationCFG "accept next";
      (*self#printCFGStep myCFG;*)
      myCFG#next
          
    method backStep = 
      self#operationCFG "accept back";
      (*self#printCFGStep myCFG;*)
      myCFG#back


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
        HtmlPageClient.twoBoxes ();
        HtmlPageClient.putEnumButton ();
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

  class textController = 
    object(self) inherit controller as super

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

  
let changeCtrlL (nc: controller) =
	ctrlL := nc;;

let changeCtrlR (nc: controller) =
    ctrlR := nc;;

let _ = changeCtrlL (zeroCtrl);
        changeCtrlR (zeroCtrl);;

changeToTextCtrlRight := fun () -> (changeCtrlR (textCtrl :> controller));;
changeToControllerCtrlRight := fun () -> (changeCtrlR (zeroCtrl));;
changeToControllerCtrlLeft := fun () -> (changeCtrlL (zeroCtrl));;

module Controller
=
  struct
    let listColors = [|"Red"; "Yellow"; "Cyan"; "Green"; "Indigo"; "Blue"; "Magenta"; "Sienna"; "Violet"; "Orange"; "Lime"; "Teal"; "SteelBlue"; "Silver"; "Olive"; "Salmon"; "Crimson"; "Purple"; "DarkKhaki"; "PowderBlue"|]
    let listColorsBig: string array ref = ref [||];;

    let setTitle () =
      if !ctrlR#locked then 
        !ctrlR#setTitle
      else 
        !ctrlL#setTitle;;

(*    let substituteBox1 () =*)
(*      JS.log "substituteBox1";*)
(*      if !ctrlR#getIsOn then *)
(*        HtmlPageClient.clearBox1 !ctrlL#getCy_1*)
(*      else *)
(*        (HtmlPageClient.clearBox1 !ctrlL#getCy_1;*)
(*        HtmlPageClient.clearBox2_1 !ctrlR#getCy2_1;*)
(*        HtmlPageClient.oneBox ());;*)

(*    let substituteBox2 () =*)
(*      JS.log "substituteBox2";*)
(*      if (!ctrlR#getIsOn = true) then *)
(*        (HtmlPageClient.clearBox2_1 !ctrlR#getCy2_1;*)
(*        let element = Dom_html.getElementById "cy2" in*)
(*          element##.innerHTML := Js.string "";*)
(*        !ctrlR#setIsOn false)*)
(*      else *)
(*        (HtmlPageClient.clearBox2_1 !ctrlR#getCy2_1;*)
(*        HtmlPageClient.twoBoxes ());*)
(*      match !ctrlL#getCy_1 with *)
(*        |None -> ()*)
(*        | Some cy -> Cytoscape.fit cy;;*)

    let closeLeftAction () =
      Firebug.console##log "[Controller] closeLeftAction";
      Firebug.console##log ("Is right controller locked? " ^ (string_of_bool !ctrlR#locked));
      Firebug.console##log ("Is right controller hasModel? " ^ (string_of_bool !ctrlR#hasModel));
      (match !ctrlR#locked with
      | false -> 
        HtmlPageClient.clearBox1 ();
        !ctrlL#oneBox !ctrlL#getCy;
        (match !ctrlR#hasModel with
        | true -> (*passa para a esquerda*)
          (match !ctrlR#model#id.kind with (*TODO Is there any way to not use this match?*)
            | "finite automaton" ->
              let newAutomata = !ctrlR#returnAutomata in 
                createFAController newAutomata false;
            | "context free grammar" ->
              let newCFG = !ctrlR#returnCFG in 
                createCFGController newCFG false;
            | _ -> ()
          );
          !ctrlL#defineExample;
          !Listeners.defineInformationBoxListener();
          HtmlPageClient.clearBox2 ();
          !changeToControllerCtrlRight ();
        | false -> (*apagar esquerda e direita*)
          HtmlPageClient.clearBox2 ();
          !changeToControllerCtrlLeft ();
          !changeToControllerCtrlRight ();)
      | true -> (*apagar apenas esquerda*)
        Firebug.console##log "[Controller] !ctrlR#locked = true - 1";
        HtmlPageClient.clearBox1 ();
        Firebug.console##log "[Controller] !ctrlR#locked = true - 2";
        !changeToControllerCtrlLeft ();
        Firebug.console##log "[Controller] !ctrlR#locked = true - 3");
      !ctrlL#updateButtons;
      setTitle();;
      
(*      match !ctrlR#getCy2_1 with*)
(*        | None -> (HtmlPageClient.oneBox ();*)
(*                  HtmlPageClient.clearBox1 !ctrlL#getCy_1;*)
(*                  let cy = Dom_html.getElementById "buttonBox" in*)
(*                    cy##.innerHTML := Js.string "";*)
(*                  let rexp = Dom_html.getElementById "regExp" in*)
(*                    rexp##.innerHTML := Js.string "";*)
(*                  let infoBox = Dom_html.getElementById "infoBox" in*)
(*                    infoBox##.innerHTML := Js.string "";*)
(*                  let title = Dom_html.getElementById "mainTitle" in*)
(*                    title##.innerHTML := Js.string "";*)
(*                  !ctrlL#updateButtons;*)
(*                  !changeToControllerCtrlLeft ();*)
(*                  !changeToControllerCtrlRight ();*)
(*                  setTitle())*)
(*        | Some cy2 -> (HtmlPageClient.oneBox ();*)
(*                      HtmlPageClient.clearBox1 !ctrlL#getCy_1;*)
(*                      let newAutomata = !ctrlR#returnAutomata in *)
(*                        createFAController newAutomata false;*)
(*                      !ctrlL#defineExample();*)
(*                      !Listeners.defineInformationBoxListener();*)
(*                      HtmlPageClient.clearBox2 !ctrlR#getCy2;*)
(*                      let rexp = Dom_html.getElementById "regExp" in*)
(*                        rexp##.innerHTML := Js.string "";*)
(*                      !changeToControllerCtrlRight ();*)
(*                      setTitle());;*)
   
    Listeners.closeRightListener := 
      fun () -> !ctrlR#closeRightAction;
                !ctrlL#resetStyle;
                !ctrlL#oneBox (!ctrlL#getCy);
                setTitle();;

    Listeners.defineInformationBoxListener :=
      fun () -> (let automaton = !ctrlL#returnAutomata in 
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

    Listeners.paintAllProductivesListener :=
      fun () -> (Graphics.resetStyle ();
      (!ctrlL#returnAutomata)#productivePainting);;

    Listeners.paintAllReachableListener := 
      fun () -> Graphics.resetStyle ();
      (!ctrlL#returnAutomata)#reachablePainting;;

    Listeners.paintAllUsefulListener :=
      fun () -> Graphics.resetStyle ();
      (!ctrlL#returnAutomata)#usefulPainting;;

    Listeners.cleanUselessListener :=
      fun () -> if ((!ctrlL#returnAutomata)#areAllStatesUseful) then 
                  JS.alertStr (Lang.i18nAlertClean ())
                else 
                  (let auto = (!ctrlL#returnAutomata)#cleanUselessStates1 in 
                  createFAController auto true;
                  !ctrlL#twoBoxes !ctrlL#getCy;
                  !ctrlR#defineExample2;
                  Cytoscape.fit !ctrlR#getCy2;);;
  
    Listeners.getDeterministicListener :=
      fun () -> if ((!ctrlL#returnAutomata)#isDeterministic) then 
                  JS.alertStr (Lang.i18nAlertDeterministic ())
                else 
                  (let auto = (!ctrlL#returnAutomata)#toDeterministic1 in 
                  createFAController auto true;
                  !ctrlL#twoBoxes !ctrlL#getCy;
                  !ctrlR#defineExample2;
                  Cytoscape.fit !ctrlR#getCy2);;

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

    Listeners.defineMinimizedListener :=
      fun () -> if ((!ctrlL#returnAutomata)#isDeterministic) then
                  if ((!ctrlL#returnAutomata)#isMinimized) then 
                    JS.alertStr (Lang.i18nAlertMinimum ())
                  else 
                    (let auto = (!ctrlL#returnAutomata)#minimize1 in 
                    createFAController auto true;
                    JS.log "[defineMinimizedListener] 0";
                    !ctrlL#twoBoxes !ctrlL#getCy;
                    JS.log "[defineMinimizedListener] 1";
                    let number = (!ctrlL#returnAutomata)#getColors in
                      setColor number;
                    JS.log "[defineMinimizedListener] 2";
                    !ctrlR#defineMinimize !listColorsBig number;
                    JS.log "[defineMinimizedListener] 3";
                    Cytoscape.fit !ctrlR#getCy2;
                    Cytoscape.fit !ctrlL#getCy)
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
                    createExerController enu true "Exercise";
                    !ctrlR#defineExample2);
              setTitle();
              !ctrlL#printErrors);;

    Listeners.changeListener := 
    fun () -> 
      (closeLeftAction ();
      setTitle () );;
           

    Listeners.getCompleteAutomatonListener := 
      fun () -> HtmlPageClient.twoBoxes ();
                changeCtrlR (textCtrl :> controller);
                let getInfo = JSon.toString ((!ctrlL#returnAutomata)#toJSon) in
                HtmlPageClient.putInfoAutomata getInfo;
                Cytoscape.fit !ctrlL#getCy;;
      
    Listeners.closeCompleteAutomatonListener :=
      fun () -> !ctrlR#closeRightAction;
                Cytoscape.fit !ctrlL#getCy;;

    Listeners.resultCountListener := 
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
        
    Listeners.defineNumberTreesListener :=
      fun () -> 
        let pos = (!ctrlL#getRE)#position in 
        let leng = (!ctrlL#getRE)#length in 
        let textt = (string_of_int (pos)) ^ (Lang.i18nBy ()) ^ (string_of_int (leng)) in 
          HtmlPageClient.putTreeResult textt;;
    
    Listeners.previousTreeListener :=
      fun () -> !ctrlL#twoBoxes !ctrlL#getCy;
      !ctrlL#setCy2 (Cytoscape.startTree1 ());
      let back = (!ctrlL#getRE)#back  in
      ignore ((!ctrlL#getRE)#printTree back !ctrlL#getCy2);
        !Listeners.resultCountListener();
        !Listeners.defineNumberTreesListener ();
      HtmlPageClient.defineTreeButtons ();;
    
    Listeners.nextTreeListener := 
      fun () -> !ctrlL#twoBoxes !ctrlL#getCy;
      !ctrlL#setCy2 (Cytoscape.startTree1 ());
      let next = (!ctrlL#getRE)#next  in
      ignore ((!ctrlL#getRE)#printTree next !ctrlL#getCy2); 
        !Listeners.resultCountListener ();
        !Listeners.defineNumberTreesListener ();
      HtmlPageClient.defineTreeButtons ();;
                
    Listeners.checkExerciseListener :=
      fun () -> (
          let model = !ctrlL#model in 
          JS.log (model);
          let result = model#checkExercise (!ctrlR#getExercise) in
          let (insideErrors, outsideErrors, properties) = model#checkExerciseFailures (!ctrlR#getExercise) in 
            !ctrlR#checkHelper result (insideErrors, outsideErrors, properties);
      );;
        
    Listeners.clearExerciseListener :=
      fun () -> (
        HtmlPageClient.oneBox ();
        let element = Dom_html.getElementById "cy2" in
          element##.innerHTML := Js.string "";
        changeCtrlR (zeroCtrl);
        JS.log ("antes");
        setTitle ();
        JS.log ("depois")
        );;

  Listeners.changeDirectionListener :=  fun () -> 
    let newDir = (Cytoscape.changeDirection !ctrlL#getCy !ctrlL#getLayoutDir) in
    !ctrlL#changeLayoutDir newDir;;

  Listeners.removeNode := fun () -> !ctrlL#eliminateNode !Listeners.elementId;;

  Listeners.turnFinal := fun () -> JS.log ("Veio mais à frente"); !ctrlL#turnFinalNode !Listeners.elementId;;

  Listeners.addNode := fun () -> !ctrlL#addNode !Listeners.elementId;;

  Listeners.removeTypeFinal := fun () -> !ctrlL#removeFinalNode !Listeners.elementId;;

  Listeners.turnNodeInitial := fun () -> !ctrlL#addInitialNode !Listeners.elementId;;

  Listeners.addInitialNode := fun () -> !ctrlL#addInitialNode !Listeners.elementId;;

  Listeners.addFinalNode := fun () -> !ctrlL#addFinalNode !Listeners.elementId;;

  Listeners.addTransition := fun () -> !ctrlL#createTransition ;;
  
  ListenersCFG.defineCFGInformationBoxListener :=
    fun () -> (let cfg = !ctrlL#returnCFG in 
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
      fun () -> let cfg = !ctrlL#returnCFG in
                if ( not cfg#isClean ) 
                then !ctrlL#box2CFGShow cfg#clean1
                else JS.alertStr (Lang.i18nAlertIsClean());;
    
    ListenersCFG.previousNewCFGListener :=
      fun () -> let newCFG = (!ctrlL#returnCFG)#getPreviousTransformed in
                createCFGController newCFG.grammar true;
                HtmlPageClient.printCFG2Grammar (!ctrlL#getCFGInfo newCFG.grammar) newCFG.tType (ContextFreeGrammarGraphics.productionsTableId2());
                newCFG.grammar#createGrammarTableHtml (ContextFreeGrammarGraphics.productionsTableId2());;

    ListenersCFG.nextNewCFGListener :=
      fun () -> let newCFG = (!ctrlL#returnCFG)#getNextTransformed in
                createCFGController newCFG.grammar true;
                HtmlPageClient.printCFG2Grammar (!ctrlL#getCFGInfo newCFG.grammar) newCFG.tType (ContextFreeGrammarGraphics.productionsTableId2());
                newCFG.grammar#createGrammarTableHtml (ContextFreeGrammarGraphics.productionsTableId2());;

    ListenersCFG.removeLeftRecursionListener :=
      fun () -> let cfg = !ctrlL#returnCFG in
                if cfg#isLeftRecursive
                then !ctrlL#box2CFGShow cfg#removeLeftRecursion1
                else JS.alertStr (Lang.i18nAlertNotLeftRecursive());;
      
    ListenersCFG.leftFactoringListener :=
      fun () -> let cfg = !ctrlL#returnCFG in
                if cfg#isLeftFactoring
                then !ctrlL#box2CFGShow cfg#leftFactoring1
                else JS.alertStr (Lang.i18nAlertNotLeftFactoring());;
    
    ListenersCFG.removeEpsilonListener :=
      fun () -> let cfg = !ctrlL#returnCFG in
                if cfg#hasEmptyProductions
                then !ctrlL#box2CFGShow !ctrlL#returnCFG#removeEmptyProductions1
                else JS.alertStr (Lang.i18nAlertNoEmptyProductions());;

    ListenersCFG.removeUnitListener :=
      fun () -> let cfg = !ctrlL#returnCFG in
                if cfg#hasUnitProductions
                then !ctrlL#box2CFGShow !ctrlL#returnCFG#removeUnitProductions1
                else JS.alertStr (Lang.i18nAlertNoUnitProductions());;

    ListenersCFG.transformLL1Listener :=
      fun () -> let cfg = !ctrlL#returnCFG in
                if not cfg#isLL1
                then !ctrlL#box2CFGShow cfg#transformToLL1X
                else JS.alertStr (Lang.i18nAlertIsLL1());;

    ListenersCFG.tablesListener :=
      fun () -> let cfg = !ctrlL#returnCFG in
                (*FIXME StateVariables.changeCy2ToCFGTables ();*)
                !ctrlL#twoBoxes !ctrlL#getCy;
                HtmlPageClient.prepareCFG2Tables ();
                cfg#createFirstAndFollowTableHtml;
                cfg#createParsingTableHtml;;
    
    ListenersCFG.recursiveDescedentParserListener :=
      fun () -> let cfg = !ctrlL#returnCFG in
                if not cfg#isLL1
                then JS.alertStr (Lang.i18nIsNotLL1())
                else  (
                  (*FIXME StateVariables.changeCy2RDParser ();*)
                  !ctrlL#twoBoxes !ctrlL#getCy;
                  let optsList = cfg#rdparserOpts in
                  HtmlPageClient.prepareCFG2RecursiveDescedentParser optsList (!ctrlL#returnCFG#generateRecursiveDescendentParser));;
    
		ListenersCFG.simpleToggleListener :=
			fun () -> let cfg = !ctrlL#returnCFG in
								cfg#toggleSimplified;
                let elem = Dom_html.getElementById_opt (ContextFreeGrammarGraphics.firstFollowTableId()) in
                match elem with
                | None -> ()
                | Some e -> let otherE = Dom_html.getElementById (ContextFreeGrammarGraphics.parsingTableId()) in
                            e##.innerHTML := Js.string "";
                            otherE##.innerHTML := Js.string "";
                            cfg#createFirstAndFollowTableHtml;
                            cfg#createParsingTableHtml;;

    ListenersCFG.getCompleteCFGListener :=
      fun () -> !ctrlL#twoBoxes !ctrlL#getCy;
                changeCtrlR (textCtrl :> controller);
                let getInfo = JSon.toString ((!ctrlL#returnCFG)#toJSon) in
                  HtmlPageClient.putInfoAutomata getInfo;

  Listeners.removeTransition := fun () -> 
    if String.length !Listeners.symb > 1 then
      (let text = JS.prompt (Lang.i18nWhichTransition ()) "c" in 
      match Js.Opt.to_option text with
      | None -> ()
      | Some v -> let charFromString = String.get (Js.to_string v) 0 in 
                  !ctrlL#eliminateTransition (!Listeners.startId, charFromString, !Listeners.endId)
      )
    else 
      (let c4 = String.get !Listeners.symb 0 in
        !ctrlL#eliminateTransition (!Listeners.startId, c4, !Listeners.endId))
  

  end
