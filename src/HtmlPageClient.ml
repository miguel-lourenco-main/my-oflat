(*
 * HtmlPageClient.ml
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
 * Description: Visualizer component of the application.
 *)

open OCamlFlat
open Js_of_ocaml
open Graphics
open Lang
open Listeners
open StateVariables
open JS

module HtmlPageClient: sig
  open BasicTypes
  val oneBox: unit -> unit
  val twoBoxes: unit -> unit
  val clearBox1: Cytoscape.cytoscape Js_of_ocaml.Js.t option -> unit
  val clearBox2: Cytoscape.cytoscape Js_of_ocaml.Js.t -> unit
  val clearBox2_1: Cytoscape.cytoscape Js_of_ocaml.Js.t option -> unit
  val fitBoxRegex: unit -> unit
  val closeBoxRegex: unit -> unit

  val putCyAutomataButtons: unit -> unit
  val closeInfo: unit -> unit
  val putCy2Buttons: unit -> unit
  val putCyREButtons: unit -> unit
  val putCy2ButtonsRE: unit -> unit
  
  val putButton: String.t -> unit
  val createSpanList: symbol list -> string -> string -> unit
  val createPropertiesList: string -> string -> string -> unit

  val getDeterminim: bool -> unit
  val getMinimism: bool -> unit
  val getHasUselessStates: bool -> states -> unit
  val getNumberStates: int -> unit
  val getNumberTransitions: int -> unit
  val defineInformationBoxAutomaton: unit -> unit
  val defineRE: string -> unit

  val putWords: words -> unit
  val putCy2Text: string -> unit

  val putEnumButton: unit -> unit
  val addEnumTitle: unit -> unit
  val defineEnumProblem: string -> unit
  val addAcceptedTitle: unit -> unit
  val addNonAcceptTitle: unit -> unit
  val addPropertiesBox: unit -> unit
  val addEnumCheckButton: unit -> unit
  val defineResult: bool -> unit
  val defineTreeButtons: unit -> unit

  val changeLang: unit -> unit 

  val disableButtons: string -> unit
  val enableAllButtons: string -> unit

  val defineMainTitle: string -> unit

  val about: unit -> unit 
  val feedback: unit -> unit

  val putInfoAutomata: string -> unit
  val putTreeResult: string -> unit
  val putTreeGoodDerivations: string -> unit
  val putTreeBadDerivations: string -> unit
  val putTreeResult: string -> unit

  val showModal: unit -> unit

  val disableButton: string -> unit
  val enableButton: string -> unit

end 
= 

struct
  let button_type = Js.string "button"
let div_type = Js.string "div"
let text_type = Js.string "textarea"
let input_type = Js.string "file"
let doc = Dom_html.document


let button txt idtxt action =
let b = Dom_html.createButton ~_type:button_type doc in
b##.id := Js.string idtxt;
b##.innerHTML := Js.string txt;
b##.onclick := Dom_html.handler (fun _ -> action (); Js._true);
b

let button1 txt idtxt classtxt action =
let b = Dom_html.createButton ~_type:button_type doc in
b##.id := Js.string idtxt;
b##.innerHTML := Js.string txt;
b##.className := Js.string classtxt;
b##.onclick := Dom_html.handler (fun _ -> action (); Js._true);
b

let input idtxt action = 
let b = Dom_html.createInput ~_type:input_type doc in
b##.id := Js.string idtxt;
b##.onchange := Dom_html.handler (fun _ -> action (); Js._true);
b

let div idtxt =
let d = Dom_html.createDiv doc in
d##.id := Js.string idtxt;
d

let div1 idtxt txt =
let d = Dom_html.createDiv doc in
  d##.id := Js.string idtxt;
  d##.innerHTML := Js.string txt;
d

let div2 idtxt classtxt txt =
let d = Dom_html.createDiv doc in
d##.id := Js.string idtxt;
d##.className := Js.string classtxt;
d##.innerHTML := Js.string txt;
d

let div3 idtxt classtxt =
  let d = Dom_html.createDiv doc in
  d##.id := Js.string idtxt;
  d##.className := Js.string classtxt;
  d

let textarea idtxt rows cols value =
let t = Dom_html.createTextarea doc in
  t##.id := Js.string idtxt;
  t##.rows := rows;
  t##.cols := cols;
  t##.value := value;
t

let h2 idtxt txt =
let h = Dom_html.createH2 doc in
    h##.id := Js.string idtxt;
    h##.innerHTML := Js.string txt;
  h

let h1 idtxt txt =
let h = Dom_html.createH1 doc in
  h##.id := Js.string idtxt;
  h##.innerHTML := Js.string txt;
h

let span idtxt txt =
let s = Dom_html.createSpan doc in
  s##.id := Js.string idtxt;
  s##.innerHTML := Js.string txt;
s

let span1 idtxt classtxt txt =
  let s = Dom_html.createSpan doc in
    s##.id := Js.string idtxt;
    s##.className := Js.string classtxt;
    s##.innerHTML := Js.string txt;
  s

let p idtxt txt =
let p = Dom_html.createP doc in
  p##.id := Js.string idtxt;
  p##.innerHTML := Js.string txt;
p

let br idtxt =
let b = Dom_html.createBr doc in
    b##.id := Js.string idtxt;
b

let a ref1 txt = 
let c = Dom_html.createA doc in
  c##.href := Js.string ref1;
  c##.innerHTML := Js.string txt;
c

let a1 idtxt ref1 txt = 
let c = Dom_html.createA doc in
  c##.id := Js.string idtxt;
  c##.href := Js.string ref1;
  c##.innerHTML := Js.string txt;
c

let pre idtxt txt =
let p = Dom_html.createPre doc in
  p##.id := Js.string idtxt;
  p##.innerHTML := Js.string txt;
p

let putInnerHtml idtxt txt =
  let element = Dom_html.getElementById idtxt in
  element##.innerHTML := Js.string txt

let putInnerHtmlButtons idtxt txt idtool classTool txt1 =
  let element = Dom_html.getElementById idtxt in
    element##.innerHTML := (Js.string txt);
    let tool = div2 idtool classTool txt1 in
      Dom.appendChild element tool

  let listOnlyAutomataButtons = ["backwards"; "start"; "forward"; "clearAuto"; "selectRegex"]
  let listOnlyExpressionButtons = ["selectAutomaton"]
  let listOtherButtons = ["testing"; "generate"; "fitGraph"]

  let defineMainTitle type1 =
    let title = Dom_html.getElementById "mainTitle" in
      title##.innerHTML := Js.string "";
    if type1 = "finite automaton" then
      title##.innerHTML := Js.string (Lang.i18nMainTitle1 ())
    else if type1 = "regular expression" then
      title##.innerHTML := Js.string (Lang.i18nMainTitle2 ())
    else 
      title##.innerHTML := Js.string (Lang.i18nMainTitle3 ())

  let disableButton buttonName =
    let buttonTo = Dom_html.getElementById buttonName in
      buttonTo##setAttribute (Js.string "disabled") (Js.string "disabled")
  
  let enableButton buttonName =
    let buttonTo = Dom_html.getElementById buttonName in
      buttonTo##removeAttribute (Js.string "disabled")

  let disableButtons type1 =
    if type1 = "finite automaton" then
      (List.iter (fun el -> disableButton el) listOnlyExpressionButtons;
      List.iter (fun el -> enableButton el) listOnlyAutomataButtons)
    else if type1 = "regular expression" then
      (List.iter (fun el -> disableButton el) listOnlyAutomataButtons;
      List.iter (fun el -> enableButton el) listOnlyExpressionButtons)
    else
      (List.iter (fun el -> disableButton el) listOnlyExpressionButtons;
      List.iter (fun el -> disableButton el) listOnlyAutomataButtons;
      List.iter (fun el -> disableButton el) listOtherButtons)

    let enableAllButtons type1 =
      List.iter (fun el -> enableButton el) listOtherButtons;
      if type1 = "finite automaton" then
        (List.iter (fun el -> enableButton el) listOnlyAutomataButtons)

  let createSpanList word acceptance list =
    let element = Dom_html.getElementById list in
    let string_of_word = String.concat "" (List.map (String.make 1) word) in
      let ac = span acceptance ("' " ^ string_of_word ^ " '") in 
        Dom.appendChild element ac;
      let space = br "br" in 
        Dom.appendChild element space

  let createPropertiesList word acceptance list =
    let element = Dom_html.getElementById list in
      let ac = span acceptance word in 
        Dom.appendChild element ac;
        let space = br "br" in 
          Dom.appendChild element space

  let clearBox1 cy = 
    putInnerHtml "regExp" "";
    match cy with 
      | None -> ()
      | Some  cy -> Cytoscape.destroyGraph cy

  let clearBox2 cy2 = 
    putInnerHtml "buttonBox1" "";
    putInnerHtml "textBox" ""; 
    Cytoscape.destroyGraph2 cy2

  let clearBox2_1 cy2 = 
    putInnerHtml "buttonBox1" "";
    putInnerHtml "textBox" "";
    match cy2 with 
      | None -> ()
      | Some  cy2 -> Cytoscape.destroyGraph2 cy2


  let oneBox () = 
    let box1 = Dom_html.getElementById "Box1" in
      box1##.style##.width:= Js.string "99%";
    let box2 = Dom_html.getElementById "Box2" in
      box2##.style##.width:= Js.string "0%";
    putInnerHtml "buttonBox1" ""

  let twoBoxes () =
    let box1 = Dom_html.getElementById "Box1" in
      box1##.style##.width:= Js.string "49.5%";
    let box2 = Dom_html.getElementById "Box2" in
      box2##.style##.width:= Js.string "49.5%"
      
  let fitBoxRegex () = 
	let regExp = Dom_html.getElementById "regExp" in
		regExp##.style##.height:= Js.string "5%";
	let cy = Dom_html.getElementById "cy" in
      cy##.style##.height:= Js.string "50vh"
      
  let closeBoxRegex () =
	let regExp = Dom_html.getElementById "regExp" in
		regExp##.style##.height:= Js.string "0%";
	let cy = Dom_html.getElementById "cy" in
      cy##.style##.height:= Js.string "60vh"
		

  let closeButton () =
    let c = button1 "X" "closeLeft" "tooltip1" !Listeners.changeListener in             
    let tool = div2 "tooltipCloseLeft" "tooltiptext1" (Lang.i18nTooltipCloseLeft ()) in
      Dom.appendChild c tool;
    c

  let putInfoAutomata info = 
    JS.log ("Estou a por informacao");
    let textBox = Dom_html.getElementById "textBox" in
      let test = pre "infoAutomata" info in 
        Dom.appendChild textBox test

  let putCyAutomataButtons () =
    let buttonBox = Dom_html.getElementById "buttonBox" in
      buttonBox##.innerHTML := Js.string "";
    let divButtons2 = div "close" in
      Dom.appendChild buttonBox divButtons2;
    let di = Dom_html.getElementById "close" in
      Dom.appendChild di (closeButton());
    let info = button1 (Lang.i18nFormatting  ()) "formatting" "tooltip2" !Listeners.getCompleteAutomatonListener in 
      Dom.appendChild di info;
    let tool = div2 "tooltipSpecification" "tooltiptext2" (Lang.i18nTooltipSpecification ()) in
      Dom.appendChild info tool;
    let divButtons1 = div "min" in
      Dom.appendChild buttonBox divButtons1;
    let c = button1 (Lang.i18nClean  ()) "clean" "tooltip3" !Listeners.cleanUselessListener in 
      Dom.appendChild divButtons1 c;
      let tool = div2 "tooltipClean" "tooltiptext3" (Lang.i18nTooltipClean ()) in
        Dom.appendChild c tool;
    let de = button1 (Lang.i18nDeterministic  ()) "deterministic" "tooltip3" !Listeners.getDeterministicListener in 
      Dom.appendChild divButtons1 de;
      let tool = div2 "tooltipDeterministic" "tooltiptext3" (Lang.i18nTooltipDeterministic ()) in
        Dom.appendChild de tool;
    let de = button1 (Lang.i18nMinimize  ()) "minimize" "tooltip3" !Listeners.defineMinimizedListener in 
      Dom.appendChild divButtons1 de;
      let tool = div2 "tooltipMinimize" "tooltiptext3" (Lang.i18nTooltipMinimize ()) in
        Dom.appendChild de tool;
    let divButtons = div "prod" in
      Dom.appendChild buttonBox divButtons;
    let b = button1 (Lang.i18nProductive  ()) "productive" "tooltip3" !Listeners.paintAllProductivesListener in 
      Dom.appendChild divButtons b;
      let tool = div2 "tooltipProductive" "tooltiptext3" (Lang.i18nTooltipProductive ()) in
        Dom.appendChild b tool;
    let a = button1 (Lang.i18nAccessible ()) "accessible" "tooltip3" !Listeners.paintAllReachableListener in
      Dom.appendChild divButtons a;
      let tool = div2 "tooltipAccessible" "tooltiptext3" (Lang.i18nTooltipAccessible ()) in
        Dom.appendChild a tool;
    let u = button1 (Lang.i18nUseful ()) "useful" "tooltip3" !Listeners.paintAllUsefulListener in
      Dom.appendChild divButtons u;
      let tool = div2 "tooltipUseful" "tooltiptext3" (Lang.i18nTooltipUseful ()) in
        Dom.appendChild u tool

  let showModal () =
    let modalC = Dom_html.getElementById "modal-content" in 
      let blah = p "text" "Isto vai ser o texto do accept das expressões regulares" in
        Dom.appendChild modalC blah

  let putCy2ButtonsRE () = 
    let buttonBox = Dom_html.getElementById "buttonBox1" in
      let modal = Dom_html.getElementById "myModal" in 
      let help = button "?" "help" (fun () -> modal##.style##.display:= Js.string "block") in 
        Dom.appendChild buttonBox help;
      let test1 = button1 "X" "closeRight" "tooltip1" !Listeners.closeRightListener in 
        Dom.appendChild buttonBox test1;
      let tool = div2 "tooltipCloseRight" "tooltiptext1" (Lang.i18nTooltipCloseRight ()) in
        Dom.appendChild test1 tool;
        showModal ()

  let putCy2Buttons () = 
    let buttonBox = Dom_html.getElementById "buttonBox1" in
      let test1 = button1 "X" "closeRight" "tooltip1" !Listeners.closeRightListener in 
        Dom.appendChild buttonBox test1;
      let tool = div2 "tooltipCloseRight" "tooltiptext1" (Lang.i18nTooltipCloseRight ()) in
        Dom.appendChild test1 tool


  let closeInfo () =
    let buttonBox = Dom_html.getElementById "buttonBox1" in
      let test = button1 "X" "closeRight" "tooltip1" !Listeners.closeCompleteAutomatonListener in 
        Dom.appendChild buttonBox test;
        let tool = div2 "tooltipCloseRight" "tooltiptext1" (Lang.i18nTooltipCloseRight ()) in
          Dom.appendChild test tool
    
  let putCyREButtons() =
    let cy = Dom_html.getElementById "buttonBox" in
      cy##.innerHTML := Js.string "";
    let divButtons2 = div "close" in
      Dom.appendChild cy divButtons2;
        Dom.appendChild divButtons2 (closeButton());
    let direction = button1 (Lang.i18nDirection ()) "changeDirection" "tooltip2" !Listeners.changeDirectionListener in 
      Dom.appendChild divButtons2 direction;
    let tool = div2 "tooltipDirection" "tooltiptext2" (Lang.i18nTooltipDirection ()) in
      Dom.appendChild direction tool

  let putTreeResult text =
    let textBox = Dom_html.getElementById "textBox" in
      let en = div1 "treeResult" text in 
        Dom.appendChild textBox en

  let getDeterminim deter = 
    let infoBox = Dom_html.getElementById "infoBox" in
      if deter then 
        let deterministic = span "isdeterministic" (Lang.i18nIsDeterministic ()) in 
          Dom.appendChild infoBox deterministic
      else 
        let deterministic = span "isdeterministic" (Lang.i18nNotDeterministic ()) in 
          Dom.appendChild infoBox deterministic
    
  let getMinimism min = 
    let infoBox = Dom_html.getElementById "infoBox" in
      if min then 
        let minimal = span "isminimal" (Lang.i18nIsMinimal ()) in 
          Dom.appendChild infoBox minimal 
      else 
        let minimal = span "isminimal" (Lang.i18nNotMinimal ()) in 
          Dom.appendChild infoBox minimal
    
  let getHasUselessStates use uStates = 
    let infoBox = Dom_html.getElementById "infoBox" in
      if use then 
        (let useful = span "areuseful" (Lang.i18nNotUseless ()) in
          Dom.appendChild infoBox useful)
      else 
        (let useless = Set.toList uStates in
          let number = List.length useless in 
            let useful = (Lang.i18nHas ()) ^ (string_of_int number) ^ (Lang.i18nUselessStates ()) in 
              let use = span "areuseful" useful in
                Dom.appendChild infoBox use)

  let getNumberStates nStates = 
    let number = string_of_int nStates in 
      let infoBox = Dom_html.getElementById "infoBox" in
        let sentence = (Lang.i18nNumberStates ()) ^ number ^ ". " in 
          let sentence1 = span "numberstates" sentence in
            Dom.appendChild infoBox sentence1
    
  let getNumberTransitions nTransitions = 
    let number = string_of_int nTransitions in 
      let infoBox = Dom_html.getElementById "infoBox" in
        let sentence = (Lang.i18nNumberTransitions ()) ^ number ^ ". " in 
          let sentence1 = span "numbertransitions" sentence in
            Dom.appendChild infoBox sentence1
    
  let defineInformationBoxAutomaton () =
    putInnerHtml "infoBox" ""

  let createServerExampleButton name =
      button name "exampleButton" (fun () -> (Listeners.text := (Examples.example name); !Listeners.createTextListener ()));;

  let putButton name = 
    let examples = Dom_html.getElementById "examplesServer" in
      let title = name in 
        let example = createServerExampleButton title in 
          Dom.appendChild examples example

  let defineRE def =
    let regExp = Dom_html.getElementById "regExp" in
      let expr = div1 "reg" def in
        Dom.appendChild regExp expr;
      putInnerHtml "infoBox" ""

  let putWords listWords =
    putInnerHtml "textBox" "";
    let textBox = Dom_html.getElementById "textBox" in
    let title = div1 "generateWords" (Lang.i18nGenerateWords ()) in 
      Dom.appendChild textBox title;
    let test = Set.toList listWords in 
      let string_of_word w = "' " ^ String.concat "" (List.map (String.make 1) w) ^ " '" in
        let string_of_words l = String.concat ", " (List.map string_of_word l) in 
          let res = string_of_words test in
            let zz = textarea "textarea" 2 20 (Js.string res) in 
              Dom.appendChild textBox zz

  let putCy2Text text = 
    let textBox = Dom_html.getElementById "textBox" in
      let expr = div1 "text" text in
        Dom.appendChild textBox expr

  let putEnumButton () = 
    let buttonBox = Dom_html.getElementById "buttonBox1" in
      let clearButton = button "X" "clearEnum" !Listeners.clearExerciseListener in      
        Dom.appendChild buttonBox clearButton

  let addEnumTitle () =
    let textBox = Dom_html.getElementById "textBox" in
      let en = h2 "enum" (Lang.i18nEnumTitle ()) in 
        Dom.appendChild textBox en

  let defineEnumProblem prob =
    let textBox = Dom_html.getElementById "textBox" in
      let test = (Lang.i18nProblem ()) ^ prob in
        let en = div1 "prob" test in 
          Dom.appendChild textBox en;
    let resultBox = div "resultBox" in 
      Dom.appendChild textBox resultBox

  let addAcceptedTitle () =
    let textBox = Dom_html.getElementById "textBox" in
      let tac = div1 "accept" (Lang.i18nAcceptedWords ()) in 
        Dom.appendChild textBox tac;
      let ac = div "inside" in 
        Dom.appendChild textBox ac    

  let addNonAcceptTitle () =
    let textBox = Dom_html.getElementById "textBox" in
      let twr = div1 "notAccept" (Lang.i18nNonAccepted ()) in 
        Dom.appendChild textBox twr;
      let wr = div "outside" in 
        Dom.appendChild textBox wr

  let addPropertiesBox () =
    let textBox = Dom_html.getElementById "textBox" in
    let twr = div1 "prop" (Lang.i18nProperties ()) in 
        Dom.appendChild textBox twr;
      let ac = div "properties" in 
        Dom.appendChild textBox ac    
    
  let addEnumCheckButton () =
    let textBox = Dom_html.getElementById "textBox" in
      let checkButton = button (Lang.i18nVerify ()) "enumVerify" !Listeners.checkExerciseListener in
        Dom.appendChild textBox checkButton
  
  let defineResult result =
    JS.log ("Entrou?");
    let resultBox = Dom_html.getElementById "resultBox" in
      resultBox##.innerHTML := Js.string "";
    if result then 
      let res = div1 "correct" (Lang.i18nRight ()) in
        Dom.appendChild resultBox res
    else
      (let res = div1 "wrong" (Lang.i18nWrong ()) in 
        Dom.appendChild resultBox res);
      putInnerHtml "properties" "";
      putInnerHtml "inside" "";
      putInnerHtml "outside" ""

  let defineTreeButtons () =
    let textBox = Dom_html.getElementById "textBox" in
      let en = div "treeButtons" in 
        Dom.appendChild textBox en;
      let buttonBox = Dom_html.getElementById "treeButtons" in 
        let previous = button (Lang.i18nPrevious ()) "previousTree" !Listeners.previousTreeListener in
          Dom.appendChild buttonBox previous;
        let next = button (Lang.i18nNext ()) "nextTree" !Listeners.nextTreeListener in
          Dom.appendChild buttonBox next

  let putTreeGoodDerivations text =
    let textBox = Dom_html.getElementById "textBox" in
      let en = div1 "treeGoodDerivations" text in 
        Dom.appendChild textBox en

  let putTreeBadDerivations text =
    let textBox = Dom_html.getElementById "textBox" in
      let en1 = div1 "treeBadDerivations" text in 
        Dom.appendChild textBox en1

  let putTreeResult text =
    let textBox = Dom_html.getElementById "textBox" in
      let en = div1 "treeResult" text in 
          Dom.appendChild textBox en

  let about () =
    putInnerHtml "regExp" "";
    putInnerHtml "infoBox" "";
    let cy = Dom_html.getElementById "buttonBox" in
      cy##.innerHTML := Js.string "";
        Dom.appendChild cy (closeButton());
    putInnerHtml "mainTitle" (Lang.i18nAboutTitle ());
    let info = div "aboutBox" in 
      Dom.appendChild cy info;
    let aboutBox = Dom_html.getElementById "aboutBox" in
      let subtitle = h2 "aboutSubtitle" (Lang.i18nAboutSubtitle ()) in
        Dom.appendChild aboutBox subtitle;
      let aboutTex = p "aboutText" "" in 
        Dom.appendChild aboutBox aboutTex;
      let text = span "aboutText1" (Lang.i18nAboutText1 ()) in 
        Dom.appendChild aboutTex text;
      let text1 = a "http://nova-lincs.di.fct.unl.pt/" (Lang.i18nNovaLincs ()) in
        Dom.appendChild aboutTex text1;
      let text2 = span "aboutText2" (Lang.i18nAboutText2 ()) in 
        Dom.appendChild aboutTex text2;
      let text3 = a "https://release.di.ubi.pt/factor/index.html" (Lang.i18nFactor ()) in
        Dom.appendChild aboutTex text3;
      let text = (Lang.i18nAboutText16 ()) ^ (Lang.i18nAboutText17 ()) ^ (Lang.i18nAboutText3 ()) in
      let text4 = span "aboutText3" text in
        Dom.appendChild aboutTex text4;
      let text5 = a1 "tezos" "https://tezos.com/" (Lang.i18nFooter ()) in 
        Dom.appendChild aboutTex text5;
      let text6 = span "aboutText16" (Lang.i18nAboutText16 ()) in
        Dom.appendChild aboutTex text6;
      let text7 = a1 "inria" "https://www.inria.fr/" (Lang.i18nFooter1  ()) in
        Dom.appendChild aboutTex text7;
      let text8 = span "aboutText20" ". " in
        Dom.appendChild aboutTex text8;
      let aboutTex1 = p "aboutText17" "" in 
        Dom.appendChild aboutBox aboutTex1;
      let text9 = span "aboutText4" (Lang.i18nAboutText4 ()) in
        Dom.appendChild aboutTex text9;
      let text10 = a "https://gitlab.com/releaselab/leaf/OFLAT" "GitLab" in
        Dom.appendChild aboutTex text10;
      let text11 = span "aboutText18" "." in
        Dom.appendChild aboutTex text11;
      let sub = h2 "aboutSubtitle2" (Lang.i18nAboutSubtitle2 ()) in
        Dom.appendChild aboutBox sub;
      let text12 = p "aboutText5" (Lang.i18nAboutText5 ()) in 
        Dom.appendChild aboutBox text12;
      let text13 = p "aboutText6" (Lang.i18nAboutText6 ()) in 
        Dom.appendChild aboutBox text13;
      let text14 = pre "aboutText7" (Lang.i18nAboutText7 ()) in 
        Dom.appendChild aboutBox text14;
      let text15 = p "aboutText8" (Lang.i18nAboutText8 ()) in 
        Dom.appendChild aboutBox text15;
      let text16 = pre "aboutText9" (Lang.i18nAboutText9 ()) in 
        Dom.appendChild aboutBox text16;
      let text17 = p "aboutText10" (Lang.i18nAboutText10 ()) in 
        Dom.appendChild aboutBox text17;
      let text18 = pre "aboutText11" (Lang.i18nAboutText11 ()) in 
        Dom.appendChild aboutBox text18;
      let text19 = p "aboutText12" (Lang.i18nAboutText12 ()) in 
        Dom.appendChild aboutBox text19;
      let text20 = p "aboutText13" (Lang.i18nAboutText13 ()) in 
        Dom.appendChild aboutBox text20;
      let text21 = p "aboutText14" (Lang.i18nAboutText14 ()) in 
        Dom.appendChild aboutBox text21;
      let text22 = p "aboutText15" (Lang.i18nAboutText15 ()) in 
        Dom.appendChild aboutBox text22

    let feedback () = 
      JS.log ("Start Feedback");
      let cy = Dom_html.getElementById "regExp" in
        cy##.innerHTML := Js.string "";
      let cy = Dom_html.getElementById "infoBox" in
        cy##.innerHTML := Js.string "";
      let cy = Dom_html.getElementById "buttonBox" in
        cy##.innerHTML := Js.string "";
          Dom.appendChild cy (closeButton());
      putInnerHtml "mainTitle" (Lang.i18nFeedbackTitle ());
      let test1 = div (Lang.i18nFeedbackTitle ()) in
        Dom.appendChild cy test1;
      let text = Dom_html.getElementById "Feedback" in
        let text1 = p "feedbackText" (Lang.i18nFeedbackText ()) in
          Dom.appendChild text text1;
        let spanBox = p "feedbackText1" "" in
          Dom.appendChild text spanBox;
        let spanBox1 = Dom_html.getElementById "feedbackText1" in
        let span1 = span "feedbackText2" (Lang.i18nFeedbackText2 ()) in
          Dom.appendChild spanBox1 span1;
        let link = a "mailto:rp.macedo@campus.fct.unl.pt" "Rita Macedo" in
          Dom.appendChild spanBox1 link;
        let span2 = span "feedbackText3" "." in
          Dom.appendChild spanBox1 span2;
        let text3 = p "feedbackThankYou" (Lang.i18nFeedbackThankYou ()) in
          Dom.appendChild text text3
    
  let changeLang () =
    Graphics.changeLang !Lang.lang;
    putInnerHtml "title" (Lang.i18nTitle ());
    putInnerHtml "version" (Lang.i18nVersion ());
    putInnerHtml "define" (Lang.i18nDefine ());
    putInnerHtml "startGraph" (Lang.i18nStartGraph ());
    putInnerHtml "fitGraph" (Lang.i18nFitGraph ());
    putInnerHtml "generate" (Lang.i18nGenerate ());
    putInnerHtml "testing" (Lang.i18nTesting ());
    putInnerHtml "step" (Lang.i18nStep ());
    putInnerHtml "start" (Lang.i18nStart ());
    putInnerHtml "clearAuto" (Lang.i18nClearAuto ());
        
    putInnerHtml "selectRegex" (Lang.i18nSelectRegex ());
    putInnerHtml "selectAutomaton" (Lang.i18nSelectAutomaton ());
    putInnerHtml "selectConv" (Lang.i18nSelectConv ());

    putInnerHtml "importTitle" (Lang.i18nImportTitle ());
    putInnerHtml "server" (Lang.i18nServer ());     

    putInnerHtml "selectedL" (Lang.i18nSelectedL ());   
    putInnerHtml "selectPT" (Lang.i18nSelectPT ());
    putInnerHtml "selectEN" (Lang.i18nSelectEN ());
    putInnerHtml "selectFR" (Lang.i18nSelectFR ());

    putInnerHtml "about" (Lang.i18nAbout ());
    putInnerHtml "feedback" (Lang.i18nFeedback ());
        
    putInnerHtml "developed" (Lang.i18nDeveloped ());
    putInnerHtml "footerButton0" (Lang.i18nNovaLincs () );
    putInnerHtml "project" (Lang.i18nProject ());
    putInnerHtml "footerButton3" (Lang.i18nFactor ());
    putInnerHtml "and" (Lang.i18nAnd ());
    (* putInnerHtml "leaf" (Lang.i18nLeafs ()); *)
    putInnerHtml "financing" (Lang.i18nFinancing ());
    putInnerHtml "footerButton1" (Lang.i18nFooter ());
    putInnerHtml "and1" (Lang.i18nAnd ());
    putInnerHtml "footerButton2" (Lang.i18nFooter1 ());

    if (StateVariables.getCy1Type() = StateVariables.getAutomatonType()) then
      (putInnerHtml "tooltipCloseLeft" (Lang.i18nTooltipCloseLeft ());
      putInnerHtmlButtons "formatting" (Lang.i18nFormatting ()) "tooltipSpecification" "tooltiptext2" (Lang.i18nTooltipSpecification ());
      putInnerHtmlButtons "clean" (Lang.i18nClean ()) "tooltipClean" "tooltiptext3" (Lang.i18nTooltipClean ());
      putInnerHtmlButtons "deterministic" (Lang.i18nDeterministic ()) "tooltipDeterministic" "tooltiptext3" (Lang.i18nTooltipDeterministic ());
      putInnerHtmlButtons "minimize" (Lang.i18nMinimize ()) "tooltipMinimize" "tooltiptext3" (Lang.i18nTooltipMinimize ());
      putInnerHtmlButtons "productive" (Lang.i18nProductive ()) "tooltipProductive" "tooltiptext3" (Lang.i18nTooltipProductive ());
      putInnerHtmlButtons "accessible" (Lang.i18nAccessible ()) "tooltipAccessible" "tooltiptext3" (Lang.i18nTooltipAccessible ());
      putInnerHtmlButtons "useful" (Lang.i18nUseful ()) "tooltipUseful" "tooltiptext3" (Lang.i18nTooltipUseful ());
      putInnerHtml "infoBox" "";
      putInnerHtml "mainTitle" (Lang.i18nMainTitle1 ());
      !Listeners.defineInformationBoxListener());

    if (StateVariables.getCy1Type() = StateVariables.getRegexType()) then
      (putInnerHtml "tooltipCloseLeft" (Lang.i18nTooltipCloseLeft ());
      putInnerHtmlButtons "changeDirection" (Lang.i18nDirection ()) "tooltipDirection" "tooltiptext2" (Lang.i18nTooltipDirection ());
      putInnerHtml "mainTitle" (Lang.i18nMainTitle2 ()));

    if (StateVariables.getCy2Type() = StateVariables.getEnumerationType()) then
      (putInnerHtml "enumVerify" (Lang.i18nVerify ());

      let prob = (StateVariables.returnEnum())#representation.problem in
        let prob1 = (Lang.i18nProblem ()) ^ prob in
        putInnerHtml "prob" prob1;
      putInnerHtml "enum" (Lang.i18nEnumTitle ());
      putInnerHtml "accept" (Lang.i18nAcceptedWords ());
      putInnerHtml "notAccept" (Lang.i18nNonAccepted ());
      if Dom_html.getElementById_opt "correct" <> None then
        putInnerHtml "correct" (Lang.i18nRight ());
      if Dom_html.getElementById_opt "wrong" <> None then
        putInnerHtml "wrong" (Lang.i18nWrong ());
      putInnerHtml "mainTitle" (Lang.i18nMainTitle3 ());
      );

    if (StateVariables.getCy2Type() = StateVariables.getInfoType()) then
      (putInnerHtml "generateWords" (Lang.i18nGenerateWords ());
      putInnerHtml "tooltipCloseRight" (Lang.i18nTooltipCloseRight ());
      );

    if (StateVariables.getCy2Type() = StateVariables.getVerifyType()) then
      (putInnerHtml "textBox" "";
      !Listeners.resultCountListener ();
      !Listeners.defineNumberTreesListener ();
      defineTreeButtons ();
      putInnerHtml "tooltipCloseRight" (Lang.i18nTooltipCloseRight ());
      );

      if (StateVariables.getCy1Type() = StateVariables.getFeedbackType()) then
      (putInnerHtml "mainTitle" (Lang.i18nFeedbackTitle ());
       putInnerHtml "feedbackText" (Lang.i18nFeedbackText ());
       putInnerHtml "feedbackText2" (Lang.i18nFeedbackText2 ());
       putInnerHtml "feedbackThankYou" (Lang.i18nFeedbackThankYou ());
      );

   if (StateVariables.getCy1Type() = StateVariables.getInfoType ()) then
       (putInnerHtml "mainTitle" (Lang.i18nAboutTitle ());
        putInnerHtml "aboutSubtitle" (Lang.i18nAboutSubtitle ());
        putInnerHtml "aboutSubtitle2" (Lang.i18nAboutSubtitle2 ());
        putInnerHtml "aboutText1" (Lang.i18nAboutText1 ());
        putInnerHtml "aboutText2" (Lang.i18nAboutText2 ());
        putInnerHtml "aboutText3" ((Lang.i18nAboutText16 ()) ^ (Lang.i18nAboutText17 ()) ^ (Lang.i18nAboutText3 ()));
        putInnerHtml "aboutText4" (Lang.i18nAboutText4 ());
        putInnerHtml "aboutText5" (Lang.i18nAboutText5 ());
        putInnerHtml "aboutText6" (Lang.i18nAboutText6 ());
        putInnerHtml "aboutText7" (Lang.i18nAboutText7 ());
        putInnerHtml "aboutText8" (Lang.i18nAboutText8 ());
        putInnerHtml "aboutText9" (Lang.i18nAboutText9 ());
        putInnerHtml "aboutText10" (Lang.i18nAboutText10 ());
        putInnerHtml "aboutText11" (Lang.i18nAboutText11 ());
        putInnerHtml "aboutText12" (Lang.i18nAboutText12 ());
        putInnerHtml "aboutText13" (Lang.i18nAboutText13 ());
        putInnerHtml "aboutText14" (Lang.i18nAboutText14 ());
        putInnerHtml "aboutText15" (Lang.i18nAboutText15 ());
        putInnerHtml "aboutText16" (Lang.i18nAboutText16 ());
        putInnerHtml "tezos" (Lang.i18nFooter ());
		putInnerHtml "inria" (Lang.i18nFooter1 ());
        
       )

end 
