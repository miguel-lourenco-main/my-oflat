(*
 * Calling.ml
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

(* Description: This a component of the controller that is used for the
 * JavaScript to call OCaml functions in the Controller.
 *)

open OCamlFlat
open Js_of_ocaml
open Graphics
open Controller
open HtmlPageClient
open Lang
open Listeners
open RegularExpressionGraphics
open JS
open FiniteAutomatonGraphics
open Lang

let explode s =
  let rec exp i l =
    if i < 0 then l 
    else if s.[i] == ',' || s.[i] == ' ' then (exp (i - 1) (l))
    else (exp (i - 1) (s.[i] :: l)) in
  exp (String.length s - 1) []   

module JSCallingOCaml =
      struct
        Js.Unsafe.global##.jscode :=
            object%js
            
              method newModel =
                Controller.newModel()
              
              method editModel =
                !ctrlL#editModel
                
              method getModel =
                let automaton = !ctrlL#getModel in
                Graphics.bcSend automaton

(*              method createAutomaton info =*)
(*                HtmlPageClient.clearBox1 ();*)
(*                let st = Js.to_string info in *)
(*                let j = LearnOCaml.decl2json st in*)
(*                if j = JSon.JNull then*)
(*                  JS.alertStr "Invalid format"*)
(*                else *)
(*                  let kind = JSon.fieldString j "kind" in*)
(*                    if FiniteAutomaton.modelDesignation = kind then*)
(*                      (let fa = new FiniteAutomatonGraphics.model (JSon j) in *)
(*                      createFAController fa false;*)
(*                      !ctrlL#defineExample)*)
(*                    else*)
(*                      (let re = new RegularExpressionGraphics.model (JSon j) in *)
(*                        createREController re false;*)
(*                        !ctrlL#defineExample);*)
(*                Controller.setTitle ()*)

(*              method startGraph =*)
(*                HtmlPageClient.clearBox1 ();*)
(*                let example = new FiniteAutomatonGraphics.model (Representation {*)
(*                  alphabet = Set.empty;*)
(*                  states = Set.make ["START"]; *)
(*                  initialState = "START";*)
(*                  transitions = Set.empty;*)
(*                  acceptStates = Set.empty*)
(*                  }) in *)
(*                createFAController example false;*)
(*                !ctrlL#startGraph;*)
(*                Controller.setTitle ()*)
(*              *)
(*              method startRegex =*)
(*                let text = JS.prompt (Lang.i18nTextRegex ()) "ab" in *)
(*                match Js.Opt.to_option text with*)
(*                | None -> ()*)
(*                | Some v -> *)
(*                    let re = new RegularExpressionGraphics.model (Representation (RegExpSyntax.parse (Js.to_string v))) in *)
(*                    HtmlPageClient.clearBox1 ();*)
(*                    createREController re false;*)
(*                    !ctrlL#defineExample*)
    
              method fitGraph =
                Cytoscape.fit !ctrlL#getCy_opt
              
              method generateWords =
                let text = JS.prompt (i18nTextMaximumSize ()) "4" in 
                HtmlPageClient.twoBoxes ();
                changeCtrlR (zeroCtrl);
                match Js.Opt.to_option text with
                | None -> ()
                | Some v -> 
                    let size = int_of_string (Js.to_string v) in 
                      !ctrlL#getWords size
              
              method testComplete =
                HtmlPageClient.clearBox2 ();
                HtmlPageClient.oneBox ();
                let text = JS.prompt (Lang.i18nPromptTextTestWord ()) "ab" in 
                match Js.Opt.to_option text with
                | None -> Lwt.return_false
                | Some v -> !ctrlL#accept (Js.to_string v)
              
              method stepbystep =
                let text = JS.prompt (Lang.i18nPromptTextTestWord ()) "ab" in 
(*                let element = Dom_html.getElementById "regExp" in*)
(*                let sentence = !ctrlL#getNewSentence in *)
(*                element##.innerHTML := sentence *)
                match Js.Opt.to_option text with
                | None -> ()
                | Some v -> !ctrlL#startStep (Js.to_string v);
                              (*TODO Uncommenting this makes CFG step by step fail. However, it makes it so the word does not appear on FA step by step. Need fix*)
(*                            let element = Dom_html.getElementById "regExp" in*)
(*                            let sentence = !ctrlL#getNewSentence in *)
(*                            element##.innerHTML := sentence *)

              method backwards =
                !ctrlL#backStep;
(*                let element = Dom_html.getElementById "regExp" in*)
(*                  let sentence = !ctrlL#getNewSentence in *)
(*                  element##.innerHTML := sentence*)
              
              method forward =
                !ctrlL#nextStep;
(*                let element = Dom_html.getElementById "regExp" in*)
(*                  let sentence = !ctrlL#getNewSentence in *)
(*                  element##.innerHTML := sentence*)

              method cleanAuto =
                let element = Dom_html.getElementById "regExp" in
                  element##.innerHTML := Js.string "";
                 HtmlPageClient.closeBoxRegex ();
                  Graphics.resetStyle ()

              method selectConversions n =
                HtmlPageClient.clearBox2 ();
                if n = 1 then
                  (let re = !ctrlL#automatonToRegExp in 
                    createREController re true;
                    !ctrlR#defineExample2)
                else 
                  (if n = 2 then
                  let aut = !ctrlL#fromExpressionToAutomaton in
                    createFAController aut true;
                    !ctrlR#defineExample2;
                    Cytoscape.fit !ctrlR#getCy_opt);
                  Cytoscape.fit !ctrlL#getCy_opt

              method selectLang n =
                if n = 1 then
                  (Lang.set_language (Js.string "pt");
                  HtmlPageClient.changeLang())
                else 
                  (if n = 2 then
                    (Lang.set_language (Js.string "en");
                    HtmlPageClient.changeLang()) else
                    if n = 3 then 
                    (Lang.set_language (Js.string "fr");
                    HtmlPageClient.changeLang()))

              method readFromFile n =
                let str = Js.to_string n in 
                Listeners.text := str;
                !Listeners.createTextListener ()

              method feedback =
                HtmlPageClient.clearBox1 ();
                changeCtrlL (textCtrl :> controller);
                !ctrlL#feedback
              
              method about  =
                HtmlPageClient.clearBox1 ();
                changeCtrlL (textCtrl :> controller);
                !ctrlL#about

              method tooltipNewModel =
                let textBox = Dom_html.getElementById "tooltipNewModel" in
                textBox##.innerHTML := Js.string (Lang.i18nTooltipNewModel ())

              method tooltipEditModel =
                let textBox = Dom_html.getElementById "tooltipEditModel" in
                textBox##.innerHTML := Js.string (Lang.i18nTooltipEditModel ())
              
              method tooltipFitGraph =
                let textBox = Dom_html.getElementById "tooltipFitGraph" in
                textBox##.innerHTML := Js.string (Lang.i18nTooltipFitGraph ())

              method tooltipGenerate =
                let textBox = Dom_html.getElementById "tooltipGenerate" in
                textBox##.innerHTML := Js.string (Lang.i18nTooltipGenerate ())
              
              method tooltipComplete =
                let textBox = Dom_html.getElementById "tooltipComplete" in
                textBox##.innerHTML := Js.string (Lang.i18nTooltipComplete ())
              
              method tooltipStep =
                let textBox = Dom_html.getElementById "tooltipStep" in
                textBox##.innerHTML := Js.string (Lang.i18nTooltipStep ())

              method tooltipClear =
                let textBox = Dom_html.getElementById "tooltipClear" in
                textBox##.innerHTML := Js.string (Lang.i18nTooltipClear ())

              method tooltipConvert = 
                let textBox = Dom_html.getElementById "tooltipConvert" in
                textBox##.innerHTML := Js.string (Lang.i18nTooltipConvert ())

              method tooltipFile = 
                let textBox = Dom_html.getElementById "tooltipFile" in
                textBox##.innerHTML := Js.string (Lang.i18nTooltipFile ())

              method tooltipAbout =
                let textBox = Dom_html.getElementById "tooltipAbout" in
                textBox##.innerHTML := Js.string (Lang.i18nTooltipAbout ())

              method tooltipFeedback =
                let textBox = Dom_html.getElementById "tooltipFeedback" in
                textBox##.innerHTML := Js.string (Lang.i18nTooltipFeedback ())

              method tooltipLang =
              let textBox = Dom_html.getElementById "tooltipLang" in
              textBox##.innerHTML := Js.string (Lang.i18nTooltipLang ())
    
              method m3 n =
                let name = Js.to_string n in
                !ctrlL#eliminateNode name
    
              method m4 node =
                let name = Js.to_string node in
                !ctrlL#addNode name
              
                method m5 node = 
                let name = Js.to_string node in
                !ctrlL#addFinalNode name
              
                method m6 node =
                let name = Js.to_string node in
                !ctrlL#addInitialNode name
    
                method m7 node1 node2 symbol = 
                let name1 = Js.to_string node1 in
                let name2 = Js.to_string node2 in
                let s = Js.to_string symbol in
                  let c4 = String.get s 0 in
                  !ctrlL#createTransition  
              
                method m8 node1 node2 symb = 
                let name1 = Js.to_string node1 in
                let name2 = Js.to_string node2 in
                let s = Js.to_string symb in
                  if String.length s > 1 then
                    (let text = JS.prompt (Lang.i18nWhichTransition ()) "c" in 
                    match Js.Opt.to_option text with
                    | None -> ()
                    | Some v -> 
                      let charFromString = String.get (Js.to_string v) 0 in 
                      !ctrlL#eliminateTransition (name1, charFromString, name2)
                    )
                  else 
                  (let c4 = String.get s 0 in
                  !ctrlL#eliminateTransition (name1, c4, name2))
    
                method m15 text =
                let name = Js.to_string text in
                !ctrlL#turnFinalNode name
              
              method m16 text =
                let name = Js.to_string text in
                !ctrlL#removeFinalNode name

              method start =
              if (!Lang.lang <> "en" && !Lang.lang <> "pt" && !Lang.lang <> "fr") then
                Lang.lang := "en";
              HtmlPageClient.changeLang();
              let examples = Dom_html.getElementById "examplesServer" in
              examples##.innerHTML := Js.string "";
                let lis = Examples.examples in
                List.iter (fun el -> HtmlPageClient.putButton el) lis
    
            end
      end
