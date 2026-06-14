open Js_of_ocaml
open Js
open JS
open Lang
open Listeners
open Random
open OCamlFlat.BasicTypes

class type position =
  object
    method x : int readonly_prop
    method y : int readonly_prop
  end

class type ['a] style =
  object
    method selector : js_string t prop
    method style : 'a prop
    method resetToDefault : unit meth
    method update : unit meth
  end

module DataItem =
struct

  class type data =
    object
      method id : js_string t prop
      method source : js_string t prop
      method target : js_string t prop
      method label : js_string t prop
      method nodeType : js_string t prop
    end

  class type t =
    object
      method data : data Js.t prop
      method data_fromName: js_string Js.t -> js_string Js.t meth (*ele.data(name) Get a particular data field for the element.*)
      method data_update: js_string Js.t -> js_string Js.t -> unit meth (*ele.data(name,value)Set a particular data field for the element.*)
      method group : js_string Js.t prop
      method position : position Js.t prop
      method renderedPosition : position Js.t prop
      method classes : js_string Js.t prop
      method length : number Js.t prop
      method remove : unit -> 'res Js_of_ocaml.Js.meth 
      method addClass : js_string Js.t -> unit meth
      method removeClass : js_string Js.t -> unit meth
      method lock : unit Js_of_ocaml.Js.meth
      method unlock : unit Js_of_ocaml.Js.meth 
      method incomers : js_string Js.t -> t js_array Js.t meth
      method outgoers : js_string Js.t -> t js_array Js.t meth
    end
end

class type layout_options =
  object
    method name : js_string t readonly_prop
    method rankDir : js_string t readonly_prop
  end

class type layout =
  object
    method run : unit meth
  end

class type props =
  object
    method container : Dom_html.element t prop
    method elements : DataItem.t t js_array t prop
    method style : Unsafe.any style t js_array t prop
    method layout : layout_options t prop
    method zoom : int prop
    method pan : position t prop
    method minZoom : float prop
    method maxZoom : float prop
    method zoomingEnabled : bool t prop
    method userZoomingEnabled : bool t prop
    method panningEnabled : bool t prop
    method userPanningEnabled :bool t prop
    method boxSelectionEnabled : bool t prop
    method selectionType : js_string t prop
    method touchTapThreshold : int prop
    method desktopTapThreshold : int prop
    method autolock : bool t prop
    method autoungrabify : bool t prop
    method autounselectify : bool t prop
    method headless : bool t prop
    method styleEnabled : bool t prop
    method hideEdgesOnViewport : bool t prop
    method textureOnViewport : bool t prop
    method motionBlur : bool t prop
    method motionBlurOpacity : float prop
    method wheelSensitivity : float prop
    method pixelRatio : js_string t prop
  end

class type cytoscape =
  object
    method add : DataItem.t t -> unit meth
    method remove : DataItem.t t -> unit meth
    method remove_fromSelector : js_string t -> unit meth
    method mount : Dom_html.element t -> unit meth
    method layout : layout_options t -> layout t meth
    method resize : unit meth
    method on_4 : js_string t -> js_string t opt -> ((< > t) Js.t -> (DataItem.t) Js.t -> (DataItem.t) Js.t -> (DataItem.t) Js.t -> unit) -> unit meth
    method on : js_string t -> js_string t -> (Dom_html.event Js.t -> unit) -> unit meth
    method edgehandles: 'a Js.t -> 'res meth
    method getElementById: js_string t -> DataItem.t t meth
    method cxtmenu : 'b t  -> unit meth
    method style : Unsafe.any style Js.t Js.meth
    method style_n : Unsafe.any style t js_array t -> unit meth
    method destroy: unit -> unit meth
    method autolock: bool -> unit Js.meth
    method fit : unit meth
    method edges : js_string t -> DataItem.t js_array Js.t meth
  end

type cytoscape_cs = (props t -> cytoscape t) constr

let cytoscape_cs : cytoscape_cs = Js.Unsafe.pure_js_expr "cytoscape"

let default_style : Unsafe.any style t js_array t =
  let node_style = Unsafe.coerce @@ object%js
      val selector = string "node"
      val style = def (object%js
          val label = string "data(id)"
        end)
    end in
  array [| node_style |]

let default_layout : layout_options t =
  object%js val name = string "preset" 
    val rankDir = Js.string "LR"
end

let position x y : position t =
  object%js val x = x val y = y end

let node id pos nodeType classes label : DataItem.t t =
  let data : DataItem.data t = Unsafe.obj [||] in
  let node : DataItem.t t = Unsafe.obj [||] in
  data##.id := string id;
  (match pos with None -> () | Some (x, y) -> node##.position := position x y);
  data##.nodeType := string nodeType;
  node##.classes := string classes;
  data##.label := string label;
  node##.data := data;
  node##.group := Js.string "nodes";
  node


let edge id source target label : DataItem.t t =
  let data : DataItem.data t = Unsafe.obj [||] in
  (match id with None -> () | Some id -> data##.id := Js.string id);
  data##.source := string source;
  data##.target := string target;
  data##.label := string label;
  let edge : DataItem.t t = Unsafe.obj [||] in
  edge##.data := data;
  edge##.group := string "edges";
  edge

let mk_graph ?(style=default_style) ?(layout=default_layout) ?(props=[]) container_id =
  let container = Dom_html.getElementById container_id in
  let props = array @@ Array.of_list props in
  let g : props t = Unsafe.obj [||] in
  g##.container := container;
  g##.elements := props;
  g##.style := style;
  g##.layout := layout;
  g

let display props = new%js cytoscape_cs props

let add_node cy id ?pos nodeType classes label =
(*  Firebug.console##log ("Adding node with id: " ^ id);*)
  cy##add (node id pos nodeType classes label)

let add_edge cy ?id source target label =
(*  Firebug.console##log ("Adding edge with id: '" ^ (match id with |None -> "" | Some a -> a) ^ "' from: '" ^ source ^ "' to: '" ^ target ^ "' with symbol: '" ^ label ^ "'.");*)
  cy##add (edge id source target label)

let random_layout g : layout t =
  let layout_opt = object%js
    val name = string "random"
  end in
  g##layout layout_opt

let run_layout (l : layout t) =
  l##run

let on cy event selector cb =
  match selector with
    | "" -> cy##on_4 (string event) Js.null cb
    | _ -> cy##on_4 (string event) (Js.some (string selector)) cb

let elementId (cy: cytoscape Js_of_ocaml.Js.t) (node : string) =
  cy##getElementById (Js.string node)

let getIncomers cy nodeId selector =
  let node = elementId cy nodeId in
  let elements = node##(incomers (Js.string selector)) in
    Array.to_list (Js.to_array elements)
    
let getOutgoers cy nodeId selector =
  let node = elementId cy nodeId in
  let elements = node##(outgoers (Js.string selector)) in
    Array.to_list (Js.to_array elements)
    
let getEdges cy selector =
  Array.to_list (Js.to_array (cy##edges (Js.string selector)))

let data_fromName element name =
  Js.to_string (element##data_fromName (Js.string name))
  
let data_update element name value =
  element##data_update (Js.string name) (Js.string value)

let faLayout : layout_options Js.t = (**Layout for finite automata**)
  object%js val name = Js.string "grid"
            val rankDir = Js.string "LR"
          end

let reLayout : layout_options Js.t = (**Layout for regular expression trees**)
  object%js val name = Js.string "dagre"
            val rankDir = Js.string "TB"
          end

let cfglayout : layout_options Js.t = (**Layout for context free grammars**)
  object%js val name = Js.string "dagre" 
            val rankDir = Js.string ""
          end

let edgehandlesOptions =
  object%js
    val canConnect = fun (sourceNode : DataItem.t) (targetNode : DataItem.t) -> Js.bool true
    val edgeParams = fun (sourceNode : DataItem.t) (targetNode : DataItem.t) -> object%js end
    val hoverDelay = 150
    val snap = Js.bool true
    val snapThreshold = 50
    val snapFrequency = 15
    val noEdgeEventsInDraw = Js.bool true
    val disableBrowserGestures = Js.bool true
  end

let menu cy eh= 
  Js.Unsafe.coerce @@ object%js
(*    val menuRadius = fun element -> (70)*)
    val selector = Js.string "node"
    val commands = 
      let menu1 = Js.def (object%js
        val content = Js.string (Lang.i18nTextRemove())
        val select = fun element -> 
          !ListenersFA.removeNode (data_fromName element "id");
          !Listeners.updateRightListener ()
      end) in
      let menu2 = Js.def (object%js
        val content = Js.string (Lang.i18nTextTurnFinal())
        val select = fun element -> 
          !ListenersFA.turnFinal (data_fromName element "id");
          !Listeners.updateRightListener ()
      end) in
      let menu3 = Js.def (object%js
        val content = Js.string (Lang.i18nTextRemoveFinal())
        val select = fun element -> 
          !ListenersFA.removeTypeFinal (data_fromName element "id");
          !Listeners.updateRightListener ()
      end) in 
      let menu4 = Js.def (object%js
        val content = Js.string (Lang.i18nTextTurnInitial())
        val select = fun element -> 
          !ListenersFA.turnNodeInitial (data_fromName element "id");
          !Listeners.updateRightListener ()
      end) in
      let menu5 = Js.def (object%js
        val content = Js.string (Lang.i18nTextRenameState())
        val select = fun element -> 
          !ListenersFA.renameNodeListener (data_fromName element "id");
          !Listeners.updateRightListener ()
      end) in
      let menu6 = Js.def (object%js
        val content = Js.string (Lang.i18nTextAddTransition())
        val select = fun element -> 
          eh##start element
      end) in
      Js.array [|menu1; menu2; menu3; menu4; menu5; menu6|]
  end 

let menu2 = 
  Js.Unsafe.coerce @@ object%js
    val selector = Js.string "core"
    val commands = 
      let menu1 = Js.def (object%js
        val content = Js.string (Lang.i18nTextAdd ())
        val select = fun element evt -> 
          !ListenersFA.addNode evt##.position##.x evt##.position##.y;
          !Listeners.updateRightListener ()
      end) in
      let menu2 = Js.def (object%js
        val content = Js.string (Lang.i18nTextAddInitial ())
        val select = fun element evt -> 
          !ListenersFA.addInitialNode evt##.position##.x evt##.position##.y;
          !Listeners.updateRightListener ()
      end) in 
      let menu3 = Js.def (object%js
        val content = Js.string (Lang.i18nTextAddFinal ())
        val select = fun element evt -> 
          !ListenersFA.addFinalNode evt##.position##.x evt##.position##.y;
          !Listeners.updateRightListener ()
      end) in 
      Js.array [|menu1; menu2; menu3|]
  end

  let menu3 = 
    Js.Unsafe.coerce @@ object%js
      val selector = Js.string "edge"
      val commands = 
        let menu1 = Js.def (object%js
          val content = Js.string (Lang.i18nTextRemove ())
          val select = fun element -> 
            (let source = element##source in 
              let srcId = data_fromName source "id" in
              let target = element##target in 
              let trgId = data_fromName target "id" in
              let symb = data_fromName element "label" in
                !ListenersFA.removeTransition srcId trgId symb;
                !Listeners.updateRightListener ())
        end) in
        Js.array [|menu1|]
    end

let paintNodeStyle node color: Js.Unsafe.any style Js.t Js.js_array Js.t =
  let node_name_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string ("#" ^ node)
      val style = Js.def (object%js
        val backgroundColor = Js.string color
      end)
  end in
  Js.array [|node_name_style|]

let faStyle : Js.Unsafe.any style Js.t Js.js_array Js.t = (**Left FA style**)
  let node_name_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string "node[label]"
      val style = Js.def (object%js
        val content = Js.string "data(label)"
        val textHalign = Js.string "center"
        val textValign = Js.string "bottom"
        (* Improve label readability across dark/light backgrounds *)
        val fontSize = Js.string "12px"
        val fontWeight = Js.string "700"
        val color = Js.string "#f8fafc"
        val textOutlineColor = Js.string "#04121c"
        val textOutlineWidth = Js.string "2px"
        val textBackgroundColor = Js.string "#0b1220"
        val textBackgroundOpacity = Js.string "0.55"
        val textBackgroundPadding = Js.string "2px"
        val textBackgroundShape = Js.string "roundrectangle"
        (* Aurora Automata: glowing state node on the dark viewport *)
        val backgroundColor = Js.string "#1b2742"
        val fontFamily = Js.string "'JetBrains Mono', ui-monospace, monospace"
        val borderWidth = Js.string "2.5px"
        val borderColor = Js.string "#46e0ff"
        val width = Js.string "42px"
        val height = Js.string "42px"
        val textMarginY = Js.string "3"
      end)
  end in
  let edge_symbol_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string "edge[label]"
      val style = Js.def (object%js
        val content = Js.string "data(label)"
        (* Improve edge-label readability across dark/light backgrounds *)
        val fontSize = Js.string "11px"
        val fontWeight = Js.string "700"
        val color = Js.string "#f8fafc"
        val textOutlineColor = Js.string "#04121c"
        val textOutlineWidth = Js.string "2px"
        val textBackgroundColor = Js.string "#0b1220"
        val textBackgroundOpacity = Js.string "0.55"
        val textBackgroundPadding = Js.string "2px"
        val textBackgroundShape = Js.string "roundrectangle"
      end)
    end in
  let edge_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string "edge"
    val style = Js.def (object%js
      val curveStyle = Js.string "bezier"
      val targetArrowShape = Js.string "triangle"
      (* Aurora Automata: themed transitions *)
      val width = Js.string "2"
      val lineColor = Js.string "#6fb4e6"
      val targetArrowColor = Js.string "#6fb4e6"
    end)
  end in
  let node_transparent_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string "#transparent"
    val style = Js.def (object%js
      val visibility = Js.string "hidden"
    end)
  end in
  let node_style_success = Js.Unsafe.coerce @@ object%js
    val selector = Js.string ".SUCCESS"
    val style = Js.def (object%js
      val borderWidth = Js.string "6px"
      val borderColor = Js.string "#6ff0c4"
      val borderStyle = Js.string "double"
      val textMarginY = Js.string "5"
    end)
  end in
  let eh_handle_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string ".eh-handle"
      val style = Js.def (object%js
        val backgroundColor = Js.string "red"
        val width = Js.string "12"
        val height = Js.string "12"
        val shape = Js.string "ellipse"
        val overlayOpacity = Js.string "0"
        val borderWidth = Js.string "12"
        val borderOpacity = Js.string "0"
      end)
  end in
  let eh_hover_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string ".eh-hover"
      val style = Js.def (object%js
        val backgroundColor = Js.string "red"
      end)
  end in
  let eh_source_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string ".eh-source"
      val style = Js.def (object%js
        val borderWidth = Js.string "2"
        val borderColor = Js.string "red"
      end)
  end in
  let eh_target_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string ".eh-target"
      val style = Js.def (object%js
        val borderWidth = Js.string "2"
        val borderColor = Js.string "red"
      end)
  end in
  let eh_preview_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string ".eh-preview"
      val style = Js.def (object%js
        val backgroundColor = Js.string "red"
        val lineColor = Js.string "red"
        val targetArrowColor = Js.string "red"
        val sourceArrowColor = Js.string "red"
      end)
  end in
  let eh_ghost_edge_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string ".eh-ghost-edge"
      val style = Js.def (object%js
        val backgroundColor = Js.string "red"
        val lineColor = Js.string "red"
        val targetArrowColor = Js.string "red"
        val sourceArrowColor = Js.string "red"
      end)
  end in
  let eh_ghost_edge_preview_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string ".eh-ghost-edge.eh-preview-active"
      val style = Js.def (object%js
        val opacity = Js.string "0"
      end)
  end in
  Js.array [| node_name_style; edge_symbol_style; edge_style;
              node_transparent_style; node_style_success;
              eh_handle_style; eh_hover_style; eh_source_style;
              eh_target_style; eh_preview_style; eh_ghost_edge_style;
              eh_ghost_edge_preview_style |]

let faStyle2 : Js.Unsafe.any style Js.t Js.js_array Js.t = (**Right FA style**)
  let node_name_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string "node[label]"
    val style = Js.def (object%js
      val content = Js.string "data(label)"
      val textHalign = Js.string "center"
      val textValign = Js.string "bottom"
      (* Improve label readability across dark/light backgrounds *)
      val fontSize = Js.string "12px"
      val fontWeight = Js.string "700"
      val color = Js.string "#f8fafc"
      val textOutlineColor = Js.string "#04121c"
      val textOutlineWidth = Js.string "2px"
      val textBackgroundColor = Js.string "#0b1220"
      val textBackgroundOpacity = Js.string "0.55"
      val textBackgroundPadding = Js.string "2px"
      val textBackgroundShape = Js.string "roundrectangle"
      (* Aurora Automata: glowing state node on the dark viewport *)
      val backgroundColor = Js.string "#1b2742"
      val fontFamily = Js.string "'JetBrains Mono', ui-monospace, monospace"
      val borderWidth = Js.string "2.5px"
      val borderColor = Js.string "#46e0ff"
      val width = Js.string "42px"
      val height = Js.string "42px"
    end)
  end in
  let edge_symbol_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string "edge[label]"
    val style = Js.def (object%js
      val content = Js.string "data(label)"
      (* Improve edge-label readability across dark/light backgrounds *)
      val fontSize = Js.string "11px"
      val fontWeight = Js.string "700"
      val color = Js.string "#f8fafc"
      val textOutlineColor = Js.string "#04121c"
      val textOutlineWidth = Js.string "2px"
      val textBackgroundColor = Js.string "#0b1220"
      val textBackgroundOpacity = Js.string "0.55"
      val textBackgroundPadding = Js.string "2px"
      val textBackgroundShape = Js.string "roundrectangle"
    end)
  end in
  let edge_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string "edge"
    val style = Js.def (object%js
      val curveStyle = Js.string "bezier"
      val targetArrowShape = Js.string "triangle"
      (* Aurora Automata: themed transitions *)
      val width = Js.string "2"
      val lineColor = Js.string "#6fb4e6"
      val targetArrowColor = Js.string "#6fb4e6"
    end)
  end in
  let node_transparent_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string "#transparent1"
    val style = Js.def (object%js
      val visibility = Js.string "hidden"
    end)
  end in
  let node_style_success = Js.Unsafe.coerce @@ object%js
    val selector = Js.string ".SUCCESS"
    val style = Js.def (object%js
      val borderWidth = Js.string "6px"
      val borderColor = Js.string "#6ff0c4"
      val borderStyle = Js.string "double"
    end)
  end in
  Js.array [| node_name_style; edge_symbol_style; edge_style;
              node_transparent_style; node_style_success |]


let reStyle : Js.Unsafe.any style Js.t Js.js_array Js.t = (**RE style**)
  let node_name_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string "node[label]"
    val style = Js.def (object%js
      val content = Js.string "data(label)"
      val textHalign = Js.string "center"
      val textValign = Js.string "center"
      val width = Js.string "40px"
      val height = Js.string "40px"
    end)
  end in
  let node_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string "node"
    val style = Js.def (object%js
      val backgroundColor = Js.string "white"
    end)
  end in
  let edge_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string "edge"
    val style = Js.def (object%js
      val curveStyle = Js.string "bezier"
      val targetArrowShape = Js.string "triangle"
      val width = Js.string "3"
      val lineColor = Js.string "#6fb4e6"
      val targetArrowColor = Js.string "#6fb4e6"
    end)
  end in
  let node_fail_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string "node[label = \'Fail\']"
    val style = Js.def (object%js
      val color = Js.string "red"
    end)
  end in
  Js.array [| node_name_style; node_style; edge_style; node_fail_style |]

let cfgStyle : Js.Unsafe.any style Js.t Js.js_array Js.t = (**CFG style**)
  let node_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string "node"
    val style = Js.def (object%js
      val label = Js.string "data(label)"
      val textHalign = Js.string "center"
      val textValign = Js.string "center"
      val backgroundColor = Js.string "#e8eeff"
      val borderWidth = Js.string "2"
      val borderColor = Js.string "#46e0ff"
      val fontFamily = Js.string "'JetBrains Mono', monospace"
    end)
  end in
  let node_selected_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string "node.selected"
    val style = Js.def (object%js
      val backgroundColor = Js.string "lightblue"
    end)
  end in
  let node_child_selected_style = Js.Unsafe.coerce @@ object%js
    val selector = Js.string "node.childrenSelected"
    val style = Js.def (object%js
      val backgroundColor = Js.string "lightgreen"
    end)
  end in
  let node_child_epsilon_syle = Js.Unsafe.coerce @@ object%js
    val selector = Js.string "node.epsilon"
    val style = Js.def (object%js
      val backgroundColor = Js.string "lightyellow"
    end)
  end in
  let node_style_root = Js.Unsafe.coerce @@ object%js
    val selector = Js.string "node[nodeType = \'root\']"
    val style = Js.def (object%js
      val backgroundColor = Js.string "white"
    end)
  end in
  let node_style_leaf = Js.Unsafe.coerce @@ object%js
    val selector = Js.string "node[nodeType = \'leaf\']"
    val style = Js.def (object%js
      val backgroundColor = Js.string "white"
    end)
  end in
  Js.array [| node_style; node_style_root; node_style_leaf;
              node_selected_style;
              node_child_selected_style;
              node_child_epsilon_syle |]

let applyStyle cy style =
  cy##style##resetToDefault;
  Array.iter (fun s -> let s = Js.Unsafe.coerce s in
                     cy##style##(selector(s##.selector))##style(s##.style)
           ) style;
  cy##style##update
  
let resetStyle cy style = (*TODO Port from original resetStyle and especific for FA. Make for any model?*)
  let styles = Js.to_array style in
  cy##style##resetToDefault;
  Array.iter (fun s -> let s = Js.Unsafe.coerce s in
                       (Js.Unsafe.coerce cy)##style##(selector(s##.selector))##style(s##.style)
             ) styles;
  cy##style##update

let removeAllElements cy = 
  cy##remove_fromSelector (Js.string "node")

let resetFaElems cy = 
  removeAllElements cy;
  add_node cy "transparent" ~pos:(0,200) "" "transparent" "transparent"
  

let paintNode cy node color = 
  ignore(
    (Js.Unsafe.coerce cy)##
    style##
    (selector (Js.string ("#" ^ node)) )##
    style(Js.Unsafe.coerce @@ object%js
      val backgroundColor = Js.string color
    end)
  )##update

let initCy cy =
  let props = mk_graph cy in
  let cy = display props in
  cy

let initFaCy cyContainer =
  let props = mk_graph ~style:faStyle ~layout: faLayout cyContainer in
  let cy = display props in
  (* Some Cytoscape extensions may not be registered depending on how the page
     loads external scripts. Guard calls to extension APIs so the app still
     runs (even if some UI features like context menus are unavailable). *)
  let eh =
    let cyu = Js.Unsafe.coerce cy in
    let has_edgehandles =
      Js.Optdef.test
        (Js.Unsafe.get cyu "edgehandles" : Js.Unsafe.any Js.Optdef.t)
    in
    if has_edgehandles then
      cyu##edgehandles edgehandlesOptions
    else
      Js.Unsafe.coerce
        (object%js
           method start (_ : DataItem.t Js.t) = ()
         end)
  in
  on cy "ehcomplete" "" (fun event sourceNode targetNode addedEles -> 
    let source = data_fromName sourceNode "id" in 
    let target = data_fromName targetNode "id" in
    let ele = data_fromName addedEles "id" in 
    let getElement = elementId cy ele in 
      cy##remove (getElement);
      !ListenersFA.addTransition source target;
      !Listeners.updateRightListener ()
  );
  let has_cxtmenu =
    let cyu = Js.Unsafe.coerce cy in
    Js.Optdef.test
      (Js.Unsafe.get cyu "cxtmenu" : Js.Unsafe.any Js.Optdef.t)
  in
  if has_cxtmenu && cyContainer <> "cy2" then begin
    cy##cxtmenu(menu cy eh);
    cy##cxtmenu(menu2);
    cy##cxtmenu(menu3)
  end;
  add_node cy ~pos:(0,200) "transparent" "" "transparent" "transparent";
  cy##autolock( false );
  cy

let menuTM cy eh =
  Js.Unsafe.coerce @@ object%js
    val selector = Js.string "node"
    val commands =
      let menu1 = Js.def (object%js
        val content = Js.string (Lang.i18nTextRemove())
        val select = fun element ->
          !ListenersTM.removeNode (data_fromName element "id");
          !Listeners.updateRightListener ()
      end) in
      let menu2 = Js.def (object%js
        val content = Js.string (Lang.i18nTextTurnFinal())
        val select = fun element ->
          !ListenersTM.turnFinal (data_fromName element "id");
          !Listeners.updateRightListener ()
      end) in
      let menu3 = Js.def (object%js
        val content = Js.string (Lang.i18nTextRemoveFinal())
        val select = fun element ->
          !ListenersTM.removeTypeFinal (data_fromName element "id");
          !Listeners.updateRightListener ()
      end) in
      let menu4 = Js.def (object%js
        val content = Js.string (Lang.i18nTextTurnInitial())
        val select = fun element ->
          (* For TM, we interpret "make initial" as set initial state. *)
          !ListenersTM.turnNodeInitial (data_fromName element "id");
          !Listeners.updateRightListener ()
      end) in
      let menu5 = Js.def (object%js
        val content = Js.string (Lang.i18nTextRenameState())
        val select = fun element ->
          !ListenersTM.renameNodeListener (data_fromName element "id");
          !Listeners.updateRightListener ()
      end) in
      let menu6 = Js.def (object%js
        val content = Js.string (Lang.i18nTextAddTransition())
        val select = fun element ->
          eh##start element
      end) in
      Js.array [| menu1; menu2; menu3; menu4; menu5; menu6 |]
  end

let menuTM2 =
  Js.Unsafe.coerce @@ object%js
    val selector = Js.string "core"
    val commands =
      let menu1 = Js.def (object%js
        val content = Js.string (Lang.i18nTextAdd ())
        val select = fun element evt ->
          !ListenersTM.addNode evt##.position##.x evt##.position##.y;
          !Listeners.updateRightListener ()
      end) in
      let menu2 = Js.def (object%js
        val content = Js.string (Lang.i18nTextAddInitial ())
        val select = fun element evt ->
          !ListenersTM.addInitialNode evt##.position##.x evt##.position##.y;
          !Listeners.updateRightListener ()
      end) in
      let menu3 = Js.def (object%js
        val content = Js.string (Lang.i18nTextAddFinal ())
        val select = fun element evt ->
          !ListenersTM.addFinalNode evt##.position##.x evt##.position##.y;
          !Listeners.updateRightListener ()
      end) in
      Js.array [| menu1; menu2; menu3 |]
  end

let menuTM3 =
  Js.Unsafe.coerce @@ object%js
    val selector = Js.string "edge"
    val commands =
      let menu1 = Js.def (object%js
        val content = Js.string (Lang.i18nTextRemove ())
        val select = fun element ->
          (let source = element##source in
           let srcId = data_fromName source "id" in
           let target = element##target in
           let trgId = data_fromName target "id" in
           let lbl = data_fromName element "label" in
           !ListenersTM.removeTransition srcId trgId lbl;
           !Listeners.updateRightListener ())
      end) in
      Js.array [| menu1 |]
  end

let initTmCy cyContainer =
  let props = mk_graph ~style:faStyle ~layout:faLayout cyContainer in
  let cy = display props in
  let eh = (Js.Unsafe.coerce cy)##edgehandles edgehandlesOptions in
  on cy "ehcomplete" "" (fun event sourceNode targetNode addedEles ->
    let source = data_fromName sourceNode "id" in
    let target = data_fromName targetNode "id" in
    let ele = data_fromName addedEles "id" in
    let getElement = elementId cy ele in
    cy##remove (getElement);
    !ListenersTM.addTransition source target;
    !Listeners.updateRightListener ()
  );
  if cyContainer <> "cy2" then begin
    cy##cxtmenu(menuTM cy eh);
    cy##cxtmenu(menuTM2);
    cy##cxtmenu(menuTM3)
  end;
  add_node cy ~pos:(0,200) "transparent" "" "transparent" "transparent";
  cy##autolock(false);
  cy

let startTree cyContainer =
  let props = mk_graph ~style:reStyle cyContainer in
  let cy = display props in
  run_layout (cy##layout reLayout);
  cy

let initLL1Cy cyContainer =
  let props = mk_graph ~style:cfgStyle cyContainer in
  let cy = display props in
  run_layout (cy##layout cfglayout);
  cy

let addEdge cy (first, symb, second) =
  let nId = first ^ second in
    let getEdge = elementId cy nId in
      if (Js.float_of_number getEdge##.length) = 0. then(
        add_edge cy ~id:nId first second (symb2str symb))
      else 
        (let  test1 = Js.Unsafe.coerce (getEdge) in
          let k = Js.to_string (test1##data##.label) in 
        cy##remove (getEdge);
        let newSymbol = k ^ ", " ^ (symb2str symb) in
        add_edge cy ~id:nId first second newSymbol)

let addNode cy node ?(x = Random.int 1399) ?(y = Random.int 299) isStart isFinal =
  let verify = elementId cy node in
    if ((Js.float_of_number verify##.length) < 1.) then
      if (isFinal = true) then
        if (isStart = true) then
          (add_node ~pos:(60, 140) cy node "" "SUCCESS" node;
          (elementId cy node)##lock;
          addEdge cy ("transparent", symb " ", node) )
        else
          add_node cy ~pos:(x, y) node "" "SUCCESS" node
      else 
        if (isStart = true) then
          (add_node cy ~pos:(60, 140) node "" "NOT" node;
          (elementId cy node)##lock;
          addEdge cy ("transparent", symb " ", node) )
        else 
          add_node cy ~pos:(x, y) node "" "NOT" node

let removeNode cy node =
  let element = elementId cy node in
    cy##remove(element)

let turnFinal cy name =
  let nn = elementId cy name in
    nn##addClass(Js.string "SUCCESS")

let removeFinal cy name =
  let nn = elementId cy name in
    nn##removeClass (Js.string "SUCCESS")

let removeEdge cy source symb target =
  let nId = (source ^ target) in
  let getEdge = cy##getElementById (Js.string nId) in
  let magic = Js.Unsafe.coerce getEdge in
  let k = magic##data##.label in 
  cy##remove(getEdge);
  let g = ref "" in
  for i = 0 to k##.length do
    let j = Js.to_string (k##charAt (i)) in
    JS.log (j);
    if j <> "," && j <> " " && j <> symb && j <> "" then
      (JS.log (j);
      if (String.length !g) = 0 then
        g := j
      else 
        g := !g ^ ", " ^ j;
      JS.log (JS.string ("g is " ^ !g)))
  done;
  cy##remove(getEdge);
  if (String.length !g > 0) then
    add_edge cy ~id:nId source target !g

let destroyGraph cy =
  cy##destroy()

let fit cy = 
  match cy with
  | None -> ()
  | Some c ->
      c##resize;
      (try
         let node_count =
           try
             let nodes = Js.Unsafe.fun_call (Js.Unsafe.get c "nodes") [||] in
             int_of_float (Js.float_of_number (Js.Unsafe.get nodes "length"))
           with _ -> 0
         in
         if node_count <= 2 then (
           (* Don’t call fit() here: it centers + can over-zoom small graphs. *)
           let zc = 1.05 in
           ignore (Js.Unsafe.fun_call (Js.Unsafe.get c "zoom")
             [| Js.Unsafe.inject (Js.number_of_float zc) |]);

           (* Hard-set a pleasant “start” viewport for empty graphs. *)
           let pan_obj = Js.Unsafe.obj [|
             ("x", Js.Unsafe.inject (Js.number_of_float 90.0));
             ("y", Js.Unsafe.inject (Js.number_of_float 160.0))
           |] in
           ignore (Js.Unsafe.fun_call (Js.Unsafe.get c "pan") [| Js.Unsafe.inject pan_obj |])
         ) else (
           (* Normal graphs: fit, then cap insane zoom-in *)
           ignore (Js.Unsafe.fun_call (Js.Unsafe.get c "fit")
             [| Js.Unsafe.inject Js.null; Js.Unsafe.inject (Js.number_of_float 48.0) |]);
           let z = Js.Unsafe.fun_call (Js.Unsafe.get c "zoom") [||] in
           let zf = Js.float_of_number z in
           let zmax = 1.35 in
           if zf > zmax then
             ignore (Js.Unsafe.fun_call (Js.Unsafe.get c "zoom")
               [| Js.Unsafe.inject (Js.number_of_float zmax) |])
         );

         if node_count <= 2 then (
           let tr = c##getElementById (Js.string "transparent") in
           let tx = tr##.position##.x in
           let ty = tr##.position##.y in
           (* Anchor the “start” area towards top-left of the viewport. *)
           let desired_x = 30. in
           let desired_y = 120. in
           let z = Js.Unsafe.fun_call (Js.Unsafe.get c "zoom") [||] in
           let zc = Js.float_of_number z in
           let pan_x = desired_x -. (float_of_int tx *. zc) in
           let pan_y = desired_y -. (float_of_int ty *. zc) in
           let pan_obj = Js.Unsafe.obj [|
             ("x", Js.Unsafe.inject (Js.number_of_float pan_x));
             ("y", Js.Unsafe.inject (Js.number_of_float pan_y))
           |] in
           ignore (Js.Unsafe.fun_call (Js.Unsafe.get c "pan") [| Js.Unsafe.inject pan_obj |])
         )
       with _ -> ())

let makeTreeNode cy id node =
  add_node cy id "" "" node;
  run_layout (cy##layout reLayout)

let makeTreeEdge cy idNode1 idNode2 =
  let nId = idNode1 ^ "_" ^ idNode2 in
    add_edge cy ~id:nId idNode1 idNode2 "";
    run_layout (cy##layout reLayout)

let changeDirection cy2 layoutDir =
  if (layoutDir = "LR") then
    (run_layout (cy2##layout (object%js 
                            val name = Js.string "dagre"
                            val rankDir = Js.string "TB"
                            end));
    "TB")
  else 
    (run_layout (cy2##layout (object%js 
                            val name = Js.string "dagre"
                            val rankDir = Js.string "LR"
                            end));
    "LR")

