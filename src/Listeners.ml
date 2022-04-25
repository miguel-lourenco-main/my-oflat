(*
 * Listeners.ml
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
 * Description: Part of the controller that is acessible from the
 * Visualizer (HtmlPageClient). Using this module, we avoid the need to use
 * mutually recursive modules.
 *)

let null = ref (fun () -> ())

  module Listeners = 
    struct
      let closeLeftListener = null
      let closeRightListener = null
      let createTextListener = null
      let defineInformationBoxListener = null
      let showModelListener = null
      
      let text = ref ""

      let elementId = ref ""
      let startId = ref ""
      let symb = ref ""
      let endId = ref ""
    end

  module ListenersFA = 
    struct
      include Listeners
      let changeDirectionListener = null
      let defineInformationBoxListener = null
      let paintAllProductivesListener = null
      let paintAllReachableListener = null
      let paintAllUsefulListener = null
      let cleanUselessListener = null
      let removeNode = null
      let turnFinal = null
      let addNode = null
      let removeTypeFinal = null
      let turnNodeInitial = null
      let addInitialNode = null
      let addFinalNode = null
      let addTransition = null
      let removeTransition = null
      let getDeterministicListener = null
      let defineMinimizedListener = null
    end

  module ListenersRE =
    struct
      include Listeners
      let resultCountListener = null
      let previousTreeListener = null
      let nextTreeListener = null
      let defineNumberTreesListener = null
      let changeDirectionListener = null
  end
  
  module ListenersCFG =
    struct
      include Listeners
      let cleanCFGListener = null
      let removeLeftRecursionListener = null
      let leftFactoringListener = null
      let defineCFGInformationBoxListener = null
      let defineCFGInformationBox2Listener = null
      let tablesListener = null
      let parsingTableListener = null
      let generateCFGListener = null
      let recursiveDescedentParserListener = null
      let simpleToggleListener = null
      let removeEpsilonListener = null
      let removeUnitListener = null
      let previousNewCFGListener = null
      let nextNewCFGListener = null
      let transformLL1Listener = null
  end
  
  module ListenersEXER = 
    struct
      include Listeners
      let checkExerciseListener = null
      let clearExerciseListener = null
  end
