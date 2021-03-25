(*
 * Lang.ml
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
 * Description: support for internationalization.
 *)

open Js_of_ocaml
open CSS

module Lang =
  struct
    let default_language () =
      (Js.Optdef.get
        Dom_html.window##.navigator##.language
          (fun () ->
            Js.Optdef.get Dom_html.window##.navigator##.userLanguage (fun () -> Js.string "en")))
        ##substring
        0
        2
      
    let lang =
      ref
      (Js.to_string (Js.Optdef.case Dom_html.window##.localStorage default_language (fun st ->
          Js.Opt.get (st##getItem (Js.string "hyp_lang")) default_language)))

    let set_language language =
        lang := Js.to_string (language)
    
    let i18nKey = 
      ["en"; "pt"]
    
    let rec i18n sl =
      let rec i18nX l sl =
        match l, sl with
          | [], _ -> failwith "i18nX"
          | _, [] -> failwith "i18nX"
          | x::_, y::_ when x = !lang -> y
          | _::xs, _::ys -> i18nX xs ys
      in
        i18nX i18nKey sl
  
  (** ---------------- Barra lateral primeiro bloco ----------------- **)
    let i18nTitle () = 
      i18n ["OFLAT"; "OFLAT"]

    let i18nVersion () = 
      i18n ["Version 1.3"; "Versão 1.3"]

    let i18nDefine () = 
      i18n ["Define regular expression"; "Definir expressão regular"]

    let i18nStartGraph () = 
      i18n ["New automaton"; "Novo autómato"]

    let i18nFitGraph () = 
      i18n ["Fit automaton to box"; "Ajustar autómato à caixa"]

(** ---------------- Barra lateral segundo bloco ----------------- **)
    let i18nGenerate () = 
      i18n ["Generate words with size X"; "Gerar palavras de tamanho X"]
    
    let i18nTesting () = 
      i18n ["Test word"; "Testar palavra"]

    let i18nStep () = 
      i18n ["Step-by-step word acceptance"; "Aceitação passo-a-passo da palavra"]

    let i18nStart () = 
      i18n ["Start"; "Início"]

    let i18nClearAuto () = 
      i18n ["Clean Automaton"; "Limpar Autómato"]

  (** ---------------- Barra lateral terceiro bloco ----------------- **)
    let i18nSelectConv () = 
      i18n ["Convert to"; "Converter em"]

    let i18nSelectRegex () = 
      i18n ["Regular Expression"; "Expressão Regular"]

    let i18nSelectAutomaton () = 
      i18n ["Automaton"; "Autómato"]

  (** ---------------- Barra lateral quarto bloco ----------------- **)
    
  let i18nImportTitle () = 
    i18n ["Import example:"; "Importar exemplo:"]

  let i18nServer () = 
    i18n ["Pre-defined examples"; "Exemplos pré-definidos"]

  (** ---------------- Barra lateral quinto bloco ----------------- **)

  let i18nSelectedL () = 
    i18n ["Language"; "Língua"]

  let i18nSelectPT () = 
    i18n ["Portuguese"; "Português"]

  let i18nSelectEN () = 
    i18n ["English"; "Inglês"]
  
  let i18nAbout () = 
    i18n ["About"; "Sobre"]

  let i18nFeedback () = 
    i18n ["Feedback"; "Feedback"]

  (** ---------------- Barra de topo ----------------- **)

  let i18nMainTitle1 () = 
    i18n ["Animated Automata"; "Autómatos Animados"]

  let i18nMainTitle2 () = 
    i18n ["Regular Expressions"; "Expressões Regulares"]

  let i18nMainTitle3 () = 
    i18n ["Exercises"; "Exercícios"]

  (** ---------------- Footer ----------------- **)

  let i18nDeveloped () = 
    i18n ["Developed in "; "Desenvolvido em "]

  let i18nNovaLincs () = 
      i18n ["NOVA-LINCS"; "NOVA-LINCS"]
  
  let i18nProject () = 
    i18n [" by the projects "; " pelos projectos "]

  let i18nFactor () = 
    i18n ["Factor"; "Factor"]

  let i18nAnd () = 
    i18n [" and "; " e "]
    
  let i18nLeafs () = 
    i18n [" LEAFs"; " LEAFs"]
  
  let i18nFinancing () = 
    i18n [" / Co-financed by "; " / Co-financiado por "]

  let i18nFooter () = 
    i18n ["Tezos Foundation"; "Fundação Tezos"]
    
  let i18nFooter1 () = 
    i18n ["INRIA Foundation"; "Fundação INRIA"]

  (** ---------------- Automatos ----------------- **)

  let i18nFormatting () = 
    i18n ["See automaton specification"; "Ver especificação do Autómato"]

  let i18nClean () = 
    i18n ["Clean"; "Limpar"]

  let i18nDeterministic () = 
    i18n ["Make deterministic"; "Tornar determinista"]

  let i18nMinimize () = 
    i18n ["Minimize automaton"; "Minimizar autómato"]

  let i18nProductive () = 
    i18n ["Productive states"; "Estados produtivos"]

  let i18nAccessible () = 
    i18n ["Accessible states"; "Estados acessiveis"]

  let i18nUseful () = 
    i18n ["Useful states"; "Estados úteis"]

  (* let i18nInfoBox () = 
    i18n ["Data about the Automaton"; "Dados sobre o Autómato"] *)

  let i18nIsDeterministic () = 
    i18n ["The automaton is deterministic. "; "O autómato é determinista. "]

  let i18nNotDeterministic () = 
    i18n ["The Automaton is not deterministic. "; "O Autómato não é determinista. "]

  let i18nIsMinimal () = 
    i18n ["The Automaton is minimal. "; "O Autómato é mínimo. "]

  let i18nNotMinimal () = 
    i18n ["The automaton is not minimal. "; "O autómato não é mínimo. "]

  let i18nNotUseless () = 
    i18n ["The automaton has no useless states. "; "O autómato não tem estados inúteis. "]

  let i18nHas () = 
    i18n ["The automaton has "; "O autómato tem "]
  
  let i18nUselessStates () = 
    i18n [" useless states. "; " estados inúteis. "]

  let i18nNumberStates () = 
      i18n ["Number of states: "; "Número de Estados: "]

  let i18nNumberTransitions () = 
    i18n ["Number of transitions: "; "Número de Transições: "]

  (** ---------------- Regular Expressions ----------------- **)

  let i18nDirection () = 
    i18n ["Change tree direction"; "Mudar direção da árvore"]

  (** ---------------- Exercises ----------------- **)

  let i18nVerify () = 
    i18n ["Verify"; "Verificar"]

  let i18nNonAccepted () = 
    i18n ["Words that should not be accepted: "; "Palavras que não devem ser aceites: "]

  let i18nAcceptedWords () = 
    i18n ["Words that should be accepted: "; "Palavras que devem ser aceites: "]

  let i18nProblem () = 
    i18n ["Problem: "; "Problema: "]

  let i18nEnumTitle () = 
    i18n ["Exercise"; "Exercício"]

  let i18nRight () = 
    i18n ["Correct answer"; "Resposta correcta"]

  let i18nWrong () = 
    i18n ["Wrong answer"; "Resposta errada"]

  (** ---------------- Palavras Geradas ----------------- **)

  let i18nGenerateWords () = 
    i18n ["Generated Words:"; "Palavras Geradas:"]

  (** ---------------- Accept das Expressões Regulares ----------------- **)

  let i18nWordAccepted () = 
    i18n ["The word is accepted"; "A palavra é aceite"]

  let i18nWordNotAccepted () = 
    i18n ["The word is not accepted"; "A palavra não é aceite"]

  let i18nExists () = 
    i18n ["There are "; "Existem "]

  let i18nGoodDerivations () = 
    i18n [" successful derivations: "; " derivações bem sucedidas: "]

  let i18nBadDerivations () = 
    i18n [" failed derivations: "; " derivações falhadas: "]

  let i18nBy () = 
    i18n [" by "; " por "]

  let i18nNext () = 
    i18n ["Next"; "Próxima"]

  let i18nPrevious () = 
    i18n ["Previous"; "Anterior"]

  (** ---------------- Alertas ----------------- **)

  let i18nAlertMinimum () = 
    i18n ["The automaton is already minimal"; "O Autómato já é mínimo"]

  let i18nAlertNeedsDeterministic () = 
    i18n ["The Automaton must be deterministic in order to be minimized"; 
    "O Autómato tem de ser determinista para poder ser minimizado"]

  let i18nAlertDelete () = 
    i18n ["It is not possible to delete the initial state, change the initial state to another one and then delete the desired one!"; 
    "Não é possível eliminar estado inicial, troque o estado inicial para outro e depois elimine o desejado!"]

  let i18nAlertUnexistentState () = 
    i18n ["The indicated state does not exist!"; "O estado indicado não existe!"]

  (* let i18nAlertInitialFirst () = 
    i18n ["It is necessary to create an initial state first"; 
    "É necessário criar primeiro um estado inicial"] *)

  let i18nAlertTheTransition () = 
    i18n ["The transition "; "A transição "]

  let i18nAlertAlreadyExists () = 
    i18n [" already exists!"; " já existe!"]

  let i18nAlertDoNotExists () = 
    i18n [" doesn't exists!"; " não existe!"]

  let i18nAlertStartState () = 
    i18n ["The starting state does not exist!"; "O estado de partida não existe!"]

  let i18nAlertArrivalState () = 
    i18n ["The state of arrival does not exist!"; "O estado de chegada não existe!"]

  let i18nAlertAlreadyFinal () = 
    i18n ["The state is already final"; "O estado já é final"]

  let i18nAlertWorkingWithAutomata () = 
    i18n ["You can't add state because you are not working with an automaton"; 
    "Não pode adicionar estado porque não está a trabalhar com um autómato"]

  let i18nAlertDeterministic () = 
    i18n ["The automaton is already deterministic"; 
    "O Autómato já é determinista"]

  let i18nAlertClean () = 
    i18n ["The automaton has no states to clean, there are no useless states!"; 
    "O Autómato não tem estados para limpar, não existem estados inúteis!"]

  let i18nAlertRegex () = 
    i18n ["You are already working with a regular expression"; 
    "Já está a trabalhar com uma expressão regular"]

  let i18nAlertAutomaton () = 
    i18n ["You are already working with a finite automaton"; 
    "Já está a trabalhar com um autómato finito"]

  let i18nAlertExists () = 
    i18n ["The state already exists"; "O estado já existe"]

  (* let i18nAlertAddStateTransitions () = 
    i18n ["Add states and transitions in the text box"; 
    "Adicione os estados e transições na caixa de texto"] *)

  (*  let defineAlertFormat lang =
      match lang with 
      "" -> ""
        | "en" -> "The format of a transition is: State Transition State"
        | "pt" -> "O formato de uma transição é: Estado Transição Estado" *)

   (* let defineAlertName lang =
      match lang with 
      "" -> ""
        | "en" -> "You must name the state in the text box"
        | "pt" -> "Tem de dar um nome ao estado na caixa de texto" *)

  let i18nAlertNoTransitions () = 
    i18n ["There is no transition with the symbol given!"; 
    "Não há transições com o simbolo indicado!"]

  let i18nAlertNoMoreStates () = 
    i18n ["The word is over. There are no more states to follow."; 
    "A palavra terminou. Não existem mais estados seguintes."]

  let i18nAlertArrivedInitial () = 
    i18n ["You are in the initial state. It is not possible to go backwards from this point"; 
    "Não é possível andar para trás do estado inicial"]

  (** ---------------- Feedback ----------------- **)
  
  let i18nFeedbackTitle () = 
    i18n ["Feedback"; "Feedback"]

  let i18nFeedbackText () = 
    i18n ["In order to create an increasingly better page, we appreciate any kind of feedback."; 
    "De forma a criarmos uma página cada vez melhor agradecemos qualquer tipo de feedback."]

  let i18nFeedbackText2 () = 
    i18n ["If you have any questions or want to give an opinion, please send an email to "; 
    "Se tiver alguma dúvida ou queira dar opinião, envie, por favor, um email para "]

  let i18nFeedbackThankYou () = 
    i18n ["Thank You!"; "Obrigada!"]

  (** ---------------- Sobre ----------------- **)
  
  let i18nAboutTitle () = 
    i18n ["About"; "Sobre"]

  let i18nAboutSubtitle () = 
    i18n ["About OFLAT"; "Sobre OFLAT"]

  let i18nAboutSubtitle2 () = 
    i18n ["Instructions"; "Instruções"]

  let i18nAboutText1 () = 
    i18n ["This tool is being developed at "; "Esta ferramenta está a ser desenvolvida na "]

  let i18nAboutText2 () = 
    i18n [" (at the Computer Science Department of FCT-UNL) by the projects "; 
    " (no Departamento de Informática da FCT- UNL) pelo projecto "]

  let i18nAboutText16 () = 
    i18n [" and "; " e "]

  let i18nAboutText17 () = 
    i18n [" LEAFs"; " LEAFs"]

  let i18nAboutText3 () = 
    i18n [" and co-financed by "; " e co-financiado pela "]

  let i18nAboutText4 () = 
    i18n ["It is being developed in OCaml through the Ocsigen framework, the source code being available in "; 
    "Está a ser desenvolvido em OCaml através do framework Ocsigen, o código fonte está disponível no "]

  let i18nAboutText5 () = 
    i18n ["At this moment it is possible to work with finite automata, regular expressions and perform exercises."; 
    "Neste momento é possível trabalhar com autómatos finitos, expressões regulares e realizar exercícios."]

  let i18nAboutText6 () = 
    i18n ["To import a file it must be in txt or JSON. The format of an automaton is:"; 
    "Para se importar um ficheiro este deve estar em txt ou JSON. O formato de um autómato é:"]

  let i18nAboutText7 () = 
    i18n ["
    {
      kind: finite automaton,
      description: description of the automaton,
      name: name of the automaton,
      alphabet: [list of elements],
      states: [list of states],
      initialState: an initial state,
      transitions: [List of transitions in the format [departure status, alphabet element, arrival status]],
      acceptStates: [list of states]
    } " ; 
    "
                {
                  kind: finite automaton,
                  description: descrição do autómato,
                  name: nome do autómato,
                  alphabet: [lista de elementos],
                  states: [lista de estados],
                  initialState: um estado inicial,
                  transitions: [Lista de transições com formato [estado de partida, elemento do alfabeto, estado de chegada]],
                  acceptStates: [lista de estados]
                } " ]

  let i18nAboutText8 () = 
    i18n ["The format of a regular expression is:"; 
    "O formato de uma expressão regular é:"]

  let i18nAboutText9 () = 
    i18n ["
    {
      kind: regular expression,
      description: description of the regular expression,
      name: name of the regular expression,
      re: regular expression
    } "   ; 
    "
              {
                kind: regular expression,
                description: descrição da expressão regular,
                name: nome da expressão regular,
                re: expressão regular
              } " ]

  let i18nAboutText10 () = 
    i18n ["The format of an exercise is:"; 
    "O formato de um exercício é:"]

  let i18nAboutText11 () = 
    i18n ["
    {
      kind: enumeration,
      description: description of the automaton,
      name: exercise name,
      problem: exercise presented to the student,
      inside: [list of words to be accepted],
      outside: [list of words that should not be accepted]
    } "; 
    "
              {
                kind: enumeration,
                description: descrição do autómato,
                name: nome do exercício,
                problem: exercício apresentado ao aluno,
                inside: [lista de palavras que devem ser aceites],
                outside: [lista de palavras que não devem ser aceites]
              } "]

  let i18nAboutText12 () = 
    i18n ["All elements on the right side of the colon must be enclosed in quotation marks."; 
    "Todos os elementos do lado direito dos dois pontos devem ser colocados entre aspas."]

  let i18nAboutText13 () = 
    i18n ["It is also possible to load predefined examples from the server."; 
    "É possivel também carregar exemplos pré-definidos do servidor."]

  let i18nAboutText14 () = 
    i18n ["The regular expression can also be created by typing it in the text box and the automata can be created step by step using the State and Transition select boxes. To create or edit a state it is necessary to indicate its name in the text box and to create or edit a transition put in the text box start status, alphabet element, arrival status (example: A a B). "; 
    "A expressão regular pode também ser criada escrevendo a mesma na caixa de texto e os autómatos pode ser criados passo a passo usando as caixas de seleção Estado e Transição. Para se criar ou editar um estado é necessário indicar o nome do mesmo na caixa de texto e para se criar ou editar uma transição coloca-se na caixa de texto estado de partida, elemento do alfabeto, estado de chegada (exemplo: A a B)."]
  
  let i18nAboutText15 () = 
    i18n ["In the automata the epsilon transition is represented by ~."; 
    "Nos autómatos a transição épsilon é representada por ~."]

  (** ---------------- ToolTips ----------------- **)

  let i18nTooltipDefine () = 
    i18n ["Allows to create a regular expression by inputting the corresponding string"; 
    "Permite criar uma expressão regular através da colocação do texto que a define"]

  let i18nTooltipStartGraph () = 
    i18n ["Allows to start a new automaton to create it step-by-step"; 
    "Permite começar um novo autómato de forma a criá-lo passo-a-passo"]

  let i18nTooltipFitGraph () = 
    i18n ["Fits the automata or tree to the box"; 
    "Ajusta o automato ou árvore à caixa"]

  let i18nTooltipGenerate () = 
    i18n ["Gives a list of words, of size smaller or equal a given size, accepted by the automaton"; 
    "Dá uma lista de palavras aceites, até um determinado tamanho dado, pelo autómato"]

  let i18nTooltipComplete () = 
    i18n ["Shows, with an animation, how the automaton accepts or rejects a given word; or shows, with a tree, the acceptance process of a regular expression; the input is asked through a box on the screen"; 
    "Mostra-se, com uma animação, como o autómato aceita ou rejeita uma dada palavra; ou mostra, com uma árvore, o processo de aceitação de uma expressão regular; a palavra é solicitada através de uma caixa no ecrã"]

  let i18nTooltipStep () = 
    i18n ["Allows the user to see the acceptance process step-by-step; the input is asked through a box on the screen"; 
    "Permite que o utilizador veja o processo de aceitação passo a passo; a palavra é solicitada através de uma caixa no ecrã"]

  let i18nTooltipClear () = 
    i18n ["Removes all colors of the automaton"; 
    "Limpa as cores do autómato"]

  let i18nTooltipConvert () = 
    i18n ["In a new box converts the automaton in a regular expression or a regular expression in an automaton"; 
    "Numa nova caixa converte um autómato em expressão regular e uma expressão regular num autómato"]

  let i18nTooltipFile () = 
    i18n ["Allows the user to import a file from filesystem. Allowed formats txt or JSON"; 
    "Permite ao utilizador importar um ficheiro do sistema de ficheiros. Formatos permitidos txt ou JSON"]

  let i18nTooltipAbout () = 
    i18n ["More about the page and some instructions"; 
    "Mais sobre a página e algumas instruções"]

  let i18nTooltipFeedback () = 
    i18n ["Information page if you want to give feedback"; 
    "Página sobre como dar feedback"]

  let i18nTooltipLang () = 
    i18n ["The user can choose the language of the page"; 
    "Permite ao utilizador escolher o idioma da página"]

  let i18nTooltipCloseLeft () = 
    i18n ["If there is a second figure on the screen, closes the left and keeps the right one; otherwise cleans the screen"; 
    "Se existir uma segunda figura no ecrã, fecha a da esquerda e mantém a da direita; senão limpa tudo"]

  let i18nTooltipCloseRight () = 
    i18n ["Closes the right box on the screen"; 
    "Fecha a caixa direita"]

  let i18nTooltipDirection () = 
    i18n ["If the tree is horizontal becomes vertical and vice-versa"; 
    "Se a árvore é horizontal torna-se vertical e vice-versa"]

  let i18nTooltipVerify () = 
    i18n ["Verifies if the answer is correct or not, and if it is not, says where it fails"; 
    "Verifica se a resposta está correcta ou errada; se estiver errada diz onde falha"]

  let i18nTooltipClean () = 
    i18n ["Creates a new automaton removing all useless states"; 
    "Cria um novo autómato removendo os estados inúteis"]

  let i18nTooltipDeterministic () = 
    i18n ["Creates on a new box a deterministic version of the automaton"; 
    "Cria numa nova caixa uma versão determinística do autómato"]

  let i18nTooltipMinimize () = 
    i18n ["Creates on a new box a minimized version of the automaton"; 
    "Cria numa nova caixa uma versão minimizada do autómato"]

  let i18nTooltipProductive () = 
    i18n ["Paints all the productive states of the automaton"; 
    "Pinta todos os estados produtivos do autómato"]

  let i18nTooltipAccessible () = 
    i18n ["Paints all the accessible states of the automaton"; 
    "Pinta todos os estados acessíveis do autómato"]

  let i18nTooltipUseful () = 
    i18n ["Paints all the useful states of the automaton"; 
    "Pinta todos os estados úteis do autómato"]

  let i18nTooltipSpecification () = 
    i18n ["Show the specification of the automaton in a new box"; 
    "Mostra a especificação do autómato numa nova caixa"]
    
      (** ---------------- Antigos (fora de uso) ----------------- 

    let defineInputTitle lang =
      match lang with 
      "" -> ""
        | "en" -> "Input"
        | "pt" -> "Input"

    let defineSelectState lang =
      match lang with 
      "" -> ""
        | "en" -> "State"
        | "pt" -> "Estado"

    let defineSelectAdd lang =
      match lang with 
      "" -> ""
        | "en" -> "Add"
        | "pt" -> "Adicionar"

    let defineSelectInitial lang =
      match lang with 
      "" -> ""
        | "en" -> "Initial"
        | "pt" -> "Inicial"
    
    let defineSelectFinal lang =
      match lang with 
      "" -> ""
        | "en" -> "Final"
        | "pt" -> "Final"

    let defineSelectErase lang =
      match lang with 
      "" -> ""
        | "en" -> "Erase"
        | "pt" -> "Apagar"

    let defineSelectTransition lang =
      match lang with 
      "" -> ""
        | "en" -> "Transition"
        | "pt" -> "Transição"

    **)
 
  end
