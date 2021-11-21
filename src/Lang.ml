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
      ["en"; "pt"; "fr"]
    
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
    i18n ["OFLAT"; "OFLAT"; "OFLAT"]

  let i18nVersion () = 
    i18n ["Version 1.3"; "Versão 1.3"; "Version 1.3"]

  let i18nDefine () = 
    i18n ["Define regular expression"; "Definir expressão regular"; "Définir une expression régulière"]

  let i18nStartGraph () = 
    i18n ["New automaton"; "Novo autómato"; "Nouvel automate"]

  let i18nFitGraph () = 
    i18n ["Fit automaton to box"; "Ajustar autómato à caixa"; "Ajuster l'automate à la boîte"]

(** ---------------- Barra lateral segundo bloco ----------------- **)
  let i18nGenerate () = 
    i18n ["Generate words with size X"; "Gerar palavras de tamanho X"; "Générer des mots de taille X"]
  
  let i18nTesting () = 
    i18n ["Test word"; "Testar palavra"; "Mot de test"]

  let i18nStep () = 
    i18n ["Step-by-step word acceptance"; "Aceitação passo-a-passo da palavra"; "Acceptation des mots étape par étape"]

  let i18nStart () = 
    i18n ["Start"; "Início"; "Début"]

  let i18nClearAuto () = 
    i18n ["Clean Automaton"; "Limpar Autómato"; "Nettoyer l'automate"]

(** ---------------- Barra lateral terceiro bloco ----------------- **)
  let i18nSelectConv () = 
    i18n ["Convert to"; "Converter em"; "Convertir en"]

  let i18nSelectRegex () = 
    i18n ["Regular Expression"; "Expressão Regular"; "Expression régulière"]

  let i18nSelectAutomaton () = 
    i18n ["Automaton"; "Autómato"; "Automate"]

(** ---------------- Barra lateral quarto bloco ----------------- **)
  
let i18nImportTitle () = 
  i18n ["Import example:"; "Importar exemplo:"; "Exemple d'importation:"]

let i18nServer () = 
  i18n ["Pre-defined examples"; "Exemplos pré-definidos"; "Exemples prédéfinis"] 

(** ---------------- Barra lateral quinto bloco ----------------- **)

let i18nSelectedL () = 
  i18n ["Language"; "Língua"; "Langue"]

let i18nSelectPT () = 
  i18n ["Portuguese"; "Português"; "Portugais"]

let i18nSelectEN () = 
  i18n ["English"; "Inglês"; "Anglaise"]

let i18nSelectFR () = 
  i18n ["French"; "Francês"; "Français"]

let i18nAbout () = 
  i18n ["About"; "Sobre"; "À propos"]

let i18nFeedback () = 
  i18n ["Feedback"; "Feedback"; "Feedback"]

(** ---------------- Barra de topo ----------------- **)

let i18nMainTitle1 () = 
  i18n ["Animated Automata"; "Autómatos Animados"; "Automates animés"]

let i18nMainTitle2 () = 
  i18n ["Regular Expressions"; "Expressões Regulares"; "Expressions régulières"]

let i18nMainTitle3 () = 
  i18n ["Exercises"; "Exercícios"; "Des exercices"]

(** ---------------- Footer ----------------- **)

let i18nDeveloped () = 
  i18n ["Developed in "; "Desenvolvido em "; "Développé en"]

let i18nNovaLincs () = 
    i18n ["NOVA-LINCS"; "NOVA-LINCS"; "NOVA-LINCS"]

let i18nProject () = 
  i18n [" by the projects "; " pelos projectos "; "par les projets"]

let i18nFactor () = 
  i18n ["Factor"; "Factor"; "Factor"] 

let i18nAnd () = 
  i18n [" and "; " e "; " et "]
  
let i18nLeafs () = 
  i18n [" LEAFs"; " LEAFs"; " LEAFs"]

let i18nFinancing () = 
  i18n [" / Co-financed by "; " / Cofinanciado por "; "/ Cofinancé par"]

let i18nFooter () = 
  i18n ["Tezos Foundation"; "Fundação Tezos"; "Fondation Tezos"]
  
let i18nFooter1 () = 
  i18n ["INRIA Foundation"; "Fundação INRIA"; "INRIA Foundation"]

(** ---------------- Automatos ----------------- **)

let i18nFormatting () = 
  i18n ["See automaton specification"; "Ver especificação do Autómato"; "Voir la spécification de l'automate"]

let i18nClean () = 
  i18n ["Clean"; "Limpar"; "Nettoyer"]

let i18nDeterministic () = 
  i18n ["Make deterministic"; "Tornar determinista"; "Rendre déterministe"]

let i18nMinimize () = 
  i18n ["Minimize automaton"; "Minimizar autómato"; "Minimiser l'automate"]

let i18nProductive () = 
  i18n ["Productive states"; "Estados produtivos"; "États productifs"]

let i18nAccessible () = 
  i18n ["Accessible states"; "Estados acessiveis"; "États accessibles"]

let i18nUseful () = 
  i18n ["Useful states"; "Estados úteis"; "États utiles"]

(* let i18nInfoBox () = 
  i18n ["Data about the Automaton"; "Dados sobre o Autómato"] *) 

let i18nIsDeterministic () = 
  i18n ["The automaton is deterministic. "; "O autómato é determinista. "; "L'automate est déterministe. "]

let i18nNotDeterministic () = 
  i18n ["The Automaton is not deterministic. "; "O Autómato não é determinista. "; "L'automate n'est pas déterministe. "]

let i18nIsMinimal () = 
  i18n ["The Automaton is minimal. "; "O Autómato é mínimo. "; "L'automate est minimal. "]

let i18nNotMinimal () = 
  i18n ["The automaton is not minimal. "; "O autómato não é mínimo. "; "L'automate n'est pas minimal. "]

let i18nNotUseless () = 
  i18n ["The automaton has no useless states. "; "O autómato não tem estados inúteis. "; "L'automate n'a pas d'états inutiles. "]

let i18nHas () = 
  i18n ["The automaton has "; "O autómato tem "; "L'automate a "]

let i18nUselessStates () = 
  i18n [" useless states. "; " estados inúteis. "; " etats inutiles. "] 

let i18nNumberStates () = 
    i18n ["Number of states: "; "Número de Estados: "; "Nombre d'états: "] 

let i18nNumberTransitions () = 
  i18n ["Number of transitions: "; "Número de Transições: "; "Nombre de transitions: "]

(** ---------------- Regular Expressions ----------------- **)

let i18nDirection () = 
  i18n ["Change tree direction"; "Mudar direção da árvore"; "Changer la direction de l'arbre"]

(** ---------------- Exercises ----------------- **)

let i18nVerify () = 
  i18n ["Verify"; "Verificar"; "Vérifier"]

let i18nNonAccepted () = 
  i18n ["Words to reject: "; "Palavras para rejeitar: "; "Mots à accepter: "]

let i18nAcceptedWords () = 
  i18n ["Words to accept: "; "Palavras para aceitar: "; "Des mots qui devraient être acceptés: "]

let i18nProblem () = 
  i18n ["Problem: "; "Problema: "; "Problème: "] 

let i18nEnumTitle () = 
  i18n ["Exercise"; "Exercício"; "Exercice"] 

let i18nRight () = 
  i18n ["Correct answer"; "Resposta correcta"; "Bonne réponse"]

let i18nWrong () = 
  i18n ["Wrong answer"; "Resposta errada"; "Mauvaise réponse"]

(** ---------------- Palavras Geradas ----------------- **)

let i18nGenerateWords () = 
  i18n ["Generated Words:"; "Palavras Geradas:"; "Mots générés:"]

(** ---------------- Accept das Expressões Regulares ----------------- **)

let i18nWordAccepted () = 
  i18n ["The word is accepted"; "A palavra é aceite"; "Le mot est accepté"]

let i18nWordNotAccepted () = 
  i18n ["The word is not accepted"; "A palavra não é aceite"; "Le mot n'est pas accept"] 

let i18nExists () = 
  i18n ["There are "; "Existem "; "Il y a "] 

let i18nGoodDerivations () = 
  i18n [" successful derivations: "; " derivações bem sucedidas: "; " dérivations réussies: "]

let i18nBadDerivations () = 
  i18n [" failed derivations: "; " derivações falhadas: "; " dérivations qui ont échoué: "]

let i18nBy () = 
  i18n [" by "; " por "; " par "]

let i18nNext () = 
  i18n ["Next"; "Próxima"; "Suivante"]

let i18nPrevious () = 
  i18n ["Previous"; "Anterior"; "Précédente"]

(** ---------------- Alertas ----------------- **)

let i18nAlertMinimum () = 
  i18n ["The automaton is already minimal"; "O Autómato já é mínimo"; "L'automate est déjà minimal"]

let i18nAlertNeedsDeterministic () = 
  i18n ["The Automaton must be deterministic in order to be minimized"; 
  "O Autómato tem de ser determinista para poder ser minimizado";
  "L'automate doit être déterministe pour être minimisé"]

let i18nAlertDelete () = 
  i18n ["It is not possible to delete the initial state, change the initial state to another one and then delete the desired one!"; 
  "Não é possível eliminar estado inicial, troque o estado inicial para outro e depois elimine o desejado!";
  "Il n'est pas possible d'éliminer l'état initial, changer l'état initial en un autre et puis supprimez l'état souhaité"] 

let i18nAlertUnexistentState () = 
  i18n ["The indicated state does not exist!"; "O estado indicado não existe!"; "L'état indiqué n'existe pas!"]

(* let i18nAlertInitialFirst () = 
  i18n ["It is necessary to create an initial state first"; 
  "É necessário criar primeiro um estado inicial"] *)

let i18nAlertTheTransition () = 
  i18n ["The transition "; "A transição "; "La transition "]

let i18nAlertAlreadyExists () = 
  i18n [" already exists!"; " já existe!"; " existe déjà!"] 

let i18nAlertDoNotExists () = 
  i18n [" doesn't exists!"; " não existe!"; " n'existe pas!"] 

let i18nAlertStartState () = 
  i18n ["The starting state does not exist!"; "O estado de partida não existe!"; "L'état de départ n'existe pas!"]

let i18nAlertArrivalState () = 
  i18n ["The state of arrival does not exist!"; "O estado de chegada não existe!"; "L'état d'arrivée n'existe pas!"]

let i18nAlertAlreadyFinal () = 
  i18n ["The state is already final"; "O estado já é final"; "L'état est déjà définitif"]

let i18nAlertNonFinal () = 
    i18n ["The state is not final"; "O estado não é final"; "L'état n'est pas définitif"]

let i18nAlertWorkingWithAutomata () = 
  i18n ["You can't add state because you are not working with an automaton"; 
  "Não pode adicionar estado porque não está a trabalhar com um autómato";
  "Vous ne pouvez pas ajouter d'état parce que vous ne travaillez pas avec un automate"]

let i18nAlertDeterministic () = 
  i18n ["The automaton is already deterministic"; 
  "O Autómato já é determinista";
  "L'automate est déjà déterministe"]

let i18nAlertClean () = 
  i18n ["The automaton has no states to clean, there are no useless states!"; 
  "O Autómato não tem estados para limpar, não existem estados inúteis!";
  "L'automate n'a pas d'états à nettoyer, il n'y a pas d'états inutiles!"]

let i18nAlertRegex () = 
  i18n ["You are already working with a regular expression"; 
  "Já está a trabalhar com uma expressão regular";
  "Vous travaillez déjà avec une expression régulière"]

let i18nAlertAutomaton () = 
  i18n ["You are already working with a finite automaton"; 
  "Já está a trabalhar com um autómato finito";
  "Vous travaillez déjà avec un automate fini"]

let i18nAlertExists () = 
  i18n ["The state already exists"; "O estado já existe"; "L'état existe déjà"]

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
  "Não há transições com o símbolo indicado!";
  "Il n'y a pas de transition avec le symbole donné!"]

let i18nAlertNoMoreStates () = 
  i18n ["The word is over. There are no more states to follow."; 
  "A palavra terminou. Não existem mais estados seguintes.";
  "Nous sommes en fin de mot. Il n'y a plus d'état à suivre."]

let i18nAlertArrivedInitial () = 
  i18n ["You are in the initial state. It is not possible to go backwards from this point"; 
  "Não é possível andar para trás do estado inicial";
  "Vous êtes dans l'état initial. Il n'est pas possible de revenir en arrière à partir de ce point"]

(** ---------------- Feedback ----------------- **)

let i18nFeedbackTitle () = 
  i18n ["Feedback"; "Feedback"; "Feedback"]

let i18nFeedbackText () = 
  i18n ["In order to create an increasingly better page, we appreciate any kind of feedback."; 
  "De forma a criarmos uma página cada vez melhor agradecemos qualquer tipo de feedback.";
  "Afin d'améliorer constamment la page, nous apprécions tout commentaire constructif."]

let i18nFeedbackText2 () = 
  i18n ["If you have any questions or want to give an opinion, please send an email to "; 
  "Se tiver alguma dúvida ou queira dar opinião, envie, por favor, um email para ";
  "Si vous avez des questions ou souhaitez donner votre opinion, veuillez nous envoyer un e-mail à "]

let i18nFeedbackThankYou () = 
  i18n ["Thank You!"; "Obrigada!"; "Merci!"]

(** ---------------- Sobre ----------------- **)

let i18nAboutTitle () = 
  i18n ["About"; "Sobre"; "À propos de"]

let i18nAboutSubtitle () = 
  i18n ["About OFLAT"; "Sobre OFLAT"; "À propos de OFLAT"]

let i18nAboutSubtitle2 () = 
  i18n ["Instructions"; "Instruções"; "Instructions"]

let i18nAboutText1 () = 
  i18n ["This tool is being developed at "; "Esta ferramenta está a ser desenvolvida na "; "Cet outil est en cours de développement au "]

let i18nAboutText2 () = 
  i18n [" (at the Computer Science Department of FCT-UNL) by the projects "; 
  " (no Departamento de Informática da FCT- UNL) pelo projecto ";
  " (au Département d'informatique du FCT-UNL) par les projets "]

let i18nAboutText16 () = 
  i18n [" and "; " e "; " et "]

let i18nAboutText17 () = 
  i18n [" LEAFs"; " LEAFs"; " LEAFs"]

let i18nAboutText3 () = 
  i18n [" and co-financed by "; " e co-financiado pela "; " et cofinancé par "]

let i18nAboutText4 () = 
  i18n ["It is being developed in OCaml through the Ocsigen framework, the source code being available in "; 
  "Está a ser desenvolvido em OCaml através do framework Ocsigen, o código fonte está disponível no ";
  "Développé en OCaml en utilisant le framework Ocsigen, le code source étant disponible à "]  

let i18nAboutText5 () =  
  i18n ["At this moment it is possible to work with finite automata, regular expressions and perform exercises."; 
  "Neste momento é possível trabalhar com autómatos finitos, expressões regulares e realizar exercícios.";
  "En ce moment, il est possible de travailler avec des automates finis, des expressions régulières et de résoudre des exercices."]

let i18nAboutText6 () = 
  i18n ["To import a file it must be in txt or JSON. The format of an automaton is:"; 
  "Para se importar um ficheiro este deve estar em txt ou JSON. O formato de um autómato é:";
  "Pour importer un fichier il doit être au format txt ou JSON. Le format d'un automate est:"]

let i18nAboutText7 () = 
  i18n ["
  {
    kind: finite automaton,
    description: description of the automaton,
    name: name of the automaton,
    alphabet: [list of elements],
    states: [list of states],
    initialState: an initial state,
    transitions: [List of transitions in the format [departure state, alphabet element, arrival state]],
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
              } ";
              "
              {
                kind: finite automaton,
                description: description de l'automate,
                name: nom de l'automate,
                alphabet: [liste des éléments],
                states: [liste des états],
                initialState: un état initial,
                transitions: [Liste des transitions au format [état de départ, élément de l'alphabet, état d'arrivée]],
                acceptStates: [liste des états]
              } "]

let i18nAboutText8 () = 
  i18n ["The format of a regular expression is:"; 
  "O formato de uma expressão regular é:";
  "Le format d'une expression régulière est:"]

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
            } ";
            "
  {
    kind: regular expression,
    description: description de l'expression régulière,
    name: nom de l'expression régulière,
    re: expression régulière
  } " ]

let i18nAboutText10 () = 
  i18n ["The format of an exercise is:"; 
  "O formato de um exercício é:";
  "Le format d'un exercice est:"]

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
            } ";
            "
  {
    kind: enumeration,
    description: description de l'automate,
    name: nom de l'exercice,
    problem: exercice présenté à l'élève,
    inside: [liste de mots à accepter],
    outside: [liste de mots qui ne devraient pas être acceptés]
  } "]

let i18nAboutText12 () = 
  i18n ["All elements on the right side of the colon must be enclosed in quotation marks."; 
  "Todos os elementos do lado direito dos dois pontos devem ser colocados entre aspas.";
  "Tous les éléments du côté droit des deux points doivent être placés entre guillemets."]

let i18nAboutText13 () = 
  i18n ["It is also possible to load predefined examples from the server."; 
  "É possivel também carregar exemplos pré-definidos do servidor.";
  "Il est également possible de charger des exemples prédéfinis à partir du serveur."]

let i18nAboutText14 () = 
  i18n ["The regular expression can also be created by typing it in the text box and the automata can be created step by step using the State and Transition select boxes. To create or edit a state it is necessary to indicate its name in the text box and to create or edit a transition put in the text box start status, alphabet element, arrival status (example: A a B). "; 
  "A expressão regular pode também ser criada escrevendo a mesma na caixa de texto e os autómatos pode ser criados passo a passo usando as caixas de seleção Estado e Transição. Para se criar ou editar um estado é necessário indicar o nome do mesmo na caixa de texto e para se criar ou editar uma transição coloca-se na caixa de texto estado de partida, elemento do alfabeto, estado de chegada (exemplo: A a B).";
  "L'expression régulière peut également être créée en tapant dans la zone de texte et les automates peuvent être créés étape par étape à l'aide des boîtes de sélection État et Transition. Pour créer ou modifier un état, il est nécessaire d'indiquer son nom dans la zone de texte et pour créer ou modifier une transition mise dans la zone de texte état de départ, élément alphabet, état d'arrivée (exemple: A a B). "]

let i18nAboutText15 () = 
  i18n ["In the automata the epsilon transition is represented by ~."; 
  "Nos autómatos a transição épsilon é representada por ~.";
  "Dans les automates, la transition epsilon est représentée par ~."]

(** ---------------- ToolTips ----------------- **)

let i18nTooltipDefine () = 
  i18n ["Allows to create a regular expression by inputting the corresponding string"; 
  "Permite criar uma expressão regular através da colocação do texto que a define";
  "Permet de créer une expression régulière en saisissant la chaîne correspondante"]

let i18nTooltipStartGraph () = 
  i18n ["Allows to start a new automaton to create it step-by-step"; 
  "Permite começar um novo autómato de forma a criá-lo passo-a-passo";
  "Permet de démarrer un nouvel automate pour le créer pas à pas"]

let i18nTooltipFitGraph () = 
  i18n ["Fits the automata or tree to the box"; 
  "Ajusta o automato ou árvore à caixa";
  "Adapte l'automate ou l'arbre à la boîte"]

let i18nTooltipGenerate () = 
  i18n ["Gives a list of words, of size smaller or equal a given size, accepted by the automaton"; 
  "Dá uma lista de palavras aceites, até um determinado tamanho dado pelo autómato";
  "Donne une liste de mots, de taille inférieure ou égale à une taille donnée, acceptés par l'automate"]

let i18nTooltipComplete () = 
  i18n ["Shows, with an animation, how the automaton accepts or rejects a given word; or shows, with a tree, the acceptance process of a regular expression; the input is asked through a box on the screen"; 
  "Mostra-se, com uma animação, como o autómato aceita ou rejeita uma dada palavra; ou mostra, com uma árvore, o processo de aceitação de uma expressão regular; a palavra é solicitada através de uma caixa no ecrã";
  "Montre, avec une animation, comment l'automate accepte ou rejette un mot donné; ou montre, avec un arbre, le processus d'acceptation d'une expression régulière; la saisie est demandée par une boîte à l'écran"]

let i18nTooltipStep () = 
  i18n ["Allows the user to see the acceptance process step-by-step; the input is asked through a box on the screen"; 
  "Permite que o utilizador veja o processo de aceitação passo a passo; a palavra é solicitada através de uma caixa no ecrã";
  "Permet à l'utilisateur de voir le processus d'acceptation pas à pas; la saisie est demandée par une boîte à l'écran"]

let i18nTooltipClear () = 
  i18n ["Removes all colors of the automaton"; 
  "Limpa as cores do autómato";
  "Supprime toutes les couleurs de l'automate"]

let i18nTooltipConvert () = 
  i18n ["In a new box converts the automaton in a regular expression or a regular expression in an automaton"; 
  "Numa nova caixa converte um autómato em expressão regular e uma expressão regular num autómato";
  "Dans une nouvelle boîte, il convertit l'automate en une expression régulière et une expression régulière en un automate"]

let i18nTooltipFile () = 
  i18n ["Allows the user to import a file from filesystem. Allowed formats txt or JSON"; 
  "Permite ao utilizador importar um ficheiro do sistema de ficheiros. Formatos permitidos txt ou JSON";
  "Permet à l'utilisateur d'importer un fichier à partir du système de fichiers. Formats autorisés txt ou JSON"]

let i18nTooltipAbout () = 
  i18n ["More about the page and some instructions"; 
  "Mais sobre a página e algumas instruções";
  "Pour en savoir plus sur la page et quelques instructions"]

let i18nTooltipFeedback () = 
  i18n ["Information page if you want to give feedback"; 
  "Página sobre como dar feedback";
  "Page d'informations si vous souhaitez donner votre avis"]

let i18nTooltipLang () = 
  i18n ["The user can choose the language of the page"; 
  "Permite ao utilizador escolher o idioma da página";
  "L'utilisateur peut choisir la langue de la page"]

let i18nTooltipCloseLeft () = 
  i18n ["If there is a second figure on the screen, closes the left and keeps the right one; otherwise cleans the screen"; 
  "Se existir uma segunda figura no ecrã, fecha a da esquerda e mantém a da direita; senão limpa tudo";
  "S'il y a une deuxième figure sur l'écran, fermez celle de gauche et gardez cellede droite; sinon nettoie l'écran"]

let i18nTooltipCloseRight () = 
  i18n ["Closes the right box on the screen"; 
  "Fecha a caixa direita";
  "Ferme la boîte de droite sur l'écran"]

let i18nTooltipDirection () = 
  i18n ["If the tree is horizontal becomes vertical and vice-versa"; 
  "Se a árvore é horizontal torna-se vertical e vice-versa";
  "Si l'arbre est horizontal devient vertical et vice-versa"]

let i18nTooltipVerify () = 
  i18n ["Verifies if the answer is correct or not, and if it is not, says where it fails"; 
  "Verifica se a resposta está correcta ou errada; se estiver errada diz onde falha";
  "Vérifie si la réponse est correcte ou fausse, si c'est faux, il dit où il échoue"]

let i18nTooltipClean () = 
  i18n ["Creates a new automaton removing all useless states"; 
  "Cria um novo autómato removendo os estados inúteis";
  "Crée un nouvel automate supprimant tous les états inutiles"]

let i18nTooltipDeterministic () = 
  i18n ["Creates on a new box a deterministic version of the automaton"; 
  "Cria numa nova caixa uma versão determinística do autómato";
  "Crée sur une nouvelle boîte une version déterministe de l'automate"]

let i18nTooltipMinimize () = 
  i18n ["Creates on a new box a minimized version of the automaton"; 
  "Cria numa nova caixa uma versão minimizada do autómato";
  "Crée sur une nouvelle boîte une version minimisée de l'automate"]

let i18nTooltipProductive () = 
  i18n ["Paints all the productive states of the automaton"; 
  "Pinta todos os estados produtivos do autómato";
  "Peint tous les états productifs de l'automate"]

let i18nTooltipAccessible () = 
  i18n ["Paints all the accessible states of the automaton"; 
  "Pinta todos os estados acessíveis do autómato";
  "Peint tous les états accessibles de l'automate"]

let i18nTooltipUseful () = 
  i18n ["Paints all the useful states of the automaton"; 
  "Pinta todos os estados úteis do autómato";
  "Peint tous les états utiles de l'automate"]

let i18nTooltipSpecification () = 
  i18n ["Show the specification of the automaton in a new box"; 
  "Mostra a especificação do autómato numa nova caixa";
  "Afficher la spécification de l'automate dans une nouvelle boîte"]

let i18nPropertyTrue () =
  i18n ["Does not require any property.";
  "Não requer nenhuma propriedade";
  "Ne nécessite aucune propriété."]

let i18nPropertyFiniteAutomaton () =
  i18n ["The solution must be a finite automaton";
  "A solução deve ser um autómato finito";
  "La solution doit être un automate fini"]

let i18nPropertyRegularExpression () =
  i18n ["The solution must be a regular expression";
  "A solução deve ser uma expressão regular";
  "La solution doit être une expression régulière"]

let i18nPropertyDeterministic () =
  i18n ["The automaton must be deterministic";
  "O autómato deve ser determinista";
  "L'automate doit être déterministe"]

let i18nPropertyMinimized () =
    i18n ["The automaton must be minimal";
    "O autómato deve ser mínimo";
    "L'automate doit être minimal"]

    let i18nProperties () =
      i18n ["Properties to satisfy:";
      "Propriedades para satisfazer:";
      "Propriétés à satisfaire:"]


let i18nPromptTextTestWord () =
  i18n ["Please enter the word to test";
  "Por favor indique a palavra para testar";
  "Veuillez saisir le mot à tester"]

 let i18nTextRegex () =
  i18n ["Please enter the regular expression";
  "Por favor indique a expressão regular";
  "Veuillez saisir l'expression régulière"]

  let i18nWhichTransition () =
    i18n ["Which of the symbols do you want to delete?";
    "Qual dos simbolos quer apagar?";
    "Lequel des symboles souhaitez-vous supprimer?"]

  let i18nTextMaximumSize () =
    i18n ["Please enter the maximum size for the words";
    "Por favor indique o tamanho máximo para as palavras";
    "Veuillez saisir la taille maximale des mots"]
  
  let i18nTextRemove () = 
      i18n["Remove"; "Remover";"Supprimer"]

  let i18nTextAdd () =
    i18n ["Add state";"Adicionar estado"; "Ajouter un état"]
      
  let i18nTextAddInitial () =
    i18n ["Add initial state"; "Adicionar estado inicial"; "Ajouter un état initial"]
      
  let i18nTextAddFinal () = 
    i18n ["Add final state"; "Adicionar estado final"; "Ajouter l'état final"]
      
  let i18nTextAddTransition () =
    i18n ["Add transition"; "Adicionar transição"; "Ajouter une transition"]
      
  let i18nTextTurnFinal () =
    i18n ["Make final"; "Tornar final"; "Rendre définitif"]
      
  let i18nTextRemoveFinal () =
     i18n ["Remove final"; "Remover final"; "Supprimer la finale"]
      
  let i18nTextTurnInitial () = 
     i18n ["Make initial"; "Tornar inicial"; "Faire initiale"]
      
  let i18nTextEnterState () =
    i18n ["Please enter the state name"; 
    "Por favor indique o nome do estado";
    "Veuillez saisir le nom de l'état"]
      
  let i18nTextEnterStartState () =
    i18n ["Please enter the start state";
    "Por favor indique o nome do estado de partida";
    "Veuillez saisir l'état de départ"]
      
  let i18nTextEnterTransition () =
    i18n ["Please enter the transition symbol";
    "Por favor indique o simbolo da transição";
    "Veuillez saisir le symbole de transition"]
      
  let i18nTextEnterEndState () =
    i18n ["Please enter the end state";
    "Por favor indique o estado de chegada";
    "Veuillez saisir l'état final"]
    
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
