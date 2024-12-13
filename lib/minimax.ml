open Apitype
open Player
open Iautils

module Minimax = struct
  (* miniMax est un algorithme d'IA en 1v1, il permet de maximiser son score tout en minimisant le score adverse en simulant la partie 
  actualMap : map actuelle (dans la simulation)
  maximize : le joueur actuellement simulé (bot = true, joueur adverse = false) nous permet de savoir si on doit maximiser ou minimiser les points
  score : le score du joueur actuel *)

  (* Fontions de DEBUG *)
  let rec print_list2 list =
    match list with
    |(a,b)::c -> 
      print_string "(";
      print_int a;
      print_string ",";
      print_int b;
      print_string ")";
      print_string ",";
      print_list2 c;
    |[] -> ()

  (* Fonction permettant d'afficher les listes de tubes pour débug *)
  let rec _print_list (l : (int*(int*int) List.t) List.t) = 
    match l with
    |(i, list)::suite -> 
      (
        print_string "(";
        print_int i;
        print_string ", ";
        print_list2 list;
        print_string ")";
        _print_list suite;
      )
    |[] -> print_string "\n"

  
  (* Règles heuristiques : permet d'aiguiller le bot vers un bon résultat *)

  (* unsafeBoxes renvoie un score de -3 pour chaque boîte non fermée offerte à l'adversaire (pour la gestion de score de prédiction de l'ia) *)
  let rec unsafeBoxes pipeList score =
    match pipeList with
    |[] -> score
    |(1, list)::next -> if List.length list = 1 then unsafeBoxes next (score - 2) else unsafeBoxes next score
    |_::next -> unsafeBoxes next score

  let rec unsafeBrokenCycle pipeList score =
    match pipeList with
    |[] -> score
    |(c, _)::next when c = 2 || c = 3 -> unsafeBrokenCycle next (score - 5)
    |_::next -> unsafeBrokenCycle next score

  let rec didNotTakeABrokenPipe pipeList score =
    match pipeList with
    |[] -> score
    |(1, list)::next -> didNotTakeABrokenPipe next (score - 2 * List.length list)
    |_::next -> didNotTakeABrokenPipe next score

  let rec noPipes pipeList score =
    match pipeList with
    |[] -> score
    |(0, list)::next -> noPipes next (score+List.length list)
    |_::next -> noPipes next score



  (* Fonctions d'évaluations de score *)

  let bestPlay list = 
    let rec aux l bestScorePlay = 
      match l with
      |[] -> bestScorePlay
      |(score, play)::next -> if score > fst bestScorePlay then aux next (score, play) else aux next bestScorePlay
    in aux list (min_int, (-1, -1, N))


  let getScore gamestate = 
    gamestate.score.(get_player_id gamestate.cur_player) + (* score du joueur *)
    unsafeBoxes (Iautils.findAllPipes gamestate) 0 + (* -3 pour toutes les cases données gratuitement *)
    unsafeBrokenCycle (Iautils.findAllPipes gamestate) 0 + (* -5 pour tous les cycles donnés gratuitement *)
    didNotTakeABrokenPipe (Iautils.findAllPipes gamestate) 0 + (* -10 pour toutes les cellules données en chaine *)
    noPipes (Iautils.findAllPipes gamestate) 0 (* valorise le fait qu'il n'y ait pas de pipes cassés *)

  let rec miniMaxAux (outcome : Apitype.outcome) (maximize : bool) (alpha : int) (beta : int) (tourRestant : int) : int = 
    match outcome with
    |Endgame playerOpt -> 
      (
        match playerOpt with
        |Some (_) -> if maximize then 1000 else -1000 (* maximize = true signifie que c'est notre ia qui joue, donc si on gagne on va valoriser le coup *)
        |None -> 0 (* si on atteint une égalité on va chercher à trouver une meilleure solution *)
      )
    |Next resultingGamestate -> 
      if tourRestant = 0 then getScore resultingGamestate 
      else
      ( 
        let possiblesMoves = Iautils.allPossibleMoves resultingGamestate in 
          if maximize then 
          (
            let rec alphaPruning (moves : Apitype.play List.t) (alpha : int) (bestScore:int) : int = 
              match moves with
              |[] -> bestScore
              |move::next -> 
              (
                let newGamestate = Gamestate.gameStateDeepCopy resultingGamestate in
                let old_player = newGamestate.cur_player in
                let newScore = miniMaxAux (Iautils.act old_player move newGamestate) 
                            (if old_player = newGamestate.cur_player then maximize else not maximize)
                            alpha beta (tourRestant-1)
                in
                let newBestScore = max newScore bestScore in
                let newAlpha = max newBestScore alpha in 
                (if beta <= alpha then newBestScore
                  else alphaPruning next newAlpha newBestScore)
              )
              in alphaPruning possiblesMoves alpha min_int
          )
          else
          (
            let rec betaPruning (moves : Apitype.play List.t) (beta : int) (worstScore:int) : int = 
              match moves with
              |[] -> worstScore
              |move::next -> 
              (
                let newGamestate = Gamestate.gameStateDeepCopy resultingGamestate in
                let old_player = newGamestate.cur_player in
                let newScore = miniMaxAux (Iautils.act old_player move newGamestate) 
                            (if old_player = newGamestate.cur_player then maximize else not maximize)
                            alpha beta (tourRestant-1)
                in
                let newWorstScore = min newScore worstScore in
                let newBeta = min newWorstScore beta in 
                (if beta <= alpha then newWorstScore
                  else betaPruning next newBeta newWorstScore)
              )
              in betaPruning possiblesMoves beta max_int
          )
      )

    |_ -> failwith "Coup interdit du bot minimax"

  let miniMax (gamestate : Apitype.game_state) = 
    let possibleMoves = Iautils.allPossibleMoves gamestate in
      let scoreMoves = List.map (fun move -> 
          let newGamestate = Gamestate.gameStateDeepCopy gamestate in 
          let old_player = newGamestate.cur_player in
          let taille = if newGamestate.map.width * newGamestate.map.height > 25 then 1 else 2 in
          let currentScore = miniMaxAux (Iautils.act old_player move newGamestate) (newGamestate.cur_player <> old_player) min_int max_int taille in
          (currentScore, move)
      ) possibleMoves
    in snd (bestPlay scoreMoves)


end
