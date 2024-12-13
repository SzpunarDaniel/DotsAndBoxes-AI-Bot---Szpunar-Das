open Apitype
open Map
open Utils
open Player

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

  (* allPossibleMoves renvoie tous les coups possibles à jouer.
    Pour ne pas vérifier deux fois le même mur, on ne vérifie que vers l'est et le sud pour toutes les cases.
    Sinon on vérifie le nord pour la première ligne et l'ouest pour la première colonne *)
  let allPossibleMoves (gamestate : Apitype.game_state) : Apitype.play List.t = 
    let map = gamestate.map in 
      let rec aux i j list = 
        if j >= map.width then !list else 
          let cell = get_cell i j map in
            if i = 0 then if not (get_wall_val cell N) then list := (i,j,N)::!list; (* Pour la première ligne on vérifie le nord *)
            if j = 0 then if not (get_wall_val cell O) then list := (i,j,O)::!list; (* pour la colonne on vérifie l'ouest *)
            if not (get_wall_val cell E) then list := (i,j,E)::!list; (* Et on vérifie tout le temps l'est et le sud *)
            if not (get_wall_val cell S) then list := (i,j,S)::!list;
            if i+1 < map.height then aux (i+1) j list else aux 0 (j+1) list (* Si la case de la ligne en dessous est disponible, on va vérifier cette case sinon on va dans la colonne suivante *)
      in aux 0 0 (ref [])



  (* update_score et act sont des fonctions reprises de game.ml pour éviter les dépendances cycliques
  pour l'IA elles permettent de faire une simulation de coups à l'avance *)
  let update_score (score : int array) (id : int) (v : int) = score.(id) <- score.(id) + v

  let act (p: player) (play : play) (gs: game_state) : outcome =
    if not (is_legal gs.map play) then Error (p, string_of_play play)
    else
      let id = get_player_id p in
      let completed_cells = apply_play gs.map play id in
      if completed_cells > 0 then (
        update_score gs.score id completed_cells;
        if is_full gs.map then Endgame (get_best_player gs)
        else Next gs)
      else
        Next { gs with cur_player = get_next_player gs.player_list gs.cur_player }

  
  (* allWalledSides renvoie une liste contenant tous les côtés d'une cellule ayant un mur *)
  let allWalledSides cell = 
    let list = ref [] in
      if (get_wall_val cell N) then list := N :: !list;
      if (get_wall_val cell S) then list := S :: !list;
      if (get_wall_val cell E) then list := E :: !list;
      if (get_wall_val cell O) then list := O :: !list;
    !list
  
  (* allUnwalledSides renvoie une liste contenant tous les côtés d'une cellule n'ayant pas de murs *)
  let allUnwalledSides cell = 
    let list = ref [] in
      if not (get_wall_val cell N) then list := N :: !list;
      if not (get_wall_val cell S) then list := S :: !list;
      if not (get_wall_val cell E) then list := E :: !list;
      if not (get_wall_val cell O) then list := O :: !list;
    !list
  
  (* Renvoie le côté opposé d'un côté donné *)
  let getOppositeSide side = 
    match side with
    |N -> S
    |S -> N
    |E -> O
    |O -> E

  (* Renvoie le déplacement à effectuer vers une case adjacente en fonction d'un côté donné *)
  let getMovement side = 
    match side with
    |N -> (-1, 0)
    |S -> (1, 0)
    |E -> (0, 1)
    |O -> (0, -1)

  (* Fonction appelée par findAllPipes, recherche un tube partant des coordonnées i j
  Si on trouve un tube, on donne ses informations dans (pipeType,list) qui sont chacun des références (pipeType est ref int, list est ref list)
  cela nous permet de les récupérer dans le fonction mère qui se charge de renvoyer une liste de tous les tubes dans la partie *)
  let rec findPipe gamestate (pipeType,list) i j oldSide = 
    (* !pipeType contient une valeur entre -1 et 3 qui indique le type de pipe qu'on a *)
    (* !list est une liste contenant le chemin du tube actuellement parcouru *)
    if i < 0 || i >= gamestate.map.height || j < 0 || j >= gamestate.map.width then () (* Si on sort de la map on ne continue pas la recherche par ici *)
    else 
      match get_ctype (get_cell i j gamestate.map) with 
      (* Si la case actuelle est remplie, ou bloquée de base (par la génération de la map) Alors on ne continue pas la recherche liée à cette cellule *)
      |Block|CompletedBy(_) -> ()
      |_ -> 
        (
          if List.find_opt (fun x -> x = (i,j)) !list <> None then (if !pipeType < 2 then pipeType := 2) 
          (* Sinon, si on retrouve une valeur précédemment parcourue, on est dans un cercle *)
          else
            let unwalled = allUnwalledSides (get_cell i j gamestate.map) in (* on récupère tous les côté non bloqués de notre cellule actuelle *)
              if List.length unwalled = 2 then 
              (
                list := (i,j) :: !list;
                if !pipeType < 0 then pipeType := 0;
                (* si on trouve une cellule avec 2 murs, il s'agit d'un tube non fermé 
                donc mise à jour de la valeur pipeType si besoin et ajout des coordonnées dans la liste *)
                match oldSide with (* oldSide est le côté qu'on a traversé pour atteindre notre case *)
                |None -> 
                  (* Si le chemin traversé était None, alors on est dans la première case et on cherche dans les deux cotés disponibles si le tube continue *)
                  (
                    let (i1,j1) = getMovement (List.nth unwalled 0) and (i2, j2) = getMovement (List.nth unwalled 1) in
                    findPipe gamestate (pipeType,list) (i+i1) (j+j1) (Some(List.nth unwalled 0));
                    findPipe gamestate (pipeType,list) (i+i2) (j+j2) (Some(List.nth unwalled 1));
                  )
                |Some(a) ->
                  (* Sinon, on ne va que dans la direction non précédemment analysée *)
                  (
                    if List.nth unwalled 0 <> getOppositeSide a then 
                      let (newI, newJ) = getMovement (List.nth unwalled 0) in
                        findPipe gamestate (pipeType,list) (i+newI) (j+newJ) (Some(List.nth unwalled 0))
                    else 
                      let (newI, newJ) = getMovement (List.nth unwalled 1) in
                        findPipe gamestate (pipeType,list) (i+newI) (j+newJ) (Some(List.nth unwalled 1))
                  )
              )
              else if List.length unwalled = 1 then 
                (
                  (* on met la pipeType en 1 (tube bloqué), on check si la case derrière le mur a été visité, si oui on passe en 3 (cycle bloqué) *)
                  if !pipeType < 1 then pipeType := 1;
                  list := (i,j) :: !list;
                  
                  match oldSide with
                  (* si on commence à cette cellule, et on va aller chercher si le tube continue dans la case adjacente non bloquée *)
                  |None -> let (i1,j1) = getMovement (List.nth unwalled 0) in findPipe gamestate (pipeType,list) (i+i1) (j+j1) (Some(List.nth unwalled 0));
                  (* sinon on a atteint une zone bloquée  *)
                  |Some _ -> ();

                  let walls = allWalledSides (get_cell i j gamestate.map) in
                    if 
                      let (i0,j0) = getMovement (List.nth walls 0) and 
                          (i1,j1) = getMovement (List.nth walls 1) and 
                          (i2,j2) = getMovement (List.nth walls 2) in
                          List.find_opt (fun x -> x = (i+i0,j+j0)) !list <> None
                          || List.find_opt (fun x -> x = (i+i1,j+j1)) !list <> None
                          || List.find_opt (fun x -> x = (i+i2,j+j2)) !list <> None
                    then pipeType := 3
                )
        )

  (* Fonction qui permet de trouver un cycle, un tube (cassés ou non) 
     la fonction renvoie une liste de paire : (n : int, list : (int*int) List.t)
     n indique le type de tube trouvé : 
        -1 = rien (aucun tube et cycle)
        0 = tube (non cassé / non fermé)
        1 = tube cassé
        2 = cycle non fermé
        3 = cycle fermé
     list contient les chemins parcourus par les tubes
   *)
  let findAllPipes gamestate =
    let pipeList = ref [] in
      let rec aux i j = 
        if j >= gamestate.map.width then ()
        else if !pipeList = [] || List.find_opt (fun x -> (List.find_opt (fun y -> y = (i,j)) (snd x)) <> None) !pipeList = None (* Si la liste de tubes est vide ou si la paire i,j ne se trouve dans aucune des listes de tubes *)
          then 
            (
              let pipe = (ref (-1), ref []) in 
              findPipe gamestate pipe i j None; 
              if !(fst pipe) <> -1 then pipeList := (!(fst pipe), !(snd pipe)) :: !pipeList;
              if i + 1 < gamestate.map.height then aux (i+1) j else aux 0 (j+1)
            )
          else if i + 1 < gamestate.map.height then aux (i+1) j else aux 0 (j+1) (* Si on a trouvé un élément déjà dans la liste, on continue de chercher les éléments suivants *)
      in aux 0 0; 
      !pipeList

  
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
    unsafeBoxes (findAllPipes gamestate) 0 + (* -3 pour toutes les cases données gratuitement *)
    unsafeBrokenCycle (findAllPipes gamestate) 0 + (* -5 pour tous les cycles donnés gratuitement *)
    didNotTakeABrokenPipe (findAllPipes gamestate) 0 + (* -10 pour toutes les cellules données en chaine *)
    noPipes (findAllPipes gamestate) 0 (* valorise le fait qu'il n'y ait pas de pipes cassés *)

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
        let possiblesMoves = allPossibleMoves resultingGamestate in 
          if maximize then 
          (
            let rec alphaPruning (moves : Apitype.play List.t) (alpha : int) (bestScore:int) : int = 
              match moves with
              |[] -> bestScore
              |move::next -> 
              (
                let newGamestate = Gamestate.gameStateDeepCopy resultingGamestate in
                let old_player = newGamestate.cur_player in
                let newScore = miniMaxAux (act old_player move newGamestate) 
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
                let newScore = miniMaxAux (act old_player move newGamestate) 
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
    let possibleMoves = allPossibleMoves gamestate in
      let scoreMoves = List.map (fun move -> 
          let newGamestate = Gamestate.gameStateDeepCopy gamestate in 
          let old_player = newGamestate.cur_player in
          let taille = if newGamestate.map.width * newGamestate.map.height > 25 then 1 else 2 in
          let currentScore = miniMaxAux (act old_player move newGamestate) (newGamestate.cur_player <> old_player) min_int max_int taille in
          (currentScore, move)
      ) possibleMoves
    in snd (bestPlay scoreMoves)


end
