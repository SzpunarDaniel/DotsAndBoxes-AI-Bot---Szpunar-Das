open Apitype
open Map
open Player

module Iautils = struct 
  (* allUnwalledSides renvoie une liste contenant tous les côtés d'une cellule n'ayant pas de murs *)
  let allUnwalledSides cell = 
    let list = ref [] in
      if not (get_wall_val cell N) then list := N :: !list;
      if not (get_wall_val cell S) then list := S :: !list;
      if not (get_wall_val cell E) then list := E :: !list;
      if not (get_wall_val cell O) then list := O :: !list;
    !list

  (* allWalledSides renvoie une liste contenant tous les côtés d'une cellule ayant un mur *)
  let allWalledSides cell = 
    let list = ref [] in
      if (get_wall_val cell N) then list := N :: !list;
      if (get_wall_val cell S) then list := S :: !list;
      if (get_wall_val cell E) then list := E :: !list;
      if (get_wall_val cell O) then list := O :: !list;
    !list

  (* Renvoie le déplacement à effectuer vers une case adjacente en fonction d'un côté donné *)
  let getMovement side = 
    match side with
    |N -> (-1, 0)
    |S -> (1, 0)
    |E -> (0, 1)
    |O -> (0, -1)

  (* Renvoie le côté opposé d'un côté donné *)
  let getOppositeSide side = 
    match side with
    |N -> S
    |S -> N
    |E -> O
    |O -> E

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

  (* Fonction qui renvoie la longueur d'un tube *)
  let pipeLength (_, list) = List.length list


    (* allPossibleMoves renvoie tous les coups possibles à jouer.
   Pour ne pas vérifier deux fois le même mur, on ne vérifie que vers l'est et le sud pour toutes les cases.
   Sinon on vérifie le nord pour la première ligne et l'ouest pour la première colonne *)
   let allPossibleMoves (gamestate : Apitype.game_state) : Apitype.play List.t = 
    let map = gamestate.map in 
      let rec aux i j list = 
        if j >= map.width then !list else 
          (
          let cell = get_cell i j map in
            if i = 0 then if not (get_wall_val cell N) then list := (i,j,N)::!list; (* Pour la première ligne on vérifie le nord *)
            if j = 0 then if not (get_wall_val cell O) then list := (i,j,O)::!list; (* pour la colonne on vérifie l'ouest *)
            if not (get_wall_val cell E) then list := (i,j,E)::!list; (* Et on vérifie tout le temps l'est et le sud *)
            if not (get_wall_val cell S) then list := (i,j,S)::!list;
            if i+1 < map.height then aux (i+1) j list else aux 0 (j+1) list (* Si la case de la ligne en dessous est disponible, on va vérifier cette case sinon on va dans la colonne suivante *)
          )
      in aux 0 0 (ref [])

  let update_score (score : int array) (id : int) (v : int) = score.(id) <- score.(id) + v

  (*Fonction act reprise du fichier play pour éviter les dépendances cycliques dû au projet de base*)
  let act (p: player) (play : play) (gs: game_state) : outcome =
    let id = get_player_id p in
    let completed_cells = apply_play gs.map play id in
    if completed_cells > 0 then (
      update_score gs.score id completed_cells;
      if is_full gs.map then Endgame (get_best_player gs)
      else Next gs)
    else
      Next { gs with cur_player = get_next_player gs.player_list gs.cur_player }


end