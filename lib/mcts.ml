open Apitype
open Map
open Player
open Minimax

module Mcts = struct

  (*Noeud : Etat du jeu , parent , tableau de ses enfants , nombre de visites du noeud , nombre de victoires de ce noeud*)
  type t = {move : Apitype.play ; state : Apitype.game_state ; parent : t option ; mutable childlist : t List.t ; mutable visited : float ; mutable won : float}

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

  (*calculateUCT node currentplayer *)
  let calculateUCT (node : t) (currentplayer : player) =
    if (node.visited = 0.) then (*Si le noeud n'a toujours pas été visité*)
      (
        match node.parent with (*Gère le cas si jamais on regarde un coup ennemie ou son propre coup*)
        |Some par -> if ((get_player_id par.state.cur_player) = (get_player_id currentplayer)) then infinity else neg_infinity
        |_ -> infinity
      )
    else (*Si le noeud a déjà été visité*)
      let exploit = node.won /. node.visited in (*Calcule l'exploit selon la formule de l'utc*)
      match node.parent with
      |None -> exploit
      |Some a -> exploit +. 2. *. (sqrt ( (log a.visited) /. node.visited ) ) (*Le float représente l'indice d'exploitation et peut être modifié*)

  (*selectUCT node currentplayer permet de choisir le noeud avec le plus grand uct (donc le coup le plus intéressant) 
  ou le plus petit uct si c'est un ennemi (donc le coup qui serait le moins interessant pour currentplayer)*)
  let selectUCT (node : t) (currentplayer : player) =
    let maxuct = ref (-1.) and bestchild = ref node in
    let uct = ref 0. in
    if ((get_player_id node.state.cur_player) = (get_player_id currentplayer)) then (*Regarde qui est en train de jouer (ennemi ou soi-même)*)
      (
        List.iter (fun i -> (*Trouve le noeud avec l'UTC le plus grand*)
          uct := (calculateUCT i currentplayer); 
          if (!uct > !maxuct) then
            (maxuct := !uct; 
            bestchild := i);
        ) node.childlist;
        !bestchild
      ) else (
        maxuct := infinity;
        List.iter (fun i -> (*Trouve le noeud avec l'UTC le plus petit*)
          uct := (calculateUCT i currentplayer); 
          if (!uct < !maxuct) then
            (maxuct := !uct; 
            bestchild := i);
        ) node.childlist;
        !bestchild
      )

  (*selectNode renvoie le noeud le plus intéressant à explorer*)
  let rec selectNode (node : t) (currentplayer : player) =
    let tmp = ref node in 
    if((!tmp).childlist = []) then !tmp (*Si c'est une feuille alors il la renvoie*)
    else (tmp := (selectNode (selectUCT !tmp currentplayer) currentplayer);!tmp) (*Sinon il cherche une feuille en suivant les noeuds les plus intéressants*)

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

  (*Fonction revisitée de act qui ne renvoie que le gamestate*)
  let actgamestate (p: player) (play : play) (gs: game_state) =
    let id = get_player_id p in
    let completed_cells = apply_play gs.map play id in
    if completed_cells > 0 then (
      update_score gs.score id completed_cells;
      gs)
    else
      { gs with cur_player = get_next_player gs.player_list gs.cur_player }

  (*expand node gamestate étend le noeud node en lui donnant tout les moves possibles en enfant*)
  let expand (node : t) (gamestate : Apitype.game_state)=
    let possiblemoves = allPossibleMoves gamestate in
    List.iter (fun c -> 
      let gs = Gamestate.gameStateDeepCopy gamestate in
      node.childlist <- {move = c ; state = actgamestate gs.cur_player c gs ; parent = Some(node) ; childlist = [] ; visited = 0. ; won = 0.}::node.childlist;
    ) possiblemoves

  (*randomMove gamestate renvoie un move aléatoire ou prend une case gratuite (permet d'améliorer les compétences de l'IA)*)
  let randomMove (gamestate : Apitype.game_state) =
    let a = Minimax.findAllPipes gamestate in (*Permet de trouver toutes les chaînes de la map*)
    match List.find_opt (fun couple -> (fst(couple)=1) && ((pipeLength couple) = 1) ) a with (*Si il en trouve une gratuite*)
    |Some b -> 
      (
        let coord = ( List.hd (snd b) ) in
        match (get_unwalled_side (get_cell (fst coord) (snd coord) gamestate.map) ) with
        |Some i -> ( (fst coord) , (snd coord) , i ) (*Prend la case gratuite*)
        |_ -> raise (Failure "Normalement impossible")
      )
    |_ -> let possiblemoves = (allPossibleMoves gamestate) in List.nth possiblemoves (Random.int (List.length possiblemoves)) (*Renvoie un coup au hasard*)
  
  (*simulategame node currentplayer simule une partie à partir d'un noeud et renvoie 1 si il a gagné et 0 si il a perdu*)
  let simulategame (node : t) (currentplayer : player) : int =
    if (allPossibleMoves node.state = []) then (*Si on est sur un noeud terminal (une fin de partie)*)
      (
        match get_best_player node.state with (*Regarde si le joueur a gagné cette partie*)
        |Some gagnant -> if ((get_player_id gagnant) = (get_player_id currentplayer)) then 1 else 0
        |None -> 0
      )
    else
      let statecopy = Gamestate.gameStateDeepCopy node.state in 
      let rec aux state : int = 
        match act state.cur_player (randomMove state) state with
        |Next g -> aux g
        |Endgame e -> (match e with
          |Some gagnant -> if ((get_player_id gagnant) = (get_player_id currentplayer)) then 1 else 0
          |None -> 0
        )
        |_ -> raise (Failure "L'IA a tenté un coup impossible");
      in aux statecopy 

  (*retriopropage node result permet de mettre à jour les résultats de tout les noeuds par lesquels on est passé pour simuler une partie*)
  let retropropage (node : t) (result : int) : unit =
    let tmp = ref (Some(node)) in
    while (!tmp <> None) do (*Tant qu'on a pas atteint le père de la racine*)
      match !tmp with 
      |Some a -> 
        (
        a.visited <- a.visited +. 1.;
        a.won <- a.won +. (float_of_int result);
        match a.parent with
        |Some p -> tmp := Some(p)
        |_ -> tmp := None
        )
      |_ -> ()
    done

  (*mcts initialgamestate est la fonction principale qui regroupe toutes les étapes du Monte Carlo Tree Search*)
  let mcts (initialgamestate : Apitype.game_state) =
    Random.self_init ();
    let a = Minimax.findAllPipes initialgamestate in
    match List.find_opt (fun couple -> (fst(couple)=1) && ((pipeLength couple) = 1) ) a with (*Prend un coup gratuit si il y en a*)
    |Some b -> 
      (
        let coord = ( List.hd (snd b) ) in
        match (get_unwalled_side (get_cell (fst coord) (snd coord) initialgamestate.map) ) with
        |Some i -> ( (fst coord) , (snd coord) , i ) 
        |_ -> raise (Failure "Normalement impossible")
      )
    |_ ->
      (
        let root = {move=(-1,-1,N);state=initialgamestate;parent=None;childlist=[];visited=0.;won=0.} in
        let i = ref 0 in
        while(!i <> (10000 / (initialgamestate.map.width + initialgamestate.map.height) ) ) do (*Nombre d'itérations , change selon la taille de la map*)
          let actualnode = ref (selectNode root initialgamestate.cur_player) in (*Noeud à explorer*)
          if ((!actualnode).childlist = []) then (*Si on regarde une feuille*)
            expand !actualnode (!actualnode).state;
          if ((!actualnode).childlist <> []) then (*Prend un enfant aléatoire après avoir étendu pour ne pas perdre de données de jeu*)
            actualnode := List.nth  (!actualnode).childlist (Random.int (List.length (!actualnode).childlist));
          let result = (simulategame !actualnode initialgamestate.cur_player) in (*Simule une partie*)
          retropropage !actualnode result; (*Renvoie les données à ses parents*)
          i := !i+1;
        done;
        (selectUCT root initialgamestate.cur_player).move (*Renvoie le coup jugé le plus prometteur*)
     )
end 