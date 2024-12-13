open Apitype
open Map
open Player
open Iautils

module Mcts = struct

  (*Noeud : Etat du jeu , parent , tableau de ses enfants , nombre de visites du noeud , nombre de victoires de ce noeud*)
  type t = {move : Apitype.play ; state : Apitype.game_state ; parent : t option ; mutable childlist : t List.t ; mutable visited : float ; mutable won : float}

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

  (*Fonction revisitée de act qui ne renvoie que le gamestate*)
  let actgamestate (p: player) (play : play) (gs: game_state) =
    let id = get_player_id p in
    let completed_cells = apply_play gs.map play id in
    if completed_cells > 0 then (
      Iautils.update_score gs.score id completed_cells;
      gs)
    else
      { gs with cur_player = get_next_player gs.player_list gs.cur_player }

  (*expand node gamestate étend le noeud node en lui donnant tout les moves possibles en enfant*)
  let expand (node : t) (gamestate : Apitype.game_state)=
    let possiblemoves = Iautils.allPossibleMoves gamestate in
    List.iter (fun c -> 
      let gs = Gamestate.gameStateDeepCopy gamestate in
      node.childlist <- {move = c ; state = actgamestate gs.cur_player c gs ; parent = Some(node) ; childlist = [] ; visited = 0. ; won = 0.}::node.childlist;
    ) possiblemoves

  (*randomMove gamestate renvoie un move aléatoire ou prend une case gratuite (permet d'améliorer les compétences de l'IA)*)
  let randomMove (gamestate : Apitype.game_state) =
    let a = Iautils.findAllPipes gamestate in (*Permet de trouver toutes les chaînes de la map*)
    match List.find_opt (fun couple -> (fst(couple)=1) && ((Iautils.pipeLength couple) = 1) ) a with (*Si il en trouve une gratuite*)
    |Some b -> 
      (
        let coord = ( List.hd (snd b) ) in
        match (get_unwalled_side (get_cell (fst coord) (snd coord) gamestate.map) ) with
        |Some i -> ( (fst coord) , (snd coord) , i ) (*Prend la case gratuite*)
        |_ -> raise (Failure "Normalement impossible")
      )
    |_ -> let possiblemoves = (Iautils.allPossibleMoves gamestate) in List.nth possiblemoves (Random.int (List.length possiblemoves)) (*Renvoie un coup au hasard*)
  
  (*simulategame node currentplayer simule une partie à partir d'un noeud et renvoie 1 si il a gagné et 0 si il a perdu*)
  let simulategame (node : t) (currentplayer : player) : int =
    if (Iautils.allPossibleMoves node.state = []) then (*Si on est sur un noeud terminal (une fin de partie)*)
      (
        match get_best_player node.state with (*Regarde si le joueur a gagné cette partie*)
        |Some gagnant -> if ((get_player_id gagnant) = (get_player_id currentplayer)) then 1 else 0
        |None -> 0
      )
    else
      let statecopy = Gamestate.gameStateDeepCopy node.state in 
      let rec aux state : int = 
        match Iautils.act state.cur_player (randomMove state) state with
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
    let a = Iautils.findAllPipes initialgamestate in
    match List.find_opt (fun couple -> (fst(couple)=1) && ((Iautils.pipeLength couple) = 1) ) a with (*Prend un coup gratuit si il y en a*)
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