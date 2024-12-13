open Map
open Apitype
open Mcts
(* Module pour les "stratégies" des bots.
 * Chaque stratégie conçu doit être renseignée dans botList (main.ml) 
 * pour qu'elle puisse être utilisée en partie.
 *)

(* Exemple de bot stupid *)
let stupid_bot : botPlay =
	fun (gs: game_state) ->
		let map = gs.map in 
		if is_full map then 
			raise (Invalid_argument "La partie est finie")
		else 
			let p = ref (-1, -1, N) in
			p := Mcts.mcts gs;
			if !p = (-1, -1, N) then
				raise (Invalid_argument "Aucun coup possible")
			else
				!p


let botList : botPlay list = [stupid_bot]
let get_bot_by_id n = List.nth botList n
