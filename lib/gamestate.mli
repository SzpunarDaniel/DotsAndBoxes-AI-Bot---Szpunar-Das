val init_game_state : int -> int -> Apitype.player list -> Apitype.game_state
val gameStateDeepCopy : Apitype.game_state -> Apitype.game_state
val print_game_state : Apitype.game_state -> unit
val refresh_display : Apitype.game_state -> unit
