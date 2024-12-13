module Minimax : 
sig 
    val miniMax : Apitype.game_state -> Apitype.play
    val findAllPipes : Apitype.game_state -> (int * (int*int) List.t) List.t
end