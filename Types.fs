module App.Types
 
type Command =
    | NewAlienGame
    | NewGame
    | Exit
 
type SpriteState =
    | Alive
    | Hit
 