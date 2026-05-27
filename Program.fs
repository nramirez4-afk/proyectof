module App.Program
 
open System
open System.Threading
open App.Utils
open App.Types
 

let maxVidas          = 3
let hitResetDelay     = 40
let enemyFireInterval = 12
let loopDelay         = 16
let amplitud          = 10.0
let frecuencia        = 0.05
 
let rightBound ()  = Console.BufferWidth  - 4
let bottomBound () = Console.BufferHeight - 2
 
type ProgramState =
    | Running
    | EnemyRespawning
    | Paused
    | GameOver
    | Terminated
 
type Misil = { X: int; Y: int }
 
type State = {
    ProgramState:     ProgramState
    AlienX:           int
    AlienY:           int
    AlienState:       SpriteState
    RedibujarPantalla: bool
    Tick:             int
    TickHitAlien:     int
    Misiles:          Misil list
    EnemigoX:         int
    EnemigoY:         float
    EnemigoEstado:    SpriteState
    MisilesEnemigos:  Misil list
    Vidas:            int
    Puntos:           int
    RespawnTick:      int
}
 
let estadoInicial = {
    ProgramState      = Running
    AlienX            = 5
    AlienY            = Console.BufferHeight / 2
    AlienState        = Alive
    RedibujarPantalla = true
    Tick              = 0
    TickHitAlien      = 0
    Misiles           = []
    EnemigoX          = Console.BufferWidth - 6
    EnemigoY          = float (Console.BufferHeight / 2)
    EnemigoEstado     = Alive
    MisilesEnemigos   = []
    Vidas             = maxVidas
    Puntos            = 0
    RespawnTick       = 0
}
 

 
let private dibujarAlien state =
    let sprite = if state.AlienState = Alive then "👽" else "💥"
    displayMessage state.AlienX state.AlienY ConsoleColor.Yellow sprite
 
let private dibujarEnemigo state =
    let sprite = if state.EnemigoEstado = Alive then "👾" else "💥"
    displayMessage state.EnemigoX (int state.EnemigoY) ConsoleColor.Red sprite
 
let private dibujarMisiles state =
    state.Misiles         |> List.iter (fun m -> displayMessage m.X m.Y ConsoleColor.White   "=>")
    state.MisilesEnemigos |> List.iter (fun m -> displayMessage m.X m.Y ConsoleColor.Magenta "<=")
 
let private dibujarHud state =
    let vidas  = sprintf "Vidas: %d" state.Vidas
    let puntos = sprintf "Puntos: %d" state.Puntos
    displayMessage 1 0 ConsoleColor.Green puntos
    displayMessage (Console.BufferWidth - vidas.Length - 1) 0 ConsoleColor.Cyan vidas
 
let private redibujarPantalla state =
    if not state.RedibujarPantalla then state
    else
        Console.Clear()
        dibujarAlien state
        dibujarEnemigo state
        dibujarMisiles state
        dibujarHud state
        { state with RedibujarPantalla = false }
 

 
let private updateKeyboard key state =
    let s =
        match key with
        | ConsoleKey.UpArrow    -> { state with AlienY = limit 0 (bottomBound()) (state.AlienY - 1) }
        | ConsoleKey.DownArrow  -> { state with AlienY = limit 0 (bottomBound()) (state.AlienY + 1) }
        | ConsoleKey.LeftArrow  -> { state with AlienX = limit 0 (rightBound())  (state.AlienX - 1) }
        | ConsoleKey.RightArrow -> { state with AlienX = limit 0 (rightBound())  (state.AlienX + 1) }
        | ConsoleKey.Spacebar   -> { state with Misiles = { X = state.AlienX + 2; Y = state.AlienY } :: state.Misiles }
        | ConsoleKey.Escape     -> { state with ProgramState = Paused }
        | _                     -> state
    if s <> state then { s with RedibujarPantalla = true } else state
 
let private updateMisiles state =
    let alien = state.Misiles
                |> List.map  (fun m -> { m with X = m.X + 2 })
                |> List.filter (fun m -> m.X < Console.BufferWidth - 1)
    let enem  = state.MisilesEnemigos
                |> List.map  (fun m -> { m with X = m.X - 2 })
                |> List.filter (fun m -> m.X > 0)
    { state with Misiles = alien; MisilesEnemigos = enem; RedibujarPantalla = true }
 
let private updateEnemigo state =
    let nuevoY =
        float (Console.BufferHeight / 2) + amplitud * Math.Sin(frecuencia * float state.Tick)
        |> max 1.0 |> min (float (bottomBound()))
    let misiles =
        if state.Tick % enemyFireInterval = 0
        then { X = state.EnemigoX - 3; Y = int nuevoY } :: state.MisilesEnemigos
        else state.MisilesEnemigos
    { state with EnemigoY = nuevoY; MisilesEnemigos = misiles; RedibujarPantalla = true }
 
let private checkColisiones state =
    let ey = int state.EnemigoY
    let alienGolpeado  = state.MisilesEnemigos |> List.exists (fun m -> abs(m.X - state.AlienX)  <= 2 && abs(m.Y - state.AlienY) <= 1)
    let enemigoGolpeado = state.Misiles        |> List.exists (fun m -> abs(m.X - state.EnemigoX) <= 2 && abs(m.Y - ey)           <= 1)
    if alienGolpeado then
        let vidas = state.Vidas - 1
        if vidas <= 0 then
            { state with AlienState = Hit; Vidas = 0; ProgramState = GameOver; RedibujarPantalla = true }
        else
            { state with
                AlienState = Hit; AlienX = 5; AlienY = Console.BufferHeight / 2
                Vidas = vidas; TickHitAlien = state.Tick
                MisilesEnemigos = []; Misiles = []; RedibujarPantalla = true }
    elif enemigoGolpeado then
        { state with
            EnemigoEstado = Hit; ProgramState = EnemyRespawning
            MisilesEnemigos = []; Misiles = []
            Puntos = state.Puntos + 5
            RespawnTick = state.Tick + 180; RedibujarPantalla = true }
    else state
 
let private resetAlien state =
    if state.AlienState = Hit && (state.Tick - state.TickHitAlien) >= hitResetDelay
    then { state with AlienState = Alive; RedibujarPantalla = true }
    else state
 
let private tick state =
    let state = { state with Tick = state.Tick + 1 }
    match state.ProgramState with
    | EnemyRespawning ->
        if state.Tick >= state.RespawnTick then
            { state with
                EnemigoEstado = Alive
                EnemigoY      = float (Console.BufferHeight / 2)
                ProgramState  = Running
                RedibujarPantalla = true }
        else
            { state with RedibujarPantalla = true }
    | Running ->
        state |> updateEnemigo |> updateMisiles |> checkColisiones |> resetAlien
    | _ -> state
 

 
let private mostrarGameOver () =
    Console.Clear()
    let msg = "GAME OVER"
    let sub = "ENTER para reiniciar   ESC para salir"
    displayMessage ((Console.BufferWidth - msg.Length) / 2) (Console.BufferHeight / 2 - 1) ConsoleColor.Red   msg
    displayMessage ((Console.BufferWidth - sub.Length) / 2) (Console.BufferHeight / 2 + 1) ConsoleColor.White sub
 

 
let rec private gameLoop (guardado: State option) state =
    let state = redibujarPantalla state
    match state.ProgramState with
    | Terminated ->
        Console.Clear()
        guardado                       
    | Paused ->
        Console.Clear()
        let estadoPausado = { state with ProgramState = Running; RedibujarPantalla = true }
        Some estadoPausado                
    | GameOver ->
        mostrarGameOver()
        let key = (Console.ReadKey true).Key
        if key = ConsoleKey.Enter then
            gameLoop None { estadoInicial with RedibujarPantalla = true }
        else
            Console.Clear()
            None
    | EnemyRespawning ->
        Thread.Sleep(loopDelay)
        gameLoop guardado (tick state)
    | Running ->
        let state = processKey updateKeyboard state
        Thread.Sleep(loopDelay)
        gameLoop guardado (tick state)
 

 
let iniciar (guardado: State option) =
    let estadoPartida =
        match guardado with
        | Some s ->
            let s = if s.ProgramState = EnemyRespawning
                    then { s with RespawnTick = s.Tick + 180 }
                    else s
            { s with RedibujarPantalla = true }
        | None -> estadoInicial
    gameLoop guardado estadoPartida
 
let nuevaPartida () =
    gameLoop None { estadoInicial with RedibujarPantalla = true }
 