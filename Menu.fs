module App.Menu
 
open System
open App.Utils
open App.Types
 
type MenuState =
    | Active
    | Terminated
 
type State = {
    MenuState: MenuState
    CurSorSelection: int
    Commands: (Command * string) array
    RedrawScreen: bool
}
 
let initialState = {
    MenuState = Active
    CurSorSelection = 0
    Commands = [|
        (NewAlienGame, "Continuar partida")
        (NewGame,      "Nueva partida    ")
        (Exit,         "Salir            ")
    |]
    RedrawScreen = true
}
 
let private cx = 8
 
let drawMenu state =
    let h = Console.BufferHeight
    let titulo = [
        "  ╔══════════════════════════════════╗"
        "  ║                                  ║"
        "  ║    👾   ALIEN  INVASION   👾     ║"
        "  ║                                  ║"
        "  ╚══════════════════════════════════╝"
    ]
    titulo |> List.iteri (fun i linea ->
        displayMessage cx (h/2 - 7 + i) ConsoleColor.DarkMagenta linea
    )
    let boxY = h/2
    displayMessage cx boxY ConsoleColor.Magenta "  ┌─────────────────────────┐"
    state.Commands |> Array.iteri (fun i (_, legend) ->
        let y = boxY + 1 + i
        if i = state.CurSorSelection then
            displayMessage cx y ConsoleColor.Magenta  "  │                         │"
            displayMessage (cx+2) y ConsoleColor.White (sprintf "    %s" legend)
        else
            displayMessage cx y ConsoleColor.Magenta  "  │                         │"
            displayMessage (cx+2) y ConsoleColor.DarkMagenta (sprintf "    %s" legend)
    )
    displayMessage cx (boxY + 1 + state.Commands.Length) ConsoleColor.Magenta "  └─────────────────────────┘"
 
let redrawScreen state =
    if state.RedrawScreen then
        Console.Clear()
        Console.CursorVisible <- false
        drawMenu state
        { state with RedrawScreen = false }
    else
        state
 
let updateMenuKeyboard key state =
    let newState =
        match key with
        | ConsoleKey.UpArrow ->
            { state with CurSorSelection = limit 0 (state.Commands.Length - 1) (state.CurSorSelection - 1) }
        | ConsoleKey.DownArrow ->
            { state with CurSorSelection = limit 0 (state.Commands.Length - 1) (state.CurSorSelection + 1) }
        | ConsoleKey.Enter ->
            { state with MenuState = Terminated }
        | _ -> state
 
    if newState <> state then { newState with RedrawScreen = true }
    else state
 
let rec menuLoop state =
    let state = redrawScreen state
    if state.MenuState = Terminated then
        fst state.Commands.[state.CurSorSelection]
    else
        let state = processKey updateMenuKeyboard state
        System.Threading.Thread.Sleep(16)
        menuLoop state
 
let mostrar () =
    menuLoop initialState
 