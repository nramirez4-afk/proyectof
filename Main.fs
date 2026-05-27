module App.Main
 
open App.Menu
open App.Types
 
[<EntryPoint>]
let main _ =
    let rec loop (guardado: App.Program.State option) =
        match mostrar() with
        | NewAlienGame ->
            let nuevoGuardado = App.Program.iniciar guardado
            loop nuevoGuardado
        | NewGame ->
            let nuevoGuardado = App.Program.nuevaPartida()
            loop nuevoGuardado
        | Exit ->
            System.Console.Clear()
    loop None
    0
 