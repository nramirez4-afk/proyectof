module App.Utils

open System

let displayMessage x y color (message:string) =
    let oldColor = Console.ForegroundColor

    Console.ForegroundColor <- color
    Console.SetCursorPosition(x,y)
    Console.Write(message)

    Console.ForegroundColor <- oldColor

let redrawIfNeeded redrawFn state redrawFlag =
    if redrawFlag then
        Console.Clear()
        redrawFn state
    else
        ()

let processKey processor state =
    if Console.KeyAvailable then
        let key = Console.ReadKey(true)
        processor key.Key state
    else
        state

let limit minValue maxValue value =
    max minValue (min maxValue value)
