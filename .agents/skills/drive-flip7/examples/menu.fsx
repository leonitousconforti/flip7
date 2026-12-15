// A tour of the menu on the in-memory host, with a game kept to list, printing
// the screen at each stop: dotnet fsi .agents/skills/drive-flip7/examples/menu.fsx

#load "../InMemoryHost.fsx"

open System
open FSharp.Control
open Flip7
open InMemoryHost

let memory = Memory()

// A game under a fixed name, as the host names games, so that the screens
// listing it draw the same every run
Timeline.SimulateWith (Random 3) [
    Simulate.Seat "Alice" |> Result.defaultWith failwith
    Simulate.Seat "Bob,MaximizesExpectedValue" |> Result.defaultWith failwith
]
|> Persistence.WriteTimelineLazy(memory.Host.Persistence.Write "2026-01-01T00-00-00")
|> AsyncSeq.iter ignore
|> Async.RunSynchronously

let menu = Main.Run memory.Host |> Async.StartAsTask

let shot (label: string) =
    printfn $"=== {label}\n{plain (memory.Settle())}\n"

memory.Until "what would you like to do?" |> ignore
shot "menu"
memory.Press "ArrowDown"
memory.Press "Enter"
memory.Until "simulate: seat the table" |> ignore
shot "simulate form"
memory.Press "Escape"
memory.Until "what would you like to do?" |> ignore
memory.Press "Home"
memory.Press "ArrowDown"
memory.Press "ArrowDown"
memory.Press "Enter"
memory.Until "replay: newest first" |> ignore
shot "replay list"
memory.Press "Escape"
memory.Until "what would you like to do?" |> ignore
memory.Press "End"
shot "menu at its end"
memory.Press "q"
menu.Wait()
