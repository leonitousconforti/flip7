// The tour of menu.json on the in-memory host, printing each shot as drive.ts
// prints them: dotnet fsi .agents/skills/drive-flip7/examples/menu.fsx

#load "../InMemoryHost.fsx"

open InMemoryHost

let memory = Memory()
let menu = Main.Run memory.Host |> Async.StartAsTask

let shot (label: string) =
    printfn $"=== memory: {label}\n{plain (memory.Settle())}\n"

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
