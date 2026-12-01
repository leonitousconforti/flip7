module Program

open System
open System.Threading

// What is said once the menu is off the screen, in lines that fit the page's
// 80 columns
let private say (lines: string list) : unit =
    lines
    |> List.collect (fun line ->
        line.Split ' '
        |> Array.fold
            (fun (wrapped: string list) word ->
                match wrapped with
                | last :: earlier when last.Length + 1 + word.Length <= 80 -> $"{last} {word}" :: earlier
                | _ -> word :: wrapped
            )
            []
        |> List.rev
    )
    |> String.concat "\n"
    |> BrowserHost.host.Show

/// Opens the menu, as the terminal app does with no subcommand: everything
/// the page does starts there. `pace` and `cacheCapacity` in the address are
/// as in the terminal app
[<EntryPoint>]
let main args =
    // As many pool threads as the page started workers for (see main.ts)
    let threads = int (Environment.GetEnvironmentVariable "FLIP7_THREADS")
    ThreadPool.SetMinThreads(threads, threads) |> ignore
    ThreadPool.SetMaxThreads(threads, threads) |> ignore

    // The address's parameters, decoded by the page: each name, then its value
    let number (name: string) =
        args
        |> Array.chunkBySize 2
        |> Array.tryFind (fun pair -> pair[0] = name)
        |> Option.map (fun pair -> int pair[1])

    async {
        try
            do! Main.Run BrowserHost.host (number "pace") (number "cacheCapacity")
            say [ "Reload the page to open the menu again." ]
        with error ->
            say [ error.Message ]
    }
    |> Async.Start

    0
