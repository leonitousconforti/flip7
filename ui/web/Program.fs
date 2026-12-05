module Program

// What is said once the menu is off the screen, wrapped to fit the page
let private say (host: Mvu.Host) (lines: string list) : unit =
    lines |> List.collect wrapped |> String.concat "\n" |> host.Display.Show

[<EntryPoint>]
let main args =
    // As many pool threads as the page started workers for (see main.ts)
    let threads = int (System.Environment.GetEnvironmentVariable "FLIP7_THREADS")
    System.Threading.ThreadPool.SetMinThreads(threads, threads) |> ignore
    System.Threading.ThreadPool.SetMaxThreads(threads, threads) |> ignore

    let host = BrowserHost.host
    let say' = say host

    // An invitation's link ends in #join=<invite>, which the page passes on as
    // the argument after join, and takes the seat it invites to before the
    // menu opens
    let invite =
        args
        |> Array.chunkBySize 2
        |> Array.tryFind (fun pair -> pair[0] = "join")
        |> Option.map (fun pair -> pair[1])

    async {
        try
            do! Main.Run host invite
            say' [ "Reload the page to open the menu again." ]
        with error ->
            say' [ error.Message ]
    }
    |> Async.Start

    0
