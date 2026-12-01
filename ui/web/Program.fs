module Program

// What is said once the menu is off the screen, in lines that fit the page's 80
// columns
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

[<EntryPoint>]
let main args =
    // As many pool threads as the page started workers for (see main.ts)
    let threads = int (System.Environment.GetEnvironmentVariable "FLIP7_THREADS")
    System.Threading.ThreadPool.SetMinThreads(threads, threads) |> ignore
    System.Threading.ThreadPool.SetMaxThreads(threads, threads) |> ignore

    async {
        try
            do! Main.Run BrowserHost.host None None
            say [ "Reload the page to open the menu again." ]
        with error ->
            say [ error.Message ]
    }
    |> Async.Start

    0
