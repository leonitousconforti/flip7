module Program

open System
open System.Threading

open Flip7

// What is said once a game is off the screen, in lines that fit the page's 80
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

/// Plays the game the page's address asks for: `?play=You&play=A%20Friend`
/// takes seats at a table, `?replay=<game>` replays a game kept, following it
/// while another tab still plays it, `?delete` lists the games kept to delete
/// any, and `?player=Alice,HitUntilScore%2025,PlaysSpitefully` simulates a game
/// with each player given seated. Otherwise the menu opens, as the terminal
/// app's does. `seed`, `pace` and `cacheCapacity` are as in the terminal app
[<EntryPoint>]
let main args =
    // As many pool threads as the page started workers for (see main.ts)
    let threads = int (Environment.GetEnvironmentVariable "FLIP7_THREADS")
    ThreadPool.SetMinThreads(threads, threads) |> ignore
    ThreadPool.SetMaxThreads(threads, threads) |> ignore

    // The address's parameters, decoded by the page: each name, then its value
    let query =
        args
        |> Array.chunkBySize 2
        |> Array.map (fun pair -> pair[0], pair[1])
        |> List.ofArray

    let values (name: string) =
        query |> List.filter (fun (key, _) -> key = name) |> List.map snd

    let number (name: string) =
        values name |> List.tryHead |> Option.map int

    async {
        try
            let seed = number "seed"
            let pace = number "pace"
            let cacheCapacity = number "cacheCapacity"

            match values "play", values "replay", values "player", values "delete" with
            | [], [], _, _ :: _ ->
                do! Delete.Run BrowserHost.host
                say [ "Reload the page to delete more games." ]
            | [], [ "" ], _, _ ->
                say [
                    "Name the game to replay, as in ?replay=<game>, or open the page alone to pick one."
                ]
            | [], game :: _, _, _ ->
                do! Replay.Run BrowserHost.host game game pace cacheCapacity
                say [ "Reload the page to replay it again." ]
            | [], [], [], [] ->
                do! Main.Run BrowserHost.host pace cacheCapacity
                say [ "Reload the page to open the menu again." ]
            | [], [], players, [] ->
                let players = players |> List.map (Simulate.Seat >> Result.defaultWith failwith)
                do! Simulate.Run BrowserHost.host players seed pace cacheCapacity
                say [ "The game is over. Reload the page to play another." ]
            | names, _, _, _ ->
                let seed = seed |> Option.defaultWith (fun () -> Random.Shared.Next())
                let! said, dealtSeed =
                    Play.Run BrowserHost.host (Play.Lineup names seed) (Some seed) pace

                say (
                    said
                    @ [
                        $"To deal this lineup and its first cards again, keep the same play names in the address and set seed={dealtSeed}."
                        "Reload the page to play another."
                    ]
                )
        with error ->
            say [ error.Message ]
    }
    |> Async.Start

    0
