module Program

open System
open System.Threading

open Flip7

// Who plays a simulated game the address names no players for
let private lineup = [
    "Alice", Strategy.Random, Targeting.ChoosesRandomly
    "Bob", Strategy.HitUntilScore 20u, Targeting.PlaysSpitefully
    "Carol", Strategy.PlaysLikeAHuman 20u, Targeting.ChoosesRandomly
    "Dave", Strategy.HitUntilScore 25u, Targeting.PlaysGreedily(0.8, 0.2)
]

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
/// while another tab still plays it, `?replay` lists the games kept, and
/// otherwise a game is simulated, with each
/// `?player=Alice,HitUntilScore%2025,PlaysSpitefully` seated if any are given.
/// `seed` and `pace` are as in the terminal app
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
            match values "play", values "replay" with
            | [], [ "" ] ->
                let! games = BrowserHost.host.Games

                match games with
                | [] -> say [ "No games are kept yet." ]
                | games -> say ("Open ?replay= and one of the games kept:" :: games)
            | [], game :: _ ->
                use store =
                    new Persistence.TimelineStore(
                        BrowserHost.host.Exists game,
                        BrowserHost.host.Read game,
                        ?ingestDelayMilliseconds = Option.map int64 (number "pace"),
                        emitPlayersInSeatedOrder = true
                    )

                do! Replay.Run BrowserHost.host game store
                say [ "Reload the page to replay it again." ]
            | [], [] ->
                let players =
                    match values "player" with
                    | [] -> lineup
                    | players -> players |> List.map (Simulate.Seat >> Result.defaultWith failwith)

                do! Simulate.Run BrowserHost.host players (number "seed") (number "pace") None
                say [ "The game is over. Reload the page to play another." ]
            | names, _ ->
                let! said, seed = Play.Run BrowserHost.host names (number "seed") (number "pace")

                say (
                    said
                    @ [
                        $"To deal this lineup and its first cards again, keep the same play names in the address and set seed={seed}."
                        "Reload the page to play another."
                    ]
                )
        with error ->
            say [ error.Message ]
    }
    |> Async.Start

    0
