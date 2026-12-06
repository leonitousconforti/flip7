module Program

open System
open System.IO

open Argu

[<RequireQualifiedAccess>]
type public ReplayArgs =
    | [<MainCommand; ExactlyOnce>] Directory of directory: string
    | [<Unique>] Pace of milliseconds: int
    | [<Unique>] CacheCapacity of capacity: int

    interface IArgParserTemplate with
        member this.Usage =
            match this with
            | ReplayArgs.Directory _ -> "the directory of the recorded game"
            | ReplayArgs.Pace _ -> "milliseconds between ingested instants; lower fast-forwards the replay"
            | ReplayArgs.CacheCapacity _ ->
                "the number of instants to cache in memory; higher uses more memory but allows faster scrubbing"

[<RequireQualifiedAccess>]
type public SimulateArgs =
    | [<Mandatory>] Player of player: string
    | [<Unique>] Seed of seed: int
    | [<Unique>] Pace of milliseconds: int
    | [<Unique>] CacheCapacity of capacity: int

    interface IArgParserTemplate with
        member this.Usage =
            match this with
            | SimulateArgs.Player _ ->
                "a player: a name, optionally with a strategy and then a targeting policy after commas: \"Alice,HitUntilScore 25,PlaysSpitefully\"; repeat for each of up to five players"
            | SimulateArgs.Seed _ -> "seed for the game's randomness, so the run is reproducible"
            | SimulateArgs.Pace _ -> "milliseconds between ingested instants; lower fast-forwards the game"
            | SimulateArgs.CacheCapacity _ ->
                "the number of instants to cache in memory; higher uses more memory but allows faster scrubbing"

[<RequireQualifiedAccess>]
type public PlayArgs =
    | [<MainCommand; Mandatory>] Names of names: string list
    | Invite of name: string
    | [<Unique>] Seed of seed: int
    | [<Unique>] Pace of milliseconds: int

    interface IArgParserTemplate with
        member this.Usage =
            match this with
            | PlayArgs.Names _ ->
                "one to five human names, none of them an AI's regardless of case; Sage and then naive bots drawn from ten, each under a name of its own that it keeps from game to game, fill the remaining seats"
            | PlayArgs.Invite _ ->
                "a player to invite to a seat from another device, who joins with flip7 join or the web app; repeat for each, up to five players in all"
            | PlayArgs.Seed _ ->
                "seed for the lineup and the cards: with the same names in the same order, a seed deals the same lineup and first cards again; when not given, one is drawn and printed at the end"
            | PlayArgs.Pace _ -> "milliseconds between dealt instants"

[<RequireQualifiedAccess>]
type public JoinArgs =
    | [<MainCommand; Unique>] Invite of invite: string
    | [<Unique>] Pace of milliseconds: int

    interface IArgParserTemplate with
        member this.Usage =
            match this with
            | JoinArgs.Invite _ -> "the invite you were sent, or the link with it; when not given, it is pasted in"
            | JoinArgs.Pace _ -> "milliseconds between dealt instants"

[<RequireQualifiedAccess>]
type public DeleteArgs =
    | [<MainCommand; Unique>] Directory of directory: string

    interface IArgParserTemplate with
        member this.Usage =
            match this with
            | DeleteArgs.Directory _ -> "the directory the games are recorded under; timelines when not given"

[<RequireQualifiedAccess>]
type public ExportArgs =
    | [<MainCommand; Unique>] Directory of directory: string

    interface IArgParserTemplate with
        member this.Usage =
            match this with
            | ExportArgs.Directory _ -> "the directory the games are recorded under; timelines when not given"

[<RequireQualifiedAccess>]
type public ImportArgs =
    | [<MainCommand; Unique>] Zip of zip: string

    interface IArgParserTemplate with
        member this.Usage =
            match this with
            | ImportArgs.Zip _ ->
                "the zip to import games from, such as one export saved; when not given, the zips in the downloads folder are listed to pick from"

[<RequireQualifiedAccess>]
type public InferenceArgs =
    | [<MainCommand; Unique>] Directory of directory: string

    interface IArgParserTemplate with
        member this.Usage =
            match this with
            | InferenceArgs.Directory _ -> "the directory the games are recorded under; timelines when not given"

type public Arguments =
    | [<CliPrefix(CliPrefix.None)>] Replay of ParseResults<ReplayArgs>
    | [<CliPrefix(CliPrefix.None)>] Simulate of ParseResults<SimulateArgs>
    | [<CliPrefix(CliPrefix.None)>] Play of ParseResults<PlayArgs>
    | [<CliPrefix(CliPrefix.None)>] Join of ParseResults<JoinArgs>
    | [<CliPrefix(CliPrefix.None)>] Delete of ParseResults<DeleteArgs>
    | [<CliPrefix(CliPrefix.None)>] Inference of ParseResults<InferenceArgs>
    | [<CliPrefix(CliPrefix.None)>] Export of ParseResults<ExportArgs>
    | [<CliPrefix(CliPrefix.None)>] Import of ParseResults<ImportArgs>

    interface IArgParserTemplate with
        member this.Usage =
            match this with
            | Replay _ -> "replay a previously recorded game"
            | Simulate _ -> "simulate a full game and scrub through it as it unfolds"
            | Play _ -> "play interactively; Sage and naive bots fill the seats the humans leave open"
            | Join _ -> "take a seat at a game another device hosts, from the invite it sent you"
            | Delete _ -> "list the recorded games, with who was seated at each, to delete any of them"
            | Inference _ ->
                "list the recorded games, with who was seated at each and their stats, to read how everyone plays in any of them"
            | Export _ ->
                "list the recorded games, with who was seated at each, to save any of them as a zip in the downloads folder"
            | Import _ ->
                "list the games of a zip, with who was seated at each and whether it is recorded already, to record any of them under timelines"

let private parseSimulatePlayers (simulate: ParseResults<SimulateArgs>) =
    simulate.GetResults <@ SimulateArgs.Player @>
    |> List.map (Simulate.Seat >> Result.defaultWith simulate.Raise)
    |> Simulate.Check
    |> Result.defaultWith simulate.Raise

// Every mode shares the same console lifecycle - cleared and cursor hidden on
// the way in, cleared and cursor restored on the way out, even on a crash - and
// this is the one place the program blocks: every mode is async all the way
// down to here. What a mode returns is handed back once the console is cleared,
// so that anything it has to say outlives the screen
let private withConsole (run: Async<'result>) : 'result =
    Diagnostics.Debug.Assert(
        Console.WindowWidth = 80 && Console.WindowHeight = 24,
        "Console window should be 80x24, please resize it."
    )

    try
        Console.Clear()
        Console.CursorVisible <- false
        let result = Async.RunSynchronously run
        Console.Clear()
        result
    finally
        Console.CursorVisible <- true

[<EntryPoint>]
let main args =
    let parser =
        ArgumentParser.Create<Arguments>(
            programName = "flip7",
            helpTextMessage =
                "With no subcommand, flip7 opens a menu to play, join, simulate or replay a game, run inference on the games recorded under timelines, export some as a zip, import some from one, or delete some.",
            errorHandler = ProcessExiter()
        )

    let results = parser.ParseCommandLine args

    match results.TryGetSubCommand() with
    | Some(Replay replay) ->
        let pace = replay.TryGetResult <@ ReplayArgs.Pace @>
        let cacheCapacity = replay.TryGetResult <@ ReplayArgs.CacheCapacity @>
        let directory =
            replay.GetResult <@ ReplayArgs.Directory @> |> Path.TrimEndingDirectorySeparator

        let root = Path.GetDirectoryName directory
        let game = Path.GetFileName directory
        let host = ConsoleHost.at root
        withConsole (Replay.Run host directory game pace cacheCapacity)
        0
    | Some(Simulate simulate) ->
        let players = parseSimulatePlayers simulate
        let seed = simulate.TryGetResult <@ SimulateArgs.Seed @>
        let pace = simulate.TryGetResult <@ SimulateArgs.Pace @>
        let cacheCapacity = simulate.TryGetResult <@ SimulateArgs.CacheCapacity @>
        withConsole (Simulate.Run ConsoleHost.host players seed pace cacheCapacity)
        0
    | Some(Play play) ->
        let names = play.GetResult <@ PlayArgs.Names @>
        let invited = play.GetResults <@ PlayArgs.Invite @>
        let pace = play.TryGetResult <@ PlayArgs.Pace @>

        let seed =
            play.TryGetResult <@ PlayArgs.Seed @>
            |> Option.defaultWith (fun () -> Random.Shared.Next())

        // The players invited are dealt seats as the people named are, and then
        // sit there as guests
        let seats =
            Play.Lineup (names @ invited) seed
            |> List.map (fun seat ->
                match seat with
                | Play.Seat.Person name when List.contains name invited -> Play.Seat.Guest name
                | seat -> seat
            )
            |> Play.Check
            |> Result.defaultWith play.Raise

        let said, seed = withConsole (Play.Run ConsoleHost.host seats (Some seed) pace)

        said
        @ [
            match seed with
            | Some seed ->
                $"To deal this lineup and its first cards again, pass the same names in the same order and --seed {seed}"
            | None -> ()
        ]
        |> List.iter (printfn "%s")
        0
    | Some(Join join) ->
        let invite = join.TryGetResult <@ JoinArgs.Invite @>
        let pace = join.TryGetResult <@ JoinArgs.Pace @>
        withConsole (Play.Join ConsoleHost.host invite pace) |> List.iter (printfn "%s")
        0
    | Some(Delete delete) ->
        let root = delete.GetResult(DeleteArgs.Directory, defaultValue = "timelines")
        let host = ConsoleHost.at root
        host |> Delete.Run |> withConsole
        0
    | Some(Inference inference) ->
        let root = inference.GetResult(InferenceArgs.Directory, defaultValue = "timelines")
        let host = ConsoleHost.at root
        host |> Inference.Run |> withConsole
        0
    | Some(Export export) ->
        let root = export.GetResult(ExportArgs.Directory, defaultValue = "timelines")
        let host = ConsoleHost.at root
        host |> Export.Run |> withConsole
        0
    | Some(Import import) ->
        let zip = import.TryGetResult <@ ImportArgs.Zip @> |> Option.map Path.GetFullPath
        withConsole (Import.Run ConsoleHost.host zip)
        0
    | None ->
        withConsole (Main.Run ConsoleHost.host None)
        0
