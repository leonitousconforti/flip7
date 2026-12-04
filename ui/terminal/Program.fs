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
    | [<Unique>] Seed of seed: int
    | [<Unique>] Pace of milliseconds: int

    interface IArgParserTemplate with
        member this.Usage =
            match this with
            | PlayArgs.Names _ ->
                "one to five human names, none of them an AI's regardless of case; Sage and then naive bots drawn from ten, each under a name of its own that it keeps from game to game, fill the remaining seats"
            | PlayArgs.Seed _ ->
                "seed for the lineup and the cards: with the same names in the same order, a seed deals the same lineup and first cards again; when not given, one is drawn and printed at the end"
            | PlayArgs.Pace _ -> "milliseconds between dealt instants"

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

[<RequireQualifiedAccess>]
type public BenchmarkArgs =
    | [<MainCommand; ExactlyOnce>] File of file: string
    | [<Unique>] Deals of deals: int
    | [<Unique>] Seed of seed: int

    interface IArgParserTemplate with
        member this.Usage =
            match this with
            | BenchmarkArgs.File _ ->
                "an F# script that defines hitOrStand, a System.Random -> Strategy.HitOrStandDecider, and may define target, a System.Random -> Strategy.TargetDecider, to aim its cards"
            | BenchmarkArgs.Deals _ -> $"how many deals each table plays; {Benchmark.DefaultDeals} when not given"
            | BenchmarkArgs.Seed _ -> "seed for the deals, so the run is reproducible; drawn and shown when not given"

type public Arguments =
    | [<CliPrefix(CliPrefix.None)>] Replay of ParseResults<ReplayArgs>
    | [<CliPrefix(CliPrefix.None)>] Simulate of ParseResults<SimulateArgs>
    | [<CliPrefix(CliPrefix.None)>] Play of ParseResults<PlayArgs>
    | [<CliPrefix(CliPrefix.None)>] Delete of ParseResults<DeleteArgs>
    | [<CliPrefix(CliPrefix.None)>] Inference of ParseResults<InferenceArgs>
    | [<CliPrefix(CliPrefix.None)>] Export of ParseResults<ExportArgs>
    | [<CliPrefix(CliPrefix.None)>] Import of ParseResults<ImportArgs>
    | [<CliPrefix(CliPrefix.None)>] Benchmark of ParseResults<BenchmarkArgs>

    interface IArgParserTemplate with
        member this.Usage =
            match this with
            | Replay _ -> "replay a previously recorded game"
            | Simulate _ -> "simulate a full game and scrub through it as it unfolds"
            | Play _ -> "play interactively; Sage and naive bots fill the seats the humans leave open"
            | Delete _ -> "list the recorded games, with who was seated at each, to delete any of them"
            | Inference _ ->
                "list the recorded games, with who was seated at each and their stats, to read how everyone plays in any of them"
            | Export _ ->
                "list the recorded games, with who was seated at each, to save any of them as a zip in the downloads folder"
            | Import _ ->
                "list the games of a zip, with who was seated at each and whether it is recorded already, to record any of them under timelines"
            | Benchmark _ ->
                "play an F# strategy file at tables of bots, each deal twice from one seed, by the file and then by expected value play, to see how much more often it wins"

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
                "With no subcommand, flip7 opens a menu to play, simulate or replay a game, run inference on the games recorded under timelines, export some as a zip, import some from one, delete some, or benchmark an F# strategy file saved in your downloads.",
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
        let pace = play.TryGetResult <@ PlayArgs.Pace @>

        let seed =
            play.TryGetResult <@ PlayArgs.Seed @>
            |> Option.defaultWith (fun () -> Random.Shared.Next())

        let seats = Play.Lineup names seed |> Play.Check |> Result.defaultWith play.Raise
        let said, seed = withConsole (Play.Run ConsoleHost.host seats (Some seed) pace)

        said
        @ [
            $"To deal this lineup and its first cards again, pass the same names in the same order and --seed {seed}"
        ]
        |> List.iter (printfn "%s")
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
    | Some(Benchmark benchmark) ->
        let path = benchmark.GetResult BenchmarkArgs.File

        let source =
            try
                File.ReadAllText path
            with error ->
                benchmark.Raise $"could not read {path}: {error.Message}"

        let deals = benchmark.TryGetResult BenchmarkArgs.Deals
        let seed = benchmark.TryGetResult BenchmarkArgs.Seed

        if deals |> Option.exists (fun deals -> deals < 1) then
            benchmark.Raise "a table plays at least one deal"

        withConsole (Benchmark.Run ConsoleHost.host (Some(Path.GetFileName path, source)) deals seed)
        0
    | None ->
        withConsole (Main.Run ConsoleHost.host)
        0
