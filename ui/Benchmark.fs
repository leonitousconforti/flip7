module public Benchmark

open System
open System.Threading

open Flip7

// A table a strategy file is measured at: what it is called, and who sits at
// it besides the file for a deal
type private Table = {
    Name: string
    Opponents: int -> (string * Strategy * Targeting) list
}

// Everyone aims spitefully, as anyone does who can see who is winning, but the
// app's bots, who aim at random as they do at a table played here
let private tables: Table list = [
    {
        Name = "heads-up against MEV"
        Opponents = fun _ -> [ "Jack", Strategy.MaximizesExpectedValue, Targeting.PlaysSpitefully ]
    }
    {
        Name = "four of the app's bots"
        Opponents =
            fun deal ->
                let random = Random deal

                Play.Bots
                |> List.sortBy (fun _ -> random.Next())
                |> List.truncate 4
                |> List.map (fun (name, strategy) -> name, strategy, Targeting.ChoosesRandomly)
    }
    {
        Name = "people, caution 8 to 32"
        Opponents =
            fun _ -> [
                for name, caution in [ "Ada", 8u; "Ben", 16u; "Cy", 24u; "Di", 32u ] ->
                    name, Strategy.PlaysLikeAHuman caution, Targeting.PlaysSpitefully
            ]
    }
    {
        Name = "three MEVs"
        Opponents =
            fun _ -> [
                for name in [ "Jack"; "Kim"; "Lou" ] -> name, Strategy.MaximizesExpectedValue, Targeting.PlaysSpitefully
            ]
    }
]

// What a strategy file is compared with, deal by deal: hitting while a hit is
// worth points, aiming spitefully
let private reference =
    Flip7.Benchmark.Plays Strategy.MaximizesExpectedValue Targeting.PlaysSpitefully

/// How many deals each table plays unless told otherwise
let public DefaultDeals = 1000

// The extensions of the files at hand a strategy is read from
let private scripts = [ ".fsx"; ".fs" ]

// How many of a table's deals a game is played in a batch of, whose games are
// posted, averaged, once they are all played. Adding a batch into its table's
// averages takes the program drawing the benchmark longer the more players and
// rounds the table has seen, so adding every deal there would hold the games
// back
let private batchSize = 10

// What a table has played so far: the games the file and the reference played
// there, as TimelineStats averages them, of its batches of deals added in the
// order they were dealt, how many batches that is, and the batches played ahead
// of one still being played, by their place in that order. Averages added up
// in the order the batches happened to finish in could come out a rounding
// error apart from one run to the next
type private Tallied = {
    Measured: uint * TimelineStats.Stats
    Reference: uint * TimelineStats.Stats
    Batches: int
    Ahead: Map<int, (uint * TimelineStats.Stats) * (uint * TimelineStats.Stats)>
}

// Where the benchmark is
[<RequireQualifiedAccess>]
type private Stage =
    // Picking a strategy file among those at hand
    | Picking
    // Reading the file picked, by name
    | Reading of file: string
    // A file given rather than picked, compiled once the first heartbeat lands
    | Given of name: string * source: string
    // Compiling a file, by the name it goes by and its source
    | Compiling of name: string * source: string
    // What went wrong with a file: what the compiler said, or why it could not
    // be read or loaded
    | Failed of name: string * said: string list
    // Playing a file's strategy at the tables
    | Running of StrategyFile.Loaded

type private Model = {
    Stage: Stage
    // The strategy files at hand once they are listed, with the one the picker
    // sits on
    Files: Select.Model<string> option
    // Whether the files are being listed: turning this on is what requests it
    Listing: bool
    // How each table has done so far, by name
    Tallies: Map<string, Tallied>
    // How many deals have been played at any table, thrown on or not
    Played: int
    // How many deals the file threw on, and on the first of them, where and why
    Threw: (int * string) option
    Quit: bool
}

type private Msg =
    | Pressed of ConsoleKey
    | Tick
    | Listed of string list
    | Opened of Result<(string * string) option, string>
    | Compiled of Result<StrategyFile.Loaded, string list>
    | Played of
        table: string *
        batch: int *
        measured: (uint * TimelineStats.Stats) *
        reference: (uint * TimelineStats.Stats)
    | Threw of seed: int * problem: string

type private Effect =
    | List
    | Open of file: string
    | Compile of name: string * source: string
    | Run of StrategyFile.Loaded

let private init (file: (string * string) option) : Model = {
    Stage =
        match file with
        | Some(name, source) -> Stage.Given(name, source)
        | None -> Stage.Picking
    Files = None
    Listing = false
    Tallies = Map.empty
    Played = 0
    Threw = None
    Quit = false
}

// Back to the files at hand, listed afresh, since a file may have come or gone
// meanwhile, or the file given when there is no list to go back to
let private back (given: bool) (model: Model) : Model =
    if given then
        { model with Quit = true }
    else
        {
            model with
                Stage = Stage.Picking
                Files = None
                Listing = false
        }

let private pressed (given: bool) (key: ConsoleKey) (model: Model) : Model =
    match model.Stage, key with
    | Stage.Picking, (ConsoleKey.Q | ConsoleKey.Escape) -> { model with Quit = true }
    | Stage.Picking, ConsoleKey.Enter ->
        match model.Files |> Option.bind Select.Chosen with
        | Some file -> { model with Stage = Stage.Reading file }
        | None -> model
    | Stage.Picking, key -> {
        model with
            Files = model.Files |> Option.map (Select.Key contentRows key)
      }
    | Stage.Running _, (ConsoleKey.Q | ConsoleKey.Escape) -> { model with Quit = true }
    | _, (ConsoleKey.Q | ConsoleKey.Escape) -> back given model
    | _ -> model

let private update (given: bool) (msg: Msg) (model: Model) : Model =
    match msg with
    | Tick ->
        match model.Stage with
        | Stage.Picking when model.Files.IsNone -> { model with Listing = true }
        | Stage.Given(name, source) -> { model with Stage = Stage.Compiling(name, source) }
        | _ -> model

    | Listed files -> {
        model with
            Files = Some(Select.Make files)
            Listing = false
      }

    | Opened opened ->
        match model.Stage, opened with
        | Stage.Reading _, Ok(Some(name, source)) -> { model with Stage = Stage.Compiling(name, source) }
        // The file dialog was closed with nothing chosen
        | Stage.Reading _, Ok None -> back given model
        | Stage.Reading file, Error problem -> { model with Stage = Stage.Failed(file, [ problem ]) }
        | _ -> model

    | Compiled compiled ->
        match model.Stage, compiled with
        | Stage.Compiling _, Ok file -> { model with Stage = Stage.Running file }
        | Stage.Compiling(name, _), Error said -> { model with Stage = Stage.Failed(name, said) }
        | _ -> model

    | Played(table, batch, measured, referenced) ->
        let tallied =
            model.Tallies
            |> Map.tryFind table
            |> Option.defaultValue {
                Measured = (0u, TimelineStats.Empty)
                Reference = (0u, TimelineStats.Empty)
                Batches = 0
                Ahead = Map.empty
            }

        // Adds the batches next in order, as far as they have been played
        let rec merge (tallied: Tallied) : Tallied =
            match tallied.Ahead |> Map.tryFind tallied.Batches with
            | Some(measured, referenced) ->
                merge {
                    Measured = TimelineStats.Aggregate tallied.Measured measured
                    Reference = TimelineStats.Aggregate tallied.Reference referenced
                    Batches = tallied.Batches + 1
                    Ahead = tallied.Ahead |> Map.remove tallied.Batches
                }
            | None -> tallied

        let tallied =
            merge {
                tallied with
                    Ahead = tallied.Ahead |> Map.add batch (measured, referenced)
            }

        {
            model with
                Tallies = model.Tallies |> Map.add table tallied
                Played = model.Played + int (fst measured)
        }

    | Threw(seed, problem) -> {
        model with
            Played = model.Played + 1
            Threw =
                match model.Threw with
                | Some(count, first) -> Some(count + 1, first)
                | None -> Some(1, $"seed {seed}, {problem}")
      }

    | Pressed key -> pressed given key model

let private effects (before: Model) (after: Model) : Effect list = [
    if after.Listing && not before.Listing then
        List

    if after.Stage <> before.Stage then
        match after.Stage with
        | Stage.Reading file -> Open file
        | Stage.Compiling(name, source) -> Compile(name, source)
        | Stage.Running file -> Run file
        | Stage.Picking
        | Stage.Given _
        | Stage.Failed _ -> ()
]

// The message an exception says, unwrapped from the one reflection wraps a
// method's in
let rec private problem (error: exn) : string =
    match error with
    | :? Reflection.TargetInvocationException as error when not (isNull error.InnerException) ->
        problem error.InnerException
    | :? AggregateException as error when error.InnerExceptions.Count = 1 -> problem error.InnerExceptions[0]
    | error -> error.Message

// How many games are played at once: one for each core, short of two of the
// threads the pool may run, so that the program drawing the benchmark always
// has one to run on. The browser's pool runs as many threads as the page
// started workers for and no more, and filled with games, the frames and keys
// would wait for every deal to be played
let private workers () : int =
    let mutable most = 0
    let mutable io = 0
    Threading.ThreadPool.GetMaxThreads(&most, &io)
    max 1 (min Environment.ProcessorCount (most - 2))

// Plays every deal at every table, a few batches at a time, batch by batch so
// that the tables fill together, posting how each batch went
let private play (file: StrategyFile.Loaded) (deals: int) (seed: int) (dispatch: Msg -> unit) : Async<unit> =
    let contender = StrategyFile.Contender file

    [
        for batch in 0 .. (deals - 1) / batchSize do
            for table in tables ->
                async {
                    let first = batch * batchSize
                    let games = ref ((0u, TimelineStats.Empty), (0u, TimelineStats.Empty))

                    for deal in first .. min deals (first + batchSize) - 1 do
                        let opponents = table.Opponents deal

                        // The seat moves round the table from deal to deal, so
                        // no place's advantage falls to either side
                        let place = deal % (opponents.Length + 1)
                        let seed = seed + deal

                        try
                            let! measured, referenced =
                                Flip7.Benchmark.Duel contender reference opponents place seed
                            let measuredSoFar, referencedSoFar = games.Value

                            games.Value <-
                                TimelineStats.Aggregate measuredSoFar (1u, measured),
                                TimelineStats.Aggregate referencedSoFar (1u, referenced)
                        with error ->
                            dispatch (Threw(seed, problem error))

                    let measured, referenced = games.Value
                    dispatch (Played(table.Name, batch, measured, referenced))
                }
    ]
    |> fun batches -> Async.Parallel(batches, workers ())
    |> Async.Ignore

let private execute
    (host: Mvu.Host)
    (deals: int)
    (seed: int)
    (cancellation: CancellationToken)
    (dispatch: Msg -> unit)
    (effect: Effect)
    : unit =
    let start (work: Async<unit>) = Async.Start(work, cancellation)

    match effect with
    | List ->
        start (
            async {
                // Files that cannot be listed are as good as none at hand
                let! files = async {
                    try
                        return! host.Files.Uploads scripts
                    with _ ->
                        return []
                }

                dispatch (Listed files)
            }
        )
    | Open file ->
        start (
            async {
                try
                    let! uploaded = host.Files.Upload scripts file
                    let opened =
                        uploaded |> Option.map (fun (name, bytes) -> name, Mvu.HostFiles.Text bytes)
                    dispatch (Opened(Ok opened))
                with error ->
                    dispatch (Opened(Error(problem error)))
            }
        )
    | Compile(name, source) ->
        start (
            async {
                try
                    match! host.Compiler.Compile name source with
                    | Ok assembly -> dispatch (Compiled(Ok(StrategyFile.Load name assembly)))
                    | Error said -> dispatch (Compiled(Error said))
                with error ->
                    dispatch (Compiled(Error [ problem error ]))
            }
        )
    | Run file -> start (play file deals seed dispatch)

let private viewKey (model: Model) =
    model.Stage,
    model.Files,
    model.Played,
    model.Threw,
    (match model.Stage with
     | Stage.Reading _
     | Stage.Given _
     | Stage.Compiling _ -> Spinner.Spin()
     | _ -> 0L)

let private view (deals: int) (seed: int) (model: Model) : string =
    match model.Stage with
    | Stage.Picking -> RenderStrategies model.Files
    | Stage.Reading file -> RenderCompiling file (Spinner.Spin())
    | Stage.Given(name, _)
    | Stage.Compiling(name, _) -> RenderCompiling name (Spinner.Spin())
    | Stage.Failed(name, said) -> RenderFailed name said
    | Stage.Running file ->
        let rows = [
            for table in tables ->
                let measured, referenced =
                    model.Tallies
                    |> Map.tryFind table.Name
                    |> Option.map (fun tallied -> tallied.Measured, tallied.Reference)
                    |> Option.defaultValue ((0u, TimelineStats.Empty), (0u, TimelineStats.Empty))

                table.Name, (table.Opponents 0).Length + 1, measured, referenced
        ]

        RenderBenchmark file.Name "MEV aiming spitefully" rows model.Played (deals * tables.Length) seed model.Threw

/// Plays an F# strategy file against tables of bots: the file given, by the
/// name it goes by and its source, or else one picked among those the host has
/// at hand, compiled by the host. Every deal is played twice from one seed and
/// with the file's seat at one place, by the file and then by expected value
/// play aiming spitefully, so each table shows how much more often the file
/// wins than the reference does on the very same deals. Each table plays some
/// deals, 1000 unless told otherwise, dealt from a seed, drawn unless given
let public Run (host: Mvu.Host) (file: (string * string) option) (deals: int option) (seed: int option) : Async<unit> =
    async {
        let deals = defaultArg deals DefaultDeals
        let seed = seed |> Option.defaultWith (fun () -> Random.Shared.Next())
        let given = file.IsSome
        use cancellation = new CancellationTokenSource()

        let! _ =
            Mvu.run host {
                Init = init file
                Update = update given
                Effects = effects
                Execute = execute host deals seed cancellation.Token
                Subscribe = ignore
                ViewKey = viewKey
                View = view deals seed
                Quit = fun model -> model.Quit
                Key = fun key -> Pressed key.Key
                Tick = Tick
            }

        // Whatever is still being played or compiled stops once the benchmark
        // is left
        cancellation.Cancel()
    }
