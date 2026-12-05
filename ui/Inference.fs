module public Inference

open System

open FSharp.Control

open Flip7

// The page that reads some games and shows what inference makes of everyone
// seated at them, which the list of games opens
module private Reading =

    // What inference makes of everyone seated at the games read
    type Read = {
        // Each player, most decisions first: what inference makes of them, if
        // they were seen deciding or aiming at all, and what they were seated
        // declaring they play, other than as a person or as Sage
        Players: (string * PlayerModel option * string list) list
        // How many of the games could not be read, and are left out
        Unread: int
    }

    type Model = {
        // Whether the games are being read and studied: turning this on is what
        // requests it
        Studying: bool
        // What came of it, or why it failed
        Read: Result<Read, string> option
        // The players read, by name, with the one the detail is about chosen
        Players: Select.Model<string>
        Quit: bool
    }

    type Msg =
        | Pressed of ConsoleKey
        | Studied of Result<Read, string>
        | Tick

    type Effect = | Study

    // Nothing in flight and nothing on screen; the first heartbeat requests the
    // study
    let init: Model = {
        Studying = false
        Read = None
        Players = Select.Make []
        Quit = false
    }

    let update (msg: Msg) (model: Model) : Model =
        match msg with
        | Tick ->
            if model.Read.IsNone then
                { model with Studying = true }
            else
                model

        | Studied read ->
            let players =
                match read with
                | Ok read -> read.Players |> List.map (fun (name, _, _) -> name)
                | Error _ -> []

            {
                model with
                    Read = Some read
                    Studying = false
                    Players = Select.Make players
            }

        // The players page as many at a time as are listed at once
        | Pressed key ->
            match key with
            | ConsoleKey.Q
            | ConsoleKey.Escape -> { model with Quit = true }
            | key -> {
                model with
                    Players = Select.Key inferenceRows key model.Players
              }

    let effects (before: Model) (after: Model) : Effect list = [
        if after.Studying && not before.Studying then
            Study
    ]

    let viewKey (model: Model) =
        model.Read, model.Players, (if model.Read.IsNone then Spinner.Spin() else 0L)

    let view (games: int) (model: Model) : string =
        match model.Read with
        | None -> RenderStudying games None (Spinner.Spin())
        | Some(Error failure) -> RenderStudying games (Some failure) 0L
        | Some(Ok read) -> RenderInference games read.Players read.Unread (Select.Index model.Players)

    // Reads each game whole, a few at a time, leaving out those that cannot be
    // read, and studies them in the order given
    let infer (host: Mvu.Host) (games: string list) : Async<Read> = async {
        let! games =
            Async.Parallel(
                games
                |> List.map (fun game -> async {
                    try
                        let! instants =
                            Persistence.ReadTimeline(host.Persistence.Read game) |> AsyncSeq.toListAsync
                        return game, instants
                    with _ ->
                        return game, []
                }),
                maxDegreeOfParallelism = Environment.ProcessorCount
            )

        let read = games |> Array.filter (fun (_, instants) -> not instants.IsEmpty)
        let! study = Play.StudyOf read

        // Everyone seated, newest game first, as they sat
        let seated =
            read
            |> Array.rev
            |> Array.toList
            |> List.collect (fun (_, instants) -> (List.head instants).Players)

        let declared (name: string) : string list =
            seated
            |> List.filter (fun player -> player.Name = name)
            |> List.map (fun player ->
                [
                    if not player.Strategy.IsCustom then
                        string player.Strategy
                    if not player.Targeting.IsChoosesExternally then
                        string player.Targeting
                ]
                |> String.concat ", "
            )
            |> List.filter (fun declared -> declared <> "")
            |> List.distinct

        let players =
            seated
            |> List.map (fun player -> player.Name)
            |> List.distinct
            |> List.map (fun name -> name, Study.ModelOf study name, declared name)
            |> List.sortByDescending (fun (_, model, _) ->
                model |> Option.map (fun model -> model.Observations) |> Option.defaultValue -1
            )

        return { Players = players; Unread = games.Length - read.Length }
    }

    /// Shows what inference makes of everyone seated at some games a host
    /// keeps, given in the order they were played: each game is read whole and
    /// studied as Sage studies the games played before its own, and each
    /// player's most likely strategies and targetings are shown beside what
    /// they were seated declaring, if anything. A game that cannot be read is
    /// left out
    let Run (host: Mvu.Host) (games: string list) : Async<unit> = async {
        let execute (dispatch: Msg -> unit) (effect: Effect) : unit =
            match effect with
            | Study ->
                async {
                    try
                        let! read = infer host games
                        dispatch (Studied(Ok read))
                    with error ->
                        dispatch (Studied(Error error.Message))
                }
                |> Async.Start

        do!
            Mvu.run host {
                Init = init
                Update = update
                Effects = effects
                Execute = execute
                Subscribe = ignore
                ViewKey = viewKey
                View = view games.Length
                Quit = fun model -> model.Quit
                Key = fun key -> Pressed key.Key
                Tick = Tick
            }
            |> Async.Ignore
    }

// The games the host keeps, to pick some to run inference on
type private Model = {
    // The games the host keeps, newest first, with who was seated at each,
    // carried from one visit to the list to the next
    Games: Games.Model
    // The games picked and the one the picker sits on
    Picker: MultiSelect.Model<string>
    // The stats of each game picked and read whole, or why it could not be
    // read, carried from one visit to the next
    Stats: Map<string, Result<TimelineStats.Stats, string>>
    // The games picked that are being read whole: adding one is what requests
    // its read
    Counting: Set<string>
    // The games to read once the list is left: setting them is what leaves it
    Reading: string list option
    Quit: bool
}

type private Msg =
    | Pressed of ConsoleKey
    | Listed of Games.Msg
    | Counted of game: string * stats: Result<TimelineStats.Stats, string>
    | Tick

type private Effect =
    | Listing of Games.Effect
    | CountStats of games: string list

// Nothing in flight and nothing listed; the first heartbeat requests the
// listing
let private init: Model = {
    Games = Games.Empty
    Picker = MultiSelect.Make []
    Stats = Map.empty
    Counting = Set.empty
    Reading = None
    Quit = false
}

let private pressed (key: ConsoleKey) (model: Model) : Model =
    match key with
    | ConsoleKey.Q
    | ConsoleKey.Escape -> { model with Quit = true }
    // With nothing picked, the game the picker sits on is read alone. Either
    // way the games are read in the order they were played
    | ConsoleKey.Enter ->
        match MultiSelect.Picks model.Picker with
        | [] -> model
        | picked -> { model with Reading = Some(List.rev picked) }
    | key -> {
        model with
            Picker = MultiSelect.Key pickRows key model.Picker
      }

let private update (msg: Msg) (model: Model) : Model =
    match msg with
    // Each game picked is read whole for its stats once, and read again if its
    // read was in flight when a visit ended
    | Tick ->
        let uncounted =
            model.Picker.Picked
            |> Set.filter (fun game -> not (model.Stats.ContainsKey game || model.Counting.Contains game))

        {
            model with
                Games = Games.Refresh model.Games
                Counting = Set.union model.Counting uncounted
        }

    | Listed msg ->
        let games = Games.Update msg model.Games

        {
            model with
                Games = games
                Picker = MultiSelect.Relist games.Names model.Picker
        }

    | Counted(game, stats) -> {
        model with
            Stats = Map.add game stats model.Stats
            Counting = Set.remove game model.Counting
      }

    | Pressed key -> pressed key model

let private effects (before: Model) (after: Model) : Effect list = [
    yield! Games.Effects before.Games after.Games |> List.map Listing

    // Counted in the order listed, as the seats are read
    let counting = Set.difference after.Counting before.Counting

    if not counting.IsEmpty then
        CountStats(after.Games.Names |> List.filter counting.Contains)
]

let private view (model: Model) : string =
    match model.Games.Listed with
    | None -> ""
    | Some games ->
        let found =
            games
            |> List.filter model.Picker.Picked.Contains
            |> List.map (fun game -> Map.tryFind game model.Stats)

        let stats =
            found
            |> List.choose (fun stats ->
                match stats with
                | Some(Ok stats) -> Some stats
                | _ -> None
            )
            |> List.fold (fun total stats -> TimelineStats.Aggregate total (1u, stats)) (0u, TimelineStats.Empty)

        let reading = found |> List.filter Option.isNone |> List.length

        let unreadable =
            found
            |> List.filter (fun stats ->
                match stats with
                | Some(Error _) -> true
                | _ -> false
            )
            |> List.length

        RenderPicks model.Picker model.Games stats reading unreadable

/// Lists the games a host keeps, newest first, with who was seated at each, to
/// pick some and read how everyone plays in them: space picks a game, a picks
/// them all, and the stats of the games picked show below the list. Enter reads
/// the games picked, or the one the picker sits on when none are, and studies
/// them as Sage studies the games played before its own, to show each player's
/// most likely strategies and targetings beside what they were seated
/// declaring, if anything. Quitting that comes back to the list
let public Run (host: Mvu.Host) : Async<unit> =
    // The stats are read off each whole game, a few games at a time, and
    // posted game by game as each read lands
    let execute (dispatch: Msg -> unit) (effect: Effect) : unit =
        match effect with
        | Listing effect -> Games.Execute host (Listed >> dispatch) effect
        | CountStats games ->
            Async.Parallel(
                games
                |> List.map (fun game -> async {
                    let! stats = async {
                        try
                            match! Persistence.ReadTimeline(host.Persistence.Read game) |> AsyncSeq.toListAsync with
                            // Inference leaves out a game with no instant kept,
                            // and so do the stats
                            | [] -> return Error "no instant of it is kept"
                            | instants -> return Ok(List.fold TimelineStats.Update TimelineStats.Empty instants)
                        with error ->
                            return Error error.Message
                    }

                    dispatch (Counted(game, stats))
                }),
                maxDegreeOfParallelism = Environment.ProcessorCount
            )
            |> Async.Ignore
            |> Async.Start

    let rec visit (model: Model) : Async<unit> = async {
        let! model, () =
            Mvu.run host {
                Init = model
                Update = update
                Effects = effects
                Execute = execute
                Subscribe = ignore
                ViewKey = id
                View = view
                Quit = fun model -> model.Quit || model.Reading.IsSome
                Key = fun key -> Pressed key.Key
                Tick = Tick
            }

        match model.Reading with
        | None -> ()
        | Some games ->
            do! Reading.Run host games

            // Another game may have been kept meanwhile, so the games are
            // listed again, and reads still in flight answered the visit that
            // ended, so whatever they were reading is read again
            return!
                visit {
                    model with
                        Reading = None
                        Games = Games.Abandon model.Games
                        Counting = Set.empty
                }
    }

    visit init
