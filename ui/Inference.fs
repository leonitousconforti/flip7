module public Inference

open System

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

        // The players page five at a time, as many as are listed at once
        | Pressed key ->
            match key with
            | ConsoleKey.Q
            | ConsoleKey.Escape -> { model with Quit = true }
            | key -> { model with Players = Select.Key 5 key model.Players }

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
                        let! games =
                            Async.Parallel(
                                games
                                |> List.map (fun game -> async {
                                    try
                                        let! instants = host.ReadGame game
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

                        dispatch (Studied(Ok { Players = players; Unread = games.Length - read.Length }))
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
    // The games the host keeps, newest first, with those picked and the one
    // the picker sits on: None until the listing lands
    Games: MultiSelect.Model<string> option
    // Whether the listing is in flight: turning this on is what requests it
    Listing: bool
    // Who was seated at each game whose first instant has been read, in seating
    // order, or why it could not be read. A game's first instant never changes,
    // so this carries from one visit to the list to the next
    Seats: Map<string, Result<string list, string>>
    // The games whose first instants are being read: adding one is what
    // requests its read
    Seating: Set<string>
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
    | Listed of string list
    | Seated of game: string * seats: Result<string list, string>
    | Counted of game: string * stats: Result<TimelineStats.Stats, string>
    | Tick

type private Effect =
    | ListGames
    | ReadSeats of games: string list
    | CountStats of games: string list

// Nothing in flight and nothing listed; the first heartbeat requests the
// listing
let private init: Model = {
    Games = None
    Listing = false
    Seats = Map.empty
    Seating = Set.empty
    Stats = Map.empty
    Counting = Set.empty
    Reading = None
    Quit = false
}

let private pressed (key: ConsoleKey) (model: Model) : Model =
    match key, model.Games with
    | ConsoleKey.Q, _
    | ConsoleKey.Escape, _ -> { model with Quit = true }
    // With nothing picked, the game the picker sits on is read alone. Either
    // way the games are read in the order they were played
    | ConsoleKey.Enter, Some games ->
        match MultiSelect.Picks games with
        | [] -> model
        | picked -> { model with Reading = Some(List.rev picked) }
    | key, Some games -> {
        model with
            Games = Some(MultiSelect.Key contentRows key games)
      }
    | _, None -> model

let private update (msg: Msg) (model: Model) : Model =
    match msg with
    // Who sat at each game listed is read once, and each game picked is read
    // whole for its stats once, and read again if its read was in flight when a
    // visit ended
    | Tick ->
        let games = model.Games |> Option.map (fun games -> games.Select.Items)

        let unseated =
            defaultArg games []
            |> List.filter (fun game -> not (model.Seats.ContainsKey game || model.Seating.Contains game))

        let uncounted =
            model.Games
            |> Option.map (fun games -> games.Picked)
            |> Option.defaultValue Set.empty
            |> Set.filter (fun game -> not (model.Stats.ContainsKey game || model.Counting.Contains game))

        {
            model with
                Listing = model.Listing || model.Games.IsNone
                Seating = Set.union model.Seating (Set.ofList unseated)
                Counting = Set.union model.Counting uncounted
        }

    | Listed games -> {
        model with
            Games = Some(MultiSelect.Make(List.rev games))
            Listing = false
      }

    | Seated(game, seats) -> {
        model with
            Seats = Map.add game seats model.Seats
            Seating = Set.remove game model.Seating
      }

    | Counted(game, stats) -> {
        model with
            Stats = Map.add game stats model.Stats
            Counting = Set.remove game model.Counting
      }

    | Pressed key -> pressed key model

let private effects (before: Model) (after: Model) : Effect list = [
    if after.Listing && not before.Listing then
        ListGames

    // Read in the order listed, so the rows on screen fill in first
    let listed =
        after.Games
        |> Option.map (fun games -> games.Select.Items)
        |> Option.defaultValue []
    let seating = Set.difference after.Seating before.Seating

    if not seating.IsEmpty then
        ReadSeats(listed |> List.filter seating.Contains)

    let counting = Set.difference after.Counting before.Counting

    if not counting.IsEmpty then
        CountStats(listed |> List.filter counting.Contains)
]

let private view (model: Model) : string =
    match model.Games with
    | None -> ""
    | Some games ->
        let found =
            games.Select.Items
            |> List.filter games.Picked.Contains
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

        RenderPicks games model.Seats stats reading unreadable

/// Lists the games a host keeps, newest first, with who was seated at each, to
/// pick some and read how everyone plays in them: space picks a game, a picks
/// them all, and the stats of the games picked show below the list. Enter reads
/// the games picked, or the one the picker sits on when none are, and studies
/// them as Sage studies the games played before its own, to show each player's
/// most likely strategies and targetings beside what they were seated
/// declaring, if anything. Quitting that comes back to the list
let public Run (host: Mvu.Host) : Async<unit> =
    // Who was seated is read off each game's first instant, and the stats off
    // the whole game, a few games at a time, and posted game by game as each
    // read lands
    let execute (dispatch: Msg -> unit) (effect: Effect) : unit =
        let each (games: string list) (read: string -> Async<unit>) =
            Async.Parallel(games |> List.map read, maxDegreeOfParallelism = Environment.ProcessorCount)
            |> Async.Ignore
            |> Async.Start

        match effect with
        | ListGames ->
            async {
                let! games = host.Games
                dispatch (Listed games)
            }
            |> Async.Start
        | ReadSeats games ->
            each
                games
                (fun game -> async {
                    let! seats = async {
                        try
                            match! host.Read game 0 with
                            | Ok seated -> return Ok(seated.Players |> List.map (fun player -> player.Name))
                            | Error error -> return Error error.Message
                        with error ->
                            return Error error.Message
                    }

                    dispatch (Seated(game, seats))
                })
        | CountStats games ->
            each
                games
                (fun game -> async {
                    let! stats = async {
                        try
                            let! instants = host.ReadGame game
                            return Ok(List.fold TimelineStats.Update TimelineStats.Empty instants)
                        with error ->
                            return Error error.Message
                    }

                    dispatch (Counted(game, stats))
                })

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

            // Reads still in flight answered the visit that ended, so whatever
            // they were reading is read again
            return!
                visit {
                    model with
                        Reading = None
                        Seating = Set.empty
                        Counting = Set.empty
                }
    }

    visit init
