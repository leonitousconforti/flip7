module public Main

open System

open Flip7

// Where the menu leads
type private Screen =
    | Menu
    // The games kept, to pick one to replay
    | Replays
    // The games kept, to pick some to run inference on
    | Inferences
    // A table to seat and play a game at
    | PlayTable
    // A table to seat and simulate a game at
    | SimulateTable

// What runs once a visit to the menu ends, after which the menu is back
type private Next =
    | Replaying of game: string
    | Inferring of games: string list
    | Playing of seats: Play.Seat list
    | Simulating of players: (string * Strategy * Targeting) list

// Who can sit in a seat of a table to play at: a person sits under the name
// typed for the seat
[<RequireQualifiedAccess>]
type private Sitter =
    | Nobody
    | Person
    | Sage
    | Bot of name: string

// How far deleting the game a list's picker sits on has got
type private Deletion =
    // Asked whether to delete it for good
    | Asking of game: string
    // Deleting it: turning this on is what requests it
    | Deleting of game: string
    // Why it could not be deleted, shown until the next key
    | Failed of game: string * problem: string

type private Model = {
    Screen: Screen
    // The option the menu's picker sits on
    Option: int
    // What the last game said once it was over, or what went wrong, shown
    // under the menu
    Notice: string list

    // The games the host keeps, newest first: None until the first listing
    // lands
    Games: string list option
    // Whether the games are listed from before the last thing run, which may
    // have kept another
    Stale: bool
    // Whether the listing is in flight: turning this on is what requests it
    Listing: bool
    // Who was seated at each game whose first instant has been read, in
    // seating order, or why it could not be read. A game's first instant never
    // changes, so this carries from one visit to the menu to the next
    Seats: Map<string, Result<string list, string>>
    // The games whose first instants are being read: adding one is what
    // requests its read
    Seating: Set<string>
    // The game a list's picker sits on, kept by name so that it stays on the
    // same game when the list is read again with newer games above it
    Choice: string option
    // The games picked to run inference on
    Picked: Set<string>
    // The stats of each game picked and read whole, or why it could not be
    // read, carried from one visit to the next
    Stats: Map<string, Result<TimelineStats.Stats, string>>
    // The games picked that are being read whole: adding one is what requests
    // its read
    Counting: Set<string>
    // Where deleting a game has got, while it has a say over the keys
    Deletion: Deletion option

    // The table to play at: who sits in each seat, the name typed for each,
    // and the seat the cursor is on
    Sitters: Sitter list
    PlayNames: string list
    PlaySeat: int

    // The table to simulate a game at: what each seat plays, if anyone sits
    // there, how each aims, the name typed for each, and the field the cursor
    // is on, as a seat and either what it plays, 0, or how it aims, 1
    Strategies: Strategy option list
    Targetings: Targeting list
    SimulateNames: string list
    SimulateField: int * int

    Next: Next option
    Quit: bool
}

type private Msg =
    | Pressed of Mvu.Key
    | Listed of string list
    | Seated of game: string * seats: Result<string list, string>
    | Counted of game: string * stats: Result<TimelineStats.Stats, string>
    | Deleted of game: string * deleted: Result<unit, string>
    | Tick

type private Effect =
    | ListGames
    | ReadSeats of games: string list
    | CountStats of games: string list
    | DeleteGame of game: string

let private seats = 5
let private longestName = 16

let private options = [
    PlayTable, "play a game", "seat people, Sage and bots, then play"
    SimulateTable, "simulate a game", "watch bots play the strategies you pick"
    Replays, "replay a game", "scrub through a game kept here"
    Inferences, "run inference", "read how everyone plays in the games you pick"
]

// Everyone who can sit at a table to play at, in the order the cursor cycles
// through them
let private sitters =
    Sitter.Nobody
    :: Sitter.Person
    :: Sitter.Sage
    :: (Play.Bots |> List.map (fst >> Sitter.Bot))

// What a seat at a table to simulate can play, and how it can aim: every
// candidate inference weighs, and every strategy the bots and the default
// lineup play, kind by kind
let private strategies =
    Inference.DefaultStrategyCandidates
    @ (Play.Bots |> List.map snd)
    @ (Simulate.DefaultLineup |> List.map (fun (_, strategy, _) -> strategy))
    |> List.distinct
    |> List.sort

let private targetings =
    Inference.DefaultTargetingCandidates
    @ (Simulate.DefaultLineup |> List.map (fun (_, _, targeting) -> targeting))
    |> List.distinct
    |> List.sort

// A strategy's or a targeting's kind: what it is written as, less its numbers
let private kindOf (value: 'a) : string = (string value).Split(' ')[0]

// The index of the choice a step lands on, among choices of the given kinds in
// order: the next or previous choice, or with leap, the first of the next or
// previous kind, wrapping around
let private stepped (kinds: string list) (index: int) (step: int) (leap: bool) : int =
    let kinds = Array.ofList kinds

    if not leap then
        (index + step + kinds.Length) % kinds.Length
    else
        let starts =
            [| 0 .. kinds.Length - 1 |]
            |> Array.filter (fun start -> start = 0 || kinds[start - 1] <> kinds[start])

        let kind = starts |> Array.findIndexBack (fun start -> start <= index)
        starts[(kind + step + starts.Length) % starts.Length]

// The text a name keeps once its last character is taken back
let private dropLast (text: string) : string =
    match Globalization.StringInfo.ParseCombiningCharacters text with
    | [||] -> text
    | starts -> text.Substring(0, Array.last starts)

// The character a key types into a name, if it types one
let private typed (key: Mvu.Key) : char option =
    if Char.IsControl key.KeyChar then
        None
    else
        Some key.KeyChar

let private init () : Model =
    // The table to play at starts as the command line seats one: a person,
    // Sage, and bots drawn at random
    let drawn =
        Play.Bots
        |> List.sortBy (fun _ -> Random.Shared.Next())
        |> List.take (seats - 2)
        |> List.map (fst >> Sitter.Bot)

    // The table to simulate at starts as the default lineup, with names ready
    // for the seats it leaves empty
    let lineup = Simulate.DefaultLineup
    let empty = seats - lineup.Length

    {
        Screen = Menu
        Option = 0
        Notice = []
        Games = None
        Stale = false
        Listing = false
        Seats = Map.empty
        Seating = Set.empty
        Choice = None
        Picked = Set.empty
        Stats = Map.empty
        Counting = Set.empty
        Deletion = None
        Sitters = Sitter.Person :: Sitter.Sage :: drawn
        PlayNames = List.replicate seats ""
        PlaySeat = 0
        Strategies =
            (lineup |> List.map (fun (_, strategy, _) -> Some strategy))
            @ List.replicate empty None
        Targetings =
            (lineup |> List.map (fun (_, _, targeting) -> targeting))
            @ List.replicate empty Targeting.ChoosesRandomly
        SimulateNames =
            (lineup |> List.map (fun (name, _, _) -> name))
            @ ([ "Erin"; "Fern"; "Gus"; "Hana"; "Ike" ] |> List.truncate empty)
        SimulateField = 0, 0
        Next = None
        Quit = false
    }

// Where a list's picker sits: on the chosen game while it is listed, otherwise
// on the newest
let private chosen (games: string list) (choice: string option) : int =
    choice
    |> Option.bind (fun game -> List.tryFindIndex ((=) game) games)
    |> Option.defaultValue 0

// Where a list's picker moves for a key, if the key moves it
let private moved (key: ConsoleKey) (index: int) (last: int) : int option =
    match key with
    | ConsoleKey.UpArrow -> Some(max 0 (index - 1))
    | ConsoleKey.DownArrow -> Some(min last (index + 1))
    | ConsoleKey.PageUp -> Some(max 0 (index - contentRows))
    | ConsoleKey.PageDown -> Some(min last (index + contentRows))
    | ConsoleKey.Home -> Some 0
    | ConsoleKey.End -> Some last
    | _ -> None

// The table to play at as seated so far
let private playSeats (model: Model) : Play.Seat list =
    List.zip model.Sitters model.PlayNames
    |> List.choose (fun (sitter, name) ->
        match sitter with
        | Sitter.Nobody -> None
        | Sitter.Person -> Some(Play.Seat.Person name)
        | Sitter.Sage -> Some Play.Seat.Sage
        | Sitter.Bot bot -> Some(Play.Seat.Bot bot)
    )

// The table to simulate at as seated so far
let private simulatePlayers (model: Model) : (string * Strategy * Targeting) list =
    List.zip3 model.SimulateNames model.Strategies model.Targetings
    |> List.choose (fun (name, strategy, targeting) ->
        strategy |> Option.map (fun strategy -> name, strategy, targeting)
    )

// The fields of the table to simulate at, in order: what each seat plays, then
// how it aims if anyone sits there
let private simulateFields (model: Model) : (int * int) list = [
    for seat in 0 .. seats - 1 do
        seat, 0

        if (List.item seat model.Strategies).IsSome then
            seat, 1
]

let private menuKey (key: Mvu.Key) (model: Model) : Model =
    match key.Key with
    | ConsoleKey.Q
    | ConsoleKey.Escape -> { model with Quit = true }
    | ConsoleKey.Enter ->
        let screen, _, _ = List.item model.Option options
        { model with Screen = screen }
    | key ->
        match moved key model.Option (options.Length - 1) with
        | Some option -> { model with Option = option }
        | None -> model

let private replaysKey (key: Mvu.Key) (model: Model) : Model =
    let games = defaultArg model.Games []
    let index = chosen games model.Choice

    match key.Key with
    | ConsoleKey.Q
    | ConsoleKey.Escape -> { model with Screen = Menu }
    | _ when games.IsEmpty -> model
    // The choice is kept too, so the list comes back on the game replayed even
    // when newer games are listed above it by then
    | ConsoleKey.Enter ->
        let game = List.item index games

        {
            model with
                Choice = Some game
                Next = Some(Replaying game)
        }
    | ConsoleKey.D when not model.Listing -> {
        model with
            Deletion = Some(Asking(List.item index games))
      }
    | key ->
        match moved key index (games.Length - 1) with
        | Some index -> { model with Choice = Some(List.item index games) }
        | None -> model

let private inferencesKey (key: Mvu.Key) (model: Model) : Model =
    let games = defaultArg model.Games []
    let index = chosen games model.Choice

    let pick (picked: Set<string>) = { model with Picked = picked }

    match key.Key with
    | ConsoleKey.Q
    | ConsoleKey.Escape -> { model with Screen = Menu }
    | _ when games.IsEmpty -> model
    | ConsoleKey.Spacebar ->
        let game = List.item index games

        if model.Picked.Contains game then
            pick (model.Picked.Remove game)
        else
            pick (model.Picked.Add game)
    | ConsoleKey.A ->
        if games |> List.forall model.Picked.Contains then
            pick Set.empty
        else
            pick (Set.ofList games)
    // With nothing picked, the game the picker sits on is read alone. Either
    // way the games are read in the order they were played
    | ConsoleKey.Enter ->
        let picked =
            if model.Picked.IsEmpty then
                [ List.item index games ]
            else
                games |> List.filter model.Picked.Contains |> List.rev

        {
            model with
                Choice = Some(List.item index games)
                Next = Some(Inferring picked)
        }
    | ConsoleKey.D when not model.Listing -> {
        model with
            Deletion = Some(Asking(List.item index games))
      }
    | key ->
        match moved key index (games.Length - 1) with
        | Some index -> { model with Choice = Some(List.item index games) }
        | None -> model

let private playKey (key: Mvu.Key) (model: Model) : Model =
    let seat = model.PlaySeat
    let sitter = List.item seat model.Sitters
    let name = List.item seat model.PlayNames

    // Sage and each bot sit once at most, so the cycle passes over them while
    // they sit at another seat
    let cycle (step: int) =
        let elsewhere =
            model.Sitters |> List.removeAt seat |> Set.ofList |> Set.remove Sitter.Person

        let rec next (index: int) =
            let index = (index + step + sitters.Length) % sitters.Length
            let sitter = List.item index sitters

            if sitter = Sitter.Nobody || not (elsewhere.Contains sitter) then
                sitter
            else
                next index

        {
            model with
                Sitters = model.Sitters |> List.updateAt seat (next (List.findIndex ((=) sitter) sitters))
        }

    match key.Key, typed key with
    | ConsoleKey.Escape, _ -> { model with Screen = Menu }
    | ConsoleKey.UpArrow, _ -> { model with PlaySeat = max 0 (seat - 1) }
    | ConsoleKey.DownArrow, _ -> { model with PlaySeat = min (seats - 1) (seat + 1) }
    | ConsoleKey.LeftArrow, _ -> cycle -1
    | ConsoleKey.RightArrow, _ -> cycle 1
    | ConsoleKey.Enter, _ ->
        match Play.Check(playSeats model) with
        | Ok seats -> { model with Next = Some(Playing seats) }
        | Error _ -> model
    | ConsoleKey.Backspace, _ when sitter = Sitter.Person -> {
        model with
            PlayNames = model.PlayNames |> List.updateAt seat (dropLast name)
      }
    // Typing at an empty seat seats a person there
    | _, Some character when (sitter = Sitter.Person || sitter = Sitter.Nobody) && name.Length < longestName -> {
        model with
            Sitters = model.Sitters |> List.updateAt seat Sitter.Person
            PlayNames = model.PlayNames |> List.updateAt seat (name + string character)
      }
    | _ -> model

let private simulateKey (key: Mvu.Key) (model: Model) : Model =
    let fields = simulateFields model
    let index = fields |> List.findIndex ((=) model.SimulateField)
    let seat, field = model.SimulateField
    let seated = (List.item seat model.Strategies).IsSome
    let name = List.item seat model.SimulateNames

    let change (step: int) (leap: bool) =
        if field = 0 then
            let choices = None :: (strategies |> List.map Some)

            let kinds = choices |> List.map (Option.map kindOf >> Option.defaultValue "nobody")

            let index =
                choices
                |> List.tryFindIndex ((=) (List.item seat model.Strategies))
                |> Option.defaultValue 0

            {
                model with
                    Strategies =
                        model.Strategies
                        |> List.updateAt seat (List.item (stepped kinds index step leap) choices)
            }
        else
            let index =
                targetings
                |> List.tryFindIndex ((=) (List.item seat model.Targetings))
                |> Option.defaultValue 0

            {
                model with
                    Targetings =
                        model.Targetings
                        |> List.updateAt
                            seat
                            (List.item (stepped (List.map kindOf targetings) index step leap) targetings)
            }

    match key.Key, typed key with
    | ConsoleKey.Escape, _ -> { model with Screen = Menu }
    | ConsoleKey.UpArrow, _ -> {
        model with
            SimulateField = List.item (max 0 (index - 1)) fields
      }
    | ConsoleKey.DownArrow, _ -> {
        model with
            SimulateField = List.item (min (fields.Length - 1) (index + 1)) fields
      }
    | ConsoleKey.LeftArrow, _ -> change -1 false
    | ConsoleKey.RightArrow, _ -> change 1 false
    | ConsoleKey.PageUp, _ -> change -1 true
    | ConsoleKey.PageDown, _ -> change 1 true
    | ConsoleKey.Enter, _ ->
        match Simulate.Check(simulatePlayers model) with
        | Ok players -> { model with Next = Some(Simulating players) }
        | Error _ -> model
    | ConsoleKey.Backspace, _ when seated -> {
        model with
            SimulateNames = model.SimulateNames |> List.updateAt seat (dropLast name)
      }
    | _, Some character when seated && name.Length < longestName -> {
        model with
            SimulateNames = model.SimulateNames |> List.updateAt seat (name + string character)
      }
    | _ -> model

let private update (msg: Msg) (model: Model) : Model =
    match msg with
    | Tick ->
        let listed = model.Screen = Replays || model.Screen = Inferences

        // A game picked is read whole, once, for its stats, and read again
        // if its read was in flight when a visit ended
        let unread =
            model.Picked
            |> Set.filter (fun game -> not (model.Stats.ContainsKey game || model.Counting.Contains game))

        {
            model with
                Listing = model.Listing || listed && (model.Games.IsNone || model.Stale)
                Counting = Set.union model.Counting unread
        }

    | Listed games ->
        let games = List.rev games
        let unread = games |> List.filter (fun game -> not (model.Seats.ContainsKey game))

        {
            model with
                Games = Some games
                Stale = false
                Listing = false
                Seating = Set.union model.Seating (Set.ofList unread)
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

    // The picker moves to the game listed after the one deleted, or before it
    // when it was listed last
    | Deleted(game, Ok()) ->
        let games = defaultArg model.Games []
        let index = games |> List.tryFindIndex ((=) game) |> Option.defaultValue 0
        let games = games |> List.filter ((<>) game)

        {
            model with
                Games = model.Games |> Option.map (fun _ -> games)
                Seats = Map.remove game model.Seats
                Picked = Set.remove game model.Picked
                Stats = Map.remove game model.Stats
                Choice = List.tryItem (min index (games.Length - 1)) games
                Deletion = None
        }

    | Deleted(game, Error problem) -> { model with Deletion = Some(Failed(game, problem)) }

    // Only y deletes the game asked about, and no key does anything else
    // until it is deleted or a key has been pressed on what went wrong
    | Pressed key when model.Deletion.IsSome ->
        match model.Deletion with
        | Some(Asking game) when key.Key = ConsoleKey.Y -> { model with Deletion = Some(Deleting game) }
        | Some(Deleting _) -> model
        | _ -> { model with Deletion = None }

    | Pressed key ->
        match model.Screen with
        | Menu -> menuKey key model
        | Replays -> replaysKey key model
        | Inferences -> inferencesKey key model
        | PlayTable -> playKey key model
        | SimulateTable -> simulateKey key model

let private effects (before: Model) (after: Model) : Effect list = [
    if after.Listing && not before.Listing then
        ListGames

    // Read in the order listed, so the rows on screen fill in first
    let listed = defaultArg after.Games []
    let seating = Set.difference after.Seating before.Seating

    if not seating.IsEmpty then
        ReadSeats(listed |> List.filter seating.Contains)

    let counting = Set.difference after.Counting before.Counting

    if not counting.IsEmpty then
        CountStats(listed |> List.filter counting.Contains)

    match after.Deletion with
    | Some(Deleting game) when before.Deletion <> after.Deletion -> DeleteGame game
    | _ -> ()
]

let private viewPlayTable (model: Model) : string =
    let lines = [
        for seat in 0 .. seats - 1 do
            let name = List.item seat model.PlayNames
            let typing = if seat = model.PlaySeat then "_" else ""
            let label = $"seat {seat + 1}   "
            let indent = String.replicate label.Length " "

            match List.item seat model.Sitters with
            | Sitter.Nobody -> yield! [ $"{label}nobody"; ""; "" ]
            | Sitter.Person -> yield! [ $"{label}{name}{typing}"; $"{indent}a person, asked at each turn"; "" ]
            | Sitter.Sage -> yield! [ $"{label}Sage"; $"{indent}reads everyone from the games played here"; "" ]
            | Sitter.Bot bot ->
                let strategy = Play.Bots |> List.find (fst >> (=) bot) |> snd
                yield! [ $"{label}{bot}"; $"{indent}a bot playing {strategy}, aiming at random"; "" ]
    ]

    let seated = playSeats model

    let problem =
        match Play.Check seated with
        | Ok _ -> None
        | Error problem -> Some problem

    RenderSeating
        ("play: seat the table", $"{seated.Length} seated")
        "type a person's name, or choose who else sits in each seat"
        lines
        (model.PlaySeat * 3)
        problem
        "[↕] seat   [↔] who sits   [type] name   [enter] play   [esc] back"

let private viewSimulateTable (model: Model) : string =
    let current, field = model.SimulateField

    let lines = [
        for seat in 0 .. seats - 1 do
            let name = List.item seat model.SimulateNames
            let typing = if seat = current then "_" else ""
            let label = $"seat {seat + 1}   "
            let indent = String.replicate (label.Length + longestName + 3) " "

            match List.item seat model.Strategies with
            | None -> yield! [ $"{label}nobody"; ""; "" ]
            | Some strategy ->
                yield! [
                    $"{label}{padRight (longestName + 3) (name + typing)}plays {strategy}"
                    $"{indent}aims {List.item seat model.Targetings}"
                    ""
                ]
    ]

    let players = simulatePlayers model

    let problem =
        match Simulate.Check players with
        | Ok _ -> None
        | Error problem -> Some problem

    RenderSeating
        ("simulate: seat the table", $"{players.Length} seated")
        "name each player and choose how they play and aim"
        lines
        (current * 3 + field)
        problem
        "[↕] move   [↔] change   [pgup/pgdn] kind   [type] name   [enter] go   [esc] back"

let private view (model: Model) : string =
    let prompt =
        match model.Deletion with
        | Some(Asking game) -> Some($"delete {game} for good?", "[y] delete it   [any other key] keep it")
        | Some(Deleting game) -> Some($"deleting {game}…", "")
        | Some(Failed(game, problem)) -> Some($"{game} could not be deleted: {problem}", "[any key] go on")
        | None -> None

    match model.Screen, model.Games with
    | Menu, _ ->
        RenderMenu (options |> List.map (fun (_, label, description) -> label, description)) model.Option model.Notice
    | Replays, Some games -> RenderGames games model.Seats (chosen games model.Choice) prompt
    | Inferences, Some games ->
        let picked = games |> List.filter model.Picked.Contains
        let found = picked |> List.map (fun game -> Map.tryFind game model.Stats)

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

        RenderPicks games model.Seats (chosen games model.Choice) (Set.ofList picked) stats reading unreadable prompt
    | (Replays | Inferences), None -> ""
    | PlayTable, _ -> viewPlayTable model
    | SimulateTable, _ -> viewSimulateTable model

/// The menu, where everything starts: play a game at a table seated with
/// people, Sage and bots, simulate one at a table of bots playing the
/// strategies picked, replay a game the host keeps, or run inference on some of
/// them, to read how everyone plays. Picking games shows who was seated at each
/// and, for the games picked for inference, their stats, and either list
/// deletes a game once asked to and told yes. Once a game or the inference is
/// quit, the menu is back where it led to it, until the menu itself is quit.
/// The pace and the cache capacity are each game's and replay's
let public Run (host: Mvu.Host) (pace: int option) (cacheCapacity: int option) : Async<unit> =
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
        | DeleteGame game ->
            async {
                let! deleted = async {
                    try
                        do! host.Delete game
                        return Ok()
                    with error ->
                        return Error error.Message
                }

                dispatch (Deleted(game, deleted))
            }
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
                Quit = fun model -> model.Quit || model.Next.IsSome
                Key = Pressed
                Tick = Tick
            }

        match model.Next with
        | None -> ()
        | Some next ->
            let! ran = async {
                try
                    match next with
                    | Replaying game ->
                        do! Replay.Run host game game pace cacheCapacity
                        return Ok []
                    | Inferring games ->
                        do! Infer.Run host games
                        return Ok []
                    | Simulating players ->
                        do! Simulate.Run host players None pace cacheCapacity
                        return Ok []
                    | Playing seats ->
                        let! said, _ = Play.Run host seats None pace
                        return Ok said
                with error ->
                    return Error error.Message
            }

            // A game run may have kept another, so the games are listed again,
            // and reads still in flight answered the visit that ended, so
            // whatever they were reading is read again. A game played or
            // simulated, or anything that went wrong, comes back to the menu
            let back = {
                model with
                    Next = None
                    Stale = true
                    Listing = false
                    Seating = Set.empty
                    Counting = Set.empty
            }

            match ran, next with
            | Ok said, Playing _ -> return! visit { back with Screen = Menu; Notice = said }
            | Ok _, Simulating _ -> return! visit { back with Screen = Menu }
            | Ok _, _ -> return! visit back
            | Error problem, _ -> return! visit { back with Screen = Menu; Notice = [ problem ] }
    }

    visit (init ())
