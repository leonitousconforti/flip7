module public Infer

open System

open Flip7

// What inference makes of everyone seated at the games read
type private Read = {
    // Each player, most decisions first: what inference makes of them, if they
    // were seen deciding or aiming at all, and what they were seated declaring
    // they play, other than as a person or as Sage
    Players: (string * PlayerModel option * string list) list
    // How many of the games could not be read, and are left out
    Unread: int
}

type private Model = {
    // Whether the games are being read and studied: turning this on is what
    // requests it
    Studying: bool
    // What came of it, or why it failed
    Read: Result<Read, string> option
    // The player the detail is about
    Choice: int
    Quit: bool
}

type private Msg =
    | Pressed of ConsoleKey
    | Studied of Result<Read, string>
    | Tick

type private Effect = | Study

// Nothing in flight and nothing on screen; the first heartbeat requests the
// study
let private init: Model = { Studying = false; Read = None; Choice = 0; Quit = false }

let private update (msg: Msg) (model: Model) : Model =
    match msg with
    | Tick ->
        if model.Read.IsNone then
            { model with Studying = true }
        else
            model

    | Studied read -> { model with Read = Some read; Studying = false }

    | Pressed key ->
        let last =
            match model.Read with
            | Some(Ok read) -> read.Players.Length - 1
            | _ -> 0

        let pick (choice: int) = { model with Choice = max 0 (min last choice) }

        match key with
        | ConsoleKey.Q
        | ConsoleKey.Escape -> { model with Quit = true }
        | ConsoleKey.UpArrow -> pick (model.Choice - 1)
        | ConsoleKey.DownArrow -> pick (model.Choice + 1)
        | ConsoleKey.PageUp -> pick (model.Choice - 5)
        | ConsoleKey.PageDown -> pick (model.Choice + 5)
        | ConsoleKey.Home -> pick 0
        | ConsoleKey.End -> pick last
        | _ -> model

let private effects (before: Model) (after: Model) : Effect list = [
    if after.Studying && not before.Studying then
        Study
]

// Heartbeats since the clock started, which turn the spinner
let private spin () : int64 =
    Environment.TickCount64 / int64 Mvu.pollMilliseconds

let private viewKey (model: Model) =
    model.Read, model.Choice, (if model.Read.IsNone then spin () else 0L)

let private view (games: int) (model: Model) : string =
    match model.Read with
    | None -> RenderStudying games None (spin ())
    | Some(Error failure) -> RenderStudying games (Some failure) 0L
    | Some(Ok read) -> RenderInference games read.Players read.Unread model.Choice

/// Shows what inference makes of everyone seated at some games a host keeps,
/// given in the order they were played: each game is read whole and studied as
/// Sage studies the games played before its own, and each player's most likely
/// strategies and targetings are shown beside what they were seated declaring,
/// if anything. A game that cannot be read is left out
let public Run (host: Mvu.Host) (games: string list) : Async<unit> = async {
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
