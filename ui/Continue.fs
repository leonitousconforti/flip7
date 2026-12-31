module public Continue

open System

open Flip7

type private Model = {
    // The games the host keeps, newest first, with who was seated at each
    Games: Games.Model
    // Where each game looked at stopped: everyone at it with their points by
    // then, in the order they sit, if it stopped short of its end at a table
    // played here, and otherwise None, as for a game that cannot be read
    Stops: Map<string, Player list option>
    // The games being looked at: adding one is what requests the look
    Looking: Set<string>
    // The game the picker sits on, among those left unfinished, kept by name so
    // that it stays on the same game as more are found around it
    Picker: Select.Model<string>
    // The game to play on once the list is left: setting it is what leaves it
    Continuing: string option
    Quit: bool
}

type private Msg =
    | Pressed of ConsoleKey
    | Listed of Games.Msg
    | Stopped of game: string * stop: Player list option
    | Tick

type private Effect =
    | Listing of Games.Effect
    | LookAt of games: string list

// Nothing in flight and nothing listed; the first heartbeat requests the
// listing
let private init: Model = {
    Games = Games.Empty
    Stops = Map.empty
    Looking = Set.empty
    Picker = Select.Make []
    Continuing = None
    Quit = false
}

// The games found left unfinished, newest first
let private unfinished (model: Model) : string list =
    model.Games.Names
    |> List.filter (fun game -> Map.tryFind game model.Stops |> Option.flatten |> Option.isSome)

// A game is over once a round ends with anyone on 200 points or more
let private over (instant: Instant) : bool =
    instant.Event.IsRoundEnded
    && instant.Players |> List.exists (fun player -> player.FirmScore >= 200u)

// Where a game stopped, read off its first instant, which says who sat where,
// and its last, which says how far it got
let private stopOf (host: Mvu.Host) (game: string) : Async<Player list option> = async {
    let read = host.Persistence.Read game
    let! count = Persistence.CountAsync read

    if count = 0 then
        return None
    else
        match! Persistence.ReadInstantAsync(read 0) with
        | Ok seated when (Play.SeatsOf seated).IsSome ->
            match! Persistence.ReadInstantAsync(read (count - 1)) with
            | Ok last when not (over last) ->
                return
                    seated.Players
                    |> List.choose (fun sitter ->
                        last.Players |> List.tryFind (fun player -> player.Name = sitter.Name)
                    )
                    |> Some
            | _ -> return None
        | _ -> return None
}

let private pressed (key: ConsoleKey) (model: Model) : Model =
    match key with
    | ConsoleKey.Q
    | ConsoleKey.Escape -> { model with Quit = true }
    | ConsoleKey.Enter -> { model with Continuing = Select.Chosen model.Picker }
    | key -> {
        model with
            Picker = Select.Key contentRows key model.Picker
      }

let private update (msg: Msg) (model: Model) : Model =
    match msg with
    // Every game listed is looked at once
    | Tick ->
        let games = Games.Refresh model.Games

        {
            model with
                Games = games
                Looking =
                    games.Names
                    |> List.filter (fun game -> not (model.Stops.ContainsKey game))
                    |> Set.ofList
                    |> Set.union model.Looking
        }

    | Listed msg ->
        let model = { model with Games = Games.Update msg model.Games }
        {
            model with
                Picker = Select.Relist (unfinished model) model.Picker
        }

    | Stopped(game, stop) ->
        let model = {
            model with
                Stops = Map.add game stop model.Stops
                Looking = Set.remove game model.Looking
        }

        {
            model with
                Picker = Select.Relist (unfinished model) model.Picker
        }

    | Pressed key -> pressed key model

// The looks a change asks for, in the order listed, so the rows on screen fill
// in first
let private effects (before: Model) (after: Model) : Effect list = [
    yield! Games.Effects before.Games after.Games |> List.map Listing

    let asked = Set.difference after.Looking before.Looking

    match after.Games.Names |> List.filter asked.Contains with
    | [] -> ()
    | games -> LookAt games
]

let private view (model: Model) : string =
    let stopped =
        Select.Chosen model.Picker
        |> Option.bind (fun game -> Map.tryFind game model.Stops)
        |> Option.flatten
        |> Option.map (fun players ->
            let points =
                players |> List.map (fun player -> $"{player.Name} on {player.FirmScore}pts")
            [ $"""stopped with {String.Join(", ", points)}""" ]
        )
        |> Option.defaultValue []

    let looking =
        model.Games.Names
        |> List.exists (fun game -> not (model.Stops.ContainsKey game))

    match model.Games.Listed with
    | None -> ""
    | Some _ -> RenderUnfinished model.Picker model.Games looking stopped

/// Lists the games a host keeps that were played at a table here and stopped
/// short of their end, newest first, with who was seated at each and, under
/// them, where the one the picker sits on stopped, to pick one and play on from
/// there with Play.Continue. Returns what the game said once it is off the
/// screen, or nothing when the list is left without picking one
let public Run (host: Mvu.Host) (pace: int option) : Async<string list> = async {
    // Each game is looked at as it is listed, a few at a time, and posted as
    // each look lands
    let execute (dispatch: Msg -> unit) (effect: Effect) : unit =
        match effect with
        | Listing effect -> Games.Execute host (Listed >> dispatch) effect
        | LookAt games ->
            Async.Parallel(
                games
                |> List.map (fun game -> async {
                    let! stop = async {
                        try
                            return! stopOf host game
                        with _ ->
                            return None
                    }

                    dispatch (Stopped(game, stop))
                }),
                maxDegreeOfParallelism = Environment.ProcessorCount
            )
            |> Async.Ignore
            |> Async.Start

    let! model, () =
        Mvu.run host {
            Init = init
            Update = update
            Effects = effects
            Execute = execute
            Subscribe = ignore
            ViewKey = id
            View = view
            Quit = fun model -> model.Quit || model.Continuing.IsSome
            Key = fun key -> Pressed key.Key
            Tick = Tick
        }

    match model.Continuing with
    | Some game -> return! Play.Continue host game pace
    | None -> return []
}
