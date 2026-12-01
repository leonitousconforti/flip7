module public Games

open System

open Flip7

type private Model = {
    // The games the host keeps, newest first: None until the listing lands
    Games: string list option
    // Whether the listing is in flight: turning this on is what requests it
    Listing: bool
    // Who was seated at each game whose first instant has been read, in
    // seating order, or why it could not be read. A game's first instant never
    // changes, so this carries from one visit to the list to the next
    Seats: Map<string, Result<string list, string>>
    // The games whose first instants are being read: adding one is what
    // requests its read
    Seating: Set<string>
    // The game the picker sits on, kept by name so that it stays on the same
    // game when the list is read again with newer games above it
    Choice: string option
    // The game picked to replay, which ends the visit to the list
    Picked: string option
    Quit: bool
}

type private Msg =
    | Pressed of ConsoleKey
    | Listed of string list
    | Seated of game: string * seats: Result<string list, string>
    | Tick

type private Effect =
    | ListGames
    | ReadSeats of games: string list

// Nothing in flight and nothing on screen; the first heartbeat requests the
// listing
let private init: Model = {
    Games = None
    Listing = false
    Seats = Map.empty
    Seating = Set.empty
    Choice = None
    Picked = None
    Quit = false
}

// Where the picker sits in the list: on the chosen game while it is listed,
// otherwise on the newest
let private chosen (games: string list) (choice: string option) : int =
    choice
    |> Option.bind (fun game -> List.tryFindIndex ((=) game) games)
    |> Option.defaultValue 0

let private update (msg: Msg) (model: Model) : Model =
    match msg with
    | Tick ->
        if model.Games.IsNone then
            { model with Listing = true }
        else
            model

    | Listed games ->
        let games = List.rev games
        let unread = games |> List.filter (fun game -> not (model.Seats.ContainsKey game))

        {
            model with
                Games = Some games
                Listing = false
                Seating = Set.union model.Seating (Set.ofList unread)
        }

    | Seated(game, seats) -> {
        model with
            Seats = Map.add game seats model.Seats
            Seating = Set.remove game model.Seating
      }

    | Pressed key ->
        let games = defaultArg model.Games []
        let last = List.length games - 1
        let index = chosen games model.Choice
        let pick (index: int) = { model with Choice = Some(List.item index games) }

        match key with
        | ConsoleKey.Q
        | ConsoleKey.Escape -> { model with Quit = true }
        | _ when games.IsEmpty -> model
        // The choice is kept too, so the list comes back on the game replayed
        // even when newer games are listed above it by then
        | ConsoleKey.Enter ->
            let game = List.item index games
            { model with Choice = Some game; Picked = Some game }
        | ConsoleKey.UpArrow -> pick (max 0 (index - 1))
        | ConsoleKey.DownArrow -> pick (min last (index + 1))
        | ConsoleKey.PageUp -> pick (max 0 (index - gameRows))
        | ConsoleKey.PageDown -> pick (min last (index + gameRows))
        | ConsoleKey.Home -> pick 0
        | ConsoleKey.End -> pick last
        | _ -> model

let private effects (before: Model) (after: Model) : Effect list = [
    if after.Listing && not before.Listing then
        ListGames

    // Read in the order listed, so the rows on screen fill in first
    let added = Set.difference after.Seating before.Seating

    if not added.IsEmpty then
        ReadSeats(defaultArg after.Games [] |> List.filter added.Contains)
]

let private viewKey (model: Model) = model.Games, model.Seats, model.Choice

let private view (model: Model) : string =
    match model.Games with
    | Some games -> RenderGames games model.Seats (chosen games model.Choice)
    | None -> ""

/// Lists the games a host keeps, newest first, with who was seated at each, for
/// one to be picked and replayed. Once its replay is quit the list is shown
/// again, read anew, until the list itself is quit. The pace and the cache
/// capacity are each replay's
let public Run (host: Mvu.Host) (pace: int option) (cacheCapacity: int option) : Async<unit> =
    // Who was seated is read off each game's first instant, a few games at a
    // time, and posted game by game as each read lands
    let execute (dispatch: Msg -> unit) (effect: Effect) : unit =
        match effect with
        | ListGames ->
            async {
                let! games = host.Games
                dispatch (Listed games)
            }
            |> Async.Start
        | ReadSeats games ->
            Async.Parallel(
                games
                |> List.map (fun game -> async {
                    let! seats = async {
                        try
                            match! host.Read game 0 with
                            | Ok seated -> return Ok(seated.Players |> List.map (fun player -> player.Name))
                            | Error error -> return Error error.Message
                        with error ->
                            return Error error.Message
                    }

                    dispatch (Seated(game, seats))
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
                ViewKey = viewKey
                View = view
                Quit = fun model -> model.Quit || model.Picked.IsSome
                Key = fun key -> Pressed key.Key
                Tick = Tick
            }

        match model.Picked with
        | Some game ->
            do! Replay.Run host game game pace cacheCapacity

            // Reads still in flight answered the visit that ended, so the next
            // one lists the games again and reads whoever is still unknown
            return!
                visit {
                    model with
                        Games = None
                        Listing = false
                        Seating = Set.empty
                        Picked = None
                }
        | None -> ()
    }

    visit init
