module public ReplayList

open System

type private Model = {
    // The games the host keeps, newest first, with the one the picker sits on,
    // kept by name so that it stays on the same game when the list is read
    // again with newer games above it: None until the first listing lands
    Games: Select.Model<string> option
    // Whether the games are listed from before the last replay, since when
    // another game may have been kept
    Stale: bool
    // Whether the listing is in flight: turning this on is what requests it
    Listing: bool
    // Who was seated at each game, carried from one visit to the list to the
    // next
    Seats: Seats.Model
    // The game to replay once the list is left: setting it is what leaves it
    Replaying: string option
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

// Nothing in flight and nothing listed; the first heartbeat requests the
// listing
let private init: Model = {
    Games = None
    Stale = false
    Listing = false
    Seats = Seats.Empty
    Replaying = None
    Quit = false
}

let private pressed (key: ConsoleKey) (model: Model) : Model =
    match key, model.Games with
    | ConsoleKey.Q, _
    | ConsoleKey.Escape, _ -> { model with Quit = true }
    // The choice is kept too, so the list comes back on the game replayed even
    // when newer games are listed above it by then
    | ConsoleKey.Enter, Some games ->
        match Select.Chosen games with
        | Some game -> {
            model with
                Games = Some { games with Choice = Some game }
                Replaying = Some game
          }
        | None -> model
    | key, Some games -> {
        model with
            Games = Some(Select.Key contentRows key games)
      }
    | _, None -> model

let private update (msg: Msg) (model: Model) : Model =
    match msg with
    | Tick -> {
        model with
            Listing = model.Listing || model.Games.IsNone || model.Stale
      }

    | Listed games ->
        let games = List.rev games

        {
            model with
                Games =
                    model.Games
                    |> Option.map (Select.Relist games)
                    |> Option.defaultWith (fun () -> Select.Make games)
                    |> Some
                Stale = false
                Listing = false
                Seats = Seats.Want games model.Seats
        }

    | Seated(game, seated) -> { model with Seats = Seats.Landed game seated model.Seats }

    | Pressed key -> pressed key model

let private effects (before: Model) (after: Model) : Effect list = [
    if after.Listing && not before.Listing then
        ListGames

    let listed = after.Games |> Option.map _.Items |> Option.defaultValue []

    match Seats.Asked listed before.Seats after.Seats with
    | [] -> ()
    | games -> ReadSeats games
]

let private view (model: Model) : string =
    match model.Games with
    | None -> ""
    | Some games -> RenderGames games model.Seats

/// Lists the games a host keeps, newest first, with who was seated at each, to
/// pick one to replay. Quitting the replay comes back to the list, on the game
/// replayed
let public Run (host: Mvu.Host) : Async<unit> =
    let execute (dispatch: Msg -> unit) (effect: Effect) : unit =
        match effect with
        | ListGames ->
            async {
                let! games = host.Games
                dispatch (Listed games)
            }
            |> Async.Start
        | ReadSeats games -> Seats.Read host (Seated >> dispatch) games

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
                Quit = fun model -> model.Quit || model.Replaying.IsSome
                Key = fun key -> Pressed key.Key
                Tick = Tick
            }

        match model.Replaying with
        | None -> ()
        | Some game ->
            do! Replay.Run host game game None None

            // Another game may have been kept meanwhile, so the games are
            // listed again, and reads still in flight answered the visit that
            // ended, so whatever they were reading is read again
            return!
                visit {
                    model with
                        Replaying = None
                        Stale = true
                        Listing = false
                        Seats = Seats.Abandon model.Seats
                }
    }

    visit init
