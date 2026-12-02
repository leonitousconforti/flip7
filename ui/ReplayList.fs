module public ReplayList

open System

type private Model = {
    // The games the host keeps, newest first, with who was seated at each,
    // carried from one visit to the list to the next
    Games: Games.Model
    // The game the picker sits on, kept by name so that it stays on the same
    // game when the list is read again with newer games above it
    Picker: Select.Model<string>
    // The game to replay once the list is left: setting it is what leaves it
    Replaying: string option
    Quit: bool
}

type private Msg =
    | Pressed of ConsoleKey
    | Listed of Games.Msg
    | Tick

// Nothing in flight and nothing listed; the first heartbeat requests the
// listing
let private init: Model = {
    Games = Games.Empty
    Picker = Select.Make []
    Replaying = None
    Quit = false
}

let private pressed (key: ConsoleKey) (model: Model) : Model =
    match key with
    | ConsoleKey.Q
    | ConsoleKey.Escape -> { model with Quit = true }
    // The choice is kept too, so the list comes back on the game replayed even
    // when newer games are listed above it by then
    | ConsoleKey.Enter ->
        match Select.Chosen model.Picker with
        | Some game -> {
            model with
                Picker = { model.Picker with Choice = Some game }
                Replaying = Some game
          }
        | None -> model
    | key -> {
        model with
            Picker = Select.Key contentRows key model.Picker
      }

let private update (msg: Msg) (model: Model) : Model =
    match msg with
    | Tick -> { model with Games = Games.Refresh model.Games }

    | Listed msg ->
        let games = Games.Update msg model.Games

        {
            model with
                Games = games
                Picker = Select.Relist games.Names model.Picker
        }

    | Pressed key -> pressed key model

let private view (model: Model) : string =
    match model.Games.Listed with
    | None -> ""
    | Some _ -> RenderGames model.Picker model.Games

/// Lists the games a host keeps, newest first, with who was seated at each, to
/// pick one to replay. Quitting the replay comes back to the list, on the game
/// replayed
let public Run (host: Mvu.Host) : Async<unit> =
    let rec visit (model: Model) : Async<unit> = async {
        let! model, () =
            Mvu.run host {
                Init = model
                Update = update
                Effects = fun before after -> Games.Effects before.Games after.Games
                Execute = fun dispatch -> Games.Execute host (Listed >> dispatch)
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
                        Games = Games.Abandon model.Games
                }
    }

    visit init
