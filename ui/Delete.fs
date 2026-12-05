module public Delete

open System

open Flip7

// How far deleting the games picked has got
type private Deletion =
    // Asked whether to delete them for good
    | Asking of games: string list
    // Deleting them: turning this on is what requests it
    | Deleting of games: string list
    // Why some could not be deleted, shown until the next key
    | Failed of games: string list * problem: string

type private Model = {
    // The games the host keeps, newest first, with who was seated at each
    Games: Games.Model
    // The games picked to delete and the one the picker sits on, kept by name,
    // so it stays on the same game as the games around it are deleted
    Picker: MultiSelect.Model<string>
    // How far deleting them has got, while it has a say over the keys
    Deletion: Deletion option
    Quit: bool
}

type private Msg =
    | Pressed of ConsoleKey
    | Listed of Games.Msg
    | Deleted of deleted: (string * Result<unit, string>) list
    | Tick

type private Effect =
    | Listing of Games.Effect
    | DeleteGames of games: string list

// Nothing in flight and nothing listed; the first heartbeat requests the
// listing
let private init: Model = {
    Games = Games.Empty
    Picker = MultiSelect.Make []
    Deletion = None
    Quit = false
}

let private pressed (key: ConsoleKey) (model: Model) : Model =
    match key with
    | ConsoleKey.Q
    | ConsoleKey.Escape -> { model with Quit = true }
    // With nothing picked, the game the picker sits on is the one asked about
    | ConsoleKey.Enter ->
        match MultiSelect.Picks model.Picker with
        | [] -> model
        | doomed -> { model with Deletion = Some(Asking doomed) }
    | key -> {
        model with
            Picker = MultiSelect.Key contentRows key model.Picker
      }

let private update (msg: Msg) (model: Model) : Model =
    match msg with
    | Tick -> { model with Games = Games.Refresh model.Games }

    | Listed msg ->
        let games = Games.Update msg model.Games

        {
            model with
                Games = games
                Picker = MultiSelect.Relist games.Names model.Picker
        }

    // The games deleted are forgotten, and a picker on one of them moves to the
    // next game kept after it, or else the last
    | Deleted deleted ->
        let gone =
            deleted
            |> List.choose (fun (game, result) -> if Result.isOk result then Some game else None)
            |> Set.ofList

        let failed =
            deleted
            |> List.choose (fun (game, result) ->
                match result with
                | Ok() -> None
                | Error problem -> Some(game, problem)
            )

        let games = Games.Forget gone model.Games

        {
            model with
                Games = games
                Picker = MultiSelect.Relist games.Names model.Picker
                Deletion =
                    match failed with
                    | [] -> None
                    | (_, problem) :: _ -> Some(Failed(List.map fst failed, problem))
        }

    // Only y deletes the games asked about, and no key does anything else until
    // they are deleted or a key has been pressed on what went wrong
    | Pressed key ->
        match model.Deletion with
        | Some(Asking games) when key = ConsoleKey.Y -> { model with Deletion = Some(Deleting games) }
        | Some(Deleting _) -> model
        | Some _ -> { model with Deletion = None }
        | None -> pressed key model

let private effects (before: Model) (after: Model) : Effect list = [
    yield! Games.Effects before.Games after.Games |> List.map Listing

    match after.Deletion with
    | Some(Deleting games) when before.Deletion <> after.Deletion -> DeleteGames games
    | _ -> ()
]

let private view (model: Model) : string =
    // One game is named, more are counted
    let named (games: string list) =
        match games with
        | [ game ] -> game
        | games -> $"{games.Length} games"

    let prompt =
        match model.Deletion with
        | Some(Asking games) -> Some($"delete {named games} for good?", "[y] delete   [any other key] keep")
        | Some(Deleting games) -> Some($"deleting {named games}…", "")
        | Some(Failed(games, problem)) -> Some($"{named games} could not be deleted: {problem}", "[any key] go on")
        | None -> None

    match model.Games.Listed with
    | None -> ""
    | Some _ -> RenderDeletions model.Picker model.Games prompt

/// Lists the games a host keeps, newest first, with who was seated at each, to
/// pick some and delete them for good once told yes: space picks a game, a
/// picks them all, and enter asks about those picked, or the game the picker
/// sits on when none are
let public Run (host: Mvu.Host) : Async<unit> =
    // The games picked are deleted one after another
    let execute (dispatch: Msg -> unit) (effect: Effect) : unit =
        match effect with
        | Listing effect -> Games.Execute host (Listed >> dispatch) effect
        | DeleteGames games ->
            async {
                let! deleted =
                    games
                    |> List.map (fun game -> async {
                        try
                            do! host.Persistence.Delete game
                            return game, Ok()
                        with error ->
                            return game, Error error.Message
                    })
                    |> Async.Sequential

                dispatch (Deleted(List.ofArray deleted))
            }
            |> Async.Start

    Mvu.run host {
        Init = init
        Update = update
        Effects = effects
        Execute = execute
        Subscribe = ignore
        ViewKey = id
        View = view
        Quit = fun model -> model.Quit
        Key = fun key -> Pressed key.Key
        Tick = Tick
    }
    |> Async.Ignore
