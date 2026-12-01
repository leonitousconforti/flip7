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
    // The games the host keeps, newest first: None until the listing lands
    Games: string list option
    // Whether the listing is in flight: turning this on is what requests it
    Listing: bool
    // Who was seated at each game whose first instant has been read, in
    // seating order, or why it could not be read
    Seats: Map<string, Result<string list, string>>
    // The games whose first instants are being read: adding one is what
    // requests its read
    Seating: Set<string>
    // The game the picker sits on, kept by name so that it stays on the same
    // game as the games around it are deleted
    Choice: string option
    // The games picked to delete
    Picked: Set<string>
    // How far deleting them has got, while it has a say over the keys
    Deletion: Deletion option
    Quit: bool
}

type private Msg =
    | Pressed of ConsoleKey
    | Listed of string list
    | Seated of game: string * seats: Result<string list, string>
    | Deleted of deleted: (string * Result<unit, string>) list
    | Tick

type private Effect =
    | ListGames
    | ReadSeats of games: string list
    | DeleteGames of games: string list

// Nothing in flight and nothing listed; the first heartbeat requests the
// listing
let private init: Model = {
    Games = None
    Listing = false
    Seats = Map.empty
    Seating = Set.empty
    Choice = None
    Picked = Set.empty
    Deletion = None
    Quit = false
}

// Where the picker sits: on the chosen game while it is listed, otherwise on
// the newest
let private chosen (games: string list) (choice: string option) : int =
    choice
    |> Option.bind (fun game -> List.tryFindIndex ((=) game) games)
    |> Option.defaultValue 0

let private pressed (key: ConsoleKey) (model: Model) : Model =
    let games = defaultArg model.Games []
    let index = chosen games model.Choice
    let last = games.Length - 1
    let pick (index: int) = { model with Choice = Some(List.item index games) }

    match key with
    | ConsoleKey.Q
    | ConsoleKey.Escape -> { model with Quit = true }
    | _ when games.IsEmpty -> model
    | ConsoleKey.Spacebar ->
        let game = List.item index games

        if model.Picked.Contains game then
            { model with Picked = model.Picked.Remove game }
        else
            { model with Picked = model.Picked.Add game }
    | ConsoleKey.A ->
        if games |> List.forall model.Picked.Contains then
            { model with Picked = Set.empty }
        else
            { model with Picked = Set.ofList games }
    // With nothing picked, the game the picker sits on is the one asked about
    | ConsoleKey.Enter ->
        let doomed =
            if model.Picked.IsEmpty then
                [ List.item index games ]
            else
                games |> List.filter model.Picked.Contains

        { model with Deletion = Some(Asking doomed) }
    | ConsoleKey.UpArrow -> pick (max 0 (index - 1))
    | ConsoleKey.DownArrow -> pick (min last (index + 1))
    | ConsoleKey.PageUp -> pick (max 0 (index - contentRows))
    | ConsoleKey.PageDown -> pick (min last (index + contentRows))
    | ConsoleKey.Home -> pick 0
    | ConsoleKey.End -> pick last
    | _ -> model

let private update (msg: Msg) (model: Model) : Model =
    match msg with
    | Tick -> { model with Listing = model.Listing || model.Games.IsNone }

    | Listed games ->
        let games = List.rev games

        {
            model with
                Games = Some games
                Listing = false
                Seating = Set.ofList games
        }

    | Seated(game, seats) -> {
        model with
            Seats = Map.add game seats model.Seats
            Seating = Set.remove game model.Seating
      }

    // The games deleted are forgotten, and the picker stays on its game if it
    // is kept, or moves to the next game kept after it, or else the last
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

        let games = defaultArg model.Games []
        let kept = games |> List.filter (gone.Contains >> not)

        let choice =
            games
            |> List.skip (chosen games model.Choice)
            |> List.tryFind (gone.Contains >> not)
            |> Option.orElse (List.tryLast kept)

        {
            model with
                Games = model.Games |> Option.map (fun _ -> kept)
                Seats = gone |> Set.fold (fun seats game -> Map.remove game seats) model.Seats
                Picked = Set.difference model.Picked gone
                Choice = choice
                Deletion =
                    match failed with
                    | [] -> None
                    | (_, problem) :: _ -> Some(Failed(List.map fst failed, problem))
        }

    // Only y deletes the games asked about, and no key does anything else
    // until they are deleted or a key has been pressed on what went wrong
    | Pressed key ->
        match model.Deletion with
        | Some(Asking games) when key = ConsoleKey.Y -> { model with Deletion = Some(Deleting games) }
        | Some(Deleting _) -> model
        | Some _ -> { model with Deletion = None }
        | None -> pressed key model

let private effects (before: Model) (after: Model) : Effect list = [
    if after.Listing && not before.Listing then
        ListGames

    // Read in the order listed, so the rows on screen fill in first
    let seating = Set.difference after.Seating before.Seating

    if not seating.IsEmpty then
        ReadSeats(defaultArg after.Games [] |> List.filter seating.Contains)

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

    match model.Games with
    | None -> ""
    | Some games -> RenderDeletions games model.Seats (chosen games model.Choice) model.Picked prompt

/// Lists the games a host keeps, newest first, with who was seated at each, to
/// pick some and delete them for good once told yes: space picks a game, a
/// picks them all, and enter asks about those picked, or the game the picker
/// sits on when none are
let public Run (host: Mvu.Host) : Async<unit> =
    // Who was seated is read off each game's first instant, a few games at a
    // time, and posted game by game as each read lands. The games picked are
    // deleted one after another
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
        | DeleteGames games ->
            async {
                let! deleted =
                    games
                    |> List.map (fun game -> async {
                        try
                            do! host.Delete game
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
