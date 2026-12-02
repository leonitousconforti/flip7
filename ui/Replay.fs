module public Replay

open System

open Flip7

type private Model = { Scrubber: Scrubber.Model; Quit: bool }

type private Msg =
    | Pressed of ConsoleKey
    | Scrubbed of Scrubber.Msg
    | Tick

let private moveCursor (snapshot: Persistence.Snapshot) (cursor: int) (key: ConsoleKey) : int option =
    match key with
    | ConsoleKey.Q -> None
    | ConsoleKey.Escape -> None
    | ConsoleKey.LeftArrow -> Some(max 0 (cursor - 1))
    | ConsoleKey.RightArrow -> Some(min (snapshot.Count - 1) (cursor + 1))
    | ConsoleKey.UpArrow -> Some(snapshot.NextRoundEnded cursor)
    | ConsoleKey.PageUp -> Some(snapshot.NextRoundEnded cursor)
    | ConsoleKey.DownArrow -> Some(snapshot.PrevRoundEnded cursor)
    | ConsoleKey.PageDown -> Some(snapshot.PrevRoundEnded cursor)
    | ConsoleKey.End -> Some(snapshot.Count - 1)
    | ConsoleKey.Home -> Some 0
    | _ -> Some cursor

let private update (msg: Msg) (model: Model) : Model =
    match msg with
    | Pressed key ->
        match moveCursor model.Scrubber.Snapshot model.Scrubber.Cursor key with
        | None -> { model with Quit = true }
        | Some cursor -> {
            model with
                Scrubber = Scrubber.Move (max 0 cursor) model.Scrubber
          }

    // A game the store finds nothing of, and never will, is left at once
    | Scrubbed msg ->
        let scrubber = Scrubber.Update msg model.Scrubber

        {
            Scrubber = scrubber
            Quit = model.Quit || scrubber.Snapshot.Count = 0 && scrubber.Snapshot.IsComplete
        }

    | Tick -> { model with Scrubber = Scrubber.Refresh model.Scrubber }

let private viewKey (model: Model) =
    let scrubber = model.Scrubber
    let settled = Scrubber.Settled scrubber
    let loading = scrubber.Snapshot.Count > 0 && settled.IsNone
    scrubber.Cursor, scrubber.Snapshot, settled, (if loading then Spinner.Spin() else 0L)

let private view (source: string) (model: Model) : string =
    let scrubber = model.Scrubber

    if scrubber.Snapshot.Count > 0 then
        match Scrubber.Settled scrubber with
        | Some(Ok instant) -> RenderTable source scrubber.Snapshot scrubber.Cursor instant
        | Some(Error error) -> RenderError source scrubber.Snapshot scrubber.Cursor error
        | None -> RenderLoading source scrubber.Snapshot scrubber.Cursor (Spinner.Spin())
    else
        ""

/// Replays the game a host keeps under a name, following it while it is still
/// being written. The source is what the status line calls the game, which need
/// not be its name; the pace is the milliseconds between instants read in, and
/// the cache capacity how many instants are kept in memory
let public Run
    (host: Mvu.Host)
    (source: string)
    (game: string)
    (pace: int option)
    (cacheCapacity: int option)
    : Async<unit> = async {
    use store = Scrubber.Open host game pace cacheCapacity

    do!
        Mvu.run host {
            Init = { Scrubber = Scrubber.Empty; Quit = false }
            Update = update
            Effects = fun before after -> Scrubber.Effects before.Scrubber after.Scrubber
            Execute = fun dispatch -> Scrubber.Execute store (Scrubbed >> dispatch)
            Subscribe = ignore
            ViewKey = viewKey
            View = view source
            Quit = fun model -> model.Quit
            Key = fun key -> Pressed key.Key
            Tick = Tick
        }
        |> Async.Ignore
}
