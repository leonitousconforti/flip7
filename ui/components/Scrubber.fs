module public Scrubber

open Flip7

/// A cursor on a game a store keeps, with the instant at the cursor read from
/// the store one read at a time, and what the store knows of the game asked for
/// again on every heartbeat
type public Model = {
    /// The index of the instant the cursor is on
    Cursor: int
    /// What the store knew of the game when it last answered
    Snapshot: Persistence.Snapshot
    /// The instant last read, or why it could not be read: the cursor's once
    /// no read is in flight
    Frame: Result<Instant, exn> option
    /// The index of the one read in flight: declaring it here is what requests
    /// it. At most one read is ever outstanding, so moving the cursor through
    /// instants never piles abandoned reads onto the store - the instants
    /// skipped are simply never read
    Reading: int option
    /// Whether a snapshot refresh is in flight: turning this on is what
    /// requests one. Exactly one stays outstanding, requested again on the
    /// heartbeat, so a stalled store leaves the screen live on what it last
    /// knew instead of locked up
    Refreshing: bool
}

type public Msg =
    | Refreshed of Persistence.Snapshot
    | Loaded of index: int * result: Result<Instant, exn>

type public Effect =
    | RefreshSnapshot
    | ReadFrame of index: int

/// The cursor on the first instant, with nothing read and nothing in flight:
/// the first heartbeat asks for the first snapshot through the same path as
/// every later one
let public Empty: Model = {
    Cursor = 0
    Snapshot = Persistence.Snapshot.Empty
    Frame = None
    Reading = None
    Refreshing = false
}

/// Opens a store over a game a host keeps, which lists the players at each
/// instant in the order they sit, as every screen shows them. The pace is the
/// milliseconds between instants read in, and the cache capacity how many
/// instants are kept in memory
let public Open
    (host: Mvu.Host)
    (game: string)
    (pace: int option)
    (cacheCapacity: int option)
    : Persistence.TimelineStore =
    new Persistence.TimelineStore(
        host.Exists game,
        host.Read game,
        ?ingestDelayMilliseconds = Option.map int64 pace,
        ?cacheCapacity = cacheCapacity,
        emitPlayersInSeatedOrder = true
    )

/// Asks the store what it knows of the game, as every heartbeat does
let public Refresh (scrubber: Model) : Model = { scrubber with Refreshing = true }

/// Moves the cursor and reads the instant there, or, while a read is in
/// flight, once that read lands. The frame read last stays until then
let public Move (cursor: int) (scrubber: Model) : Model =
    if cursor = scrubber.Cursor then
        scrubber
    else
        {
            scrubber with
                Cursor = cursor
                Reading = scrubber.Reading |> Option.orElse (Some cursor)
        }

/// The instant at the cursor, or why it could not be read, once the cursor has
/// settled there: its read has landed, and no other is in flight
let public Settled (scrubber: Model) : Result<Instant, exn> option =
    match scrubber.Reading with
    | None -> scrubber.Frame
    | Some _ -> None

/// Takes in what the store answered: what it knows of the game, or an instant
/// read
let public Update (msg: Msg) (scrubber: Model) : Model =
    match msg with
    | Refreshed snapshot ->
        let scrubber = { scrubber with Snapshot = snapshot; Refreshing = false }

        // The first instants are in: read the cursor's
        if snapshot.Count > 0 && scrubber.Frame.IsNone && scrubber.Reading.IsNone then
            { scrubber with Reading = Some scrubber.Cursor }
        else
            scrubber

    // A read that lands once the cursor has moved on is read again at the
    // cursor
    | Loaded(index, result) ->
        if index = scrubber.Cursor then
            { scrubber with Reading = None; Frame = Some result }
        else
            { scrubber with Reading = Some scrubber.Cursor }

/// The refresh and the read a change of the scrubber asks for
let public Effects (before: Model) (after: Model) : Effect list = [
    if after.Refreshing && not before.Refreshing then
        RefreshSnapshot

    if after.Reading <> before.Reading then
        match after.Reading with
        | Some index -> ReadFrame index
        | None -> ()
]

/// Starts an effect on the store, posting what it reads back as a message
let public Execute (store: Persistence.TimelineStore) (dispatch: Msg -> unit) (effect: Effect) : unit =
    match effect with
    | RefreshSnapshot ->
        async {
            let! snapshot = store.Snapshot
            dispatch (Refreshed snapshot)
        }
        |> Async.Start
    | ReadFrame index ->
        async {
            let! result = store.Read index
            dispatch (Loaded(index, result))
        }
        |> Async.Start
