module public Games

open System

open Flip7

/// The games a host keeps, listed newest first, with who sat at each, read off
/// the game's first instant
type public Model = {
    /// The games listed, newest first: None until the first listing lands
    Listed: string list option
    /// Whether the games listed may be out of date, so that the heartbeat lists
    /// them again: until the first listing lands, and once another game may
    /// have been kept since
    Stale: bool
    /// Whether a listing is in flight: turning this on is what requests it
    Listing: bool
    /// Who sat at each game read, in seating order, or why it could not be
    /// read. A game's first instant never changes, so this carries from one
    /// visit to a list to the next
    Seats: Map<string, Result<string list, string>>
    /// The games whose seats are being read: adding one is what requests its
    /// read
    Reading: Set<string>
} with

    /// The games listed, newest first, or none until the first listing lands
    member games.Names: string list = Option.defaultValue [] games.Listed

type public Msg =
    | Kept of games: string list
    | Seated of game: string * seated: Result<string list, string>

type public Effect =
    | ListGames
    | ReadSeats of games: string list

/// Nothing listed, nothing read and nothing in flight: the first heartbeat
/// lists the games
let public Empty: Model = {
    Listed = None
    Stale = true
    Listing = false
    Seats = Map.empty
    Reading = Set.empty
}

/// What every heartbeat asks for: the games, listed again while they may be out
/// of date, and who sat at each game listed that is neither read nor being
/// read
let public Refresh (games: Model) : Model = {
    games with
        Listing = games.Listing || games.Stale
        Reading =
            games.Names
            |> List.filter (fun game -> not (games.Seats.ContainsKey game))
            |> Set.ofList
            |> Set.union games.Reading
}

/// Takes in what the host answered: the games it keeps, in the order they were
/// played, or who sat at a game
let public Update (msg: Msg) (games: Model) : Model =
    match msg with
    | Kept kept -> {
        games with
            Listed = Some(List.rev kept)
            Stale = false
            Listing = false
      }
    | Seated(game, seated) -> {
        games with
            Seats = Map.add game seated games.Seats
            Reading = Set.remove game games.Reading
      }

/// Drops games the host keeps no longer, such as those just deleted, from the
/// listing
let public Forget (gone: Set<string>) (games: Model) : Model = {
    games with
        Listed = games.Listed |> Option.map (List.filter (gone.Contains >> not))
}

/// Forgets what was in flight, which answers a visit to the list that ended,
/// so that the next visit asks for it again, and has the next visit list the
/// games again, since another may have been kept meanwhile
let public Abandon (games: Model) : Model = {
    games with
        Stale = true
        Listing = false
        Reading = Set.empty
}

/// The listing and the reads a change of the list asks for, the reads in the
/// order listed, so the rows on screen fill in first
let public Effects (before: Model) (after: Model) : Effect list = [
    if after.Listing && not before.Listing then
        ListGames

    let asked = Set.difference after.Reading before.Reading

    match after.Names |> List.filter asked.Contains with
    | [] -> ()
    | games -> ReadSeats games
]

/// Starts an effect on the host, posting what it answers back as a message.
/// Who sat at each game is read off its first instant, a few games at a time,
/// and posted as each read lands
let public Execute (host: Mvu.Host) (dispatch: Msg -> unit) (effect: Effect) : unit =
    match effect with
    | ListGames ->
        async {
            let! games = host.Persistence.Games
            dispatch (Kept games)
        }
        |> Async.Start
    | ReadSeats games ->
        Async.Parallel(
            games
            |> List.map (fun game -> async {
                let! seated = async {
                    try
                        match! Persistence.ReadInstantAsync(host.Persistence.Read game 0) with
                        | Ok instant -> return Ok(instant.Players |> List.map _.Name)
                        | Error error -> return Error error.Message
                    with error ->
                        return Error error.Message
                }

                dispatch (Seated(game, seated))
            }),
            maxDegreeOfParallelism = Environment.ProcessorCount
        )
        |> Async.Ignore
        |> Async.Start

/// The rows of the list: each game's name, padded to the widest listed, then
/// who sat at it once read
let public Row (games: Model) : string -> string =
    let nameWidth = games.Names |> List.map visualLength |> List.fold max 0

    fun game ->
        let seated =
            match Map.tryFind game games.Seats with
            | Some(Ok names) -> String.concat ", " names
            | Some(Error _) -> "who sat here could not be read"
            | None -> ""

        $"{padRight nameWidth game}   {seated}"
