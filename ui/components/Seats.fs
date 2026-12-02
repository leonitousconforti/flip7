module public Seats

open System

open Flip7

/// Who sat at each game of a list, read off the game's first instant
type public Model = {
    /// Who sat at each game read, in seating order, or why it could not be
    /// read. A game's first instant never changes, so this carries from one
    /// visit to a list to the next
    Read: Map<string, Result<string list, string>>
    /// The games being read: adding one is what requests its read
    Reading: Set<string>
}

/// Nothing read and nothing being read
let public Empty: Model = { Read = Map.empty; Reading = Set.empty }

/// Asks for every game listed that is neither read nor being read
let public Want (games: string list) (seats: Model) : Model = {
    seats with
        Reading =
            games
            |> List.filter (fun game -> not (seats.Read.ContainsKey game))
            |> Set.ofList
            |> Set.union seats.Reading
}

/// Who sat at a game, once its read lands
let public Landed (game: string) (seated: Result<string list, string>) (seats: Model) : Model = {
    Read = Map.add game seated seats.Read
    Reading = Set.remove game seats.Reading
}

/// Forgets the reads in flight, which answer a visit to the list that ended,
/// so that the next visit asks for them again
let public Abandon (seats: Model) : Model = { seats with Reading = Set.empty }

/// The games asked for between two models, in the order listed, so the rows on
/// screen fill in first
let public Asked (games: string list) (before: Model) (after: Model) : string list =
    let asked = Set.difference after.Reading before.Reading
    games |> List.filter asked.Contains

/// Reads who sat at each game off its first instant, a few games at a time,
/// posting each as its read lands
let public Read (host: Mvu.Host) (post: string * Result<string list, string> -> unit) (games: string list) : unit =
    Async.Parallel(
        games
        |> List.map (fun game -> async {
            let! seated = async {
                try
                    match! Persistence.ReadInstantAsync(host.Read game 0) with
                    | Ok instant -> return Ok(instant.Players |> List.map _.Name)
                    | Error error -> return Error error.Message
                with error ->
                    return Error error.Message
            }

            post (game, seated)
        }),
        maxDegreeOfParallelism = Environment.ProcessorCount
    )
    |> Async.Ignore
    |> Async.Start

/// The rows of a list of games: each game's name, padded to the widest, then
/// who sat at it once read
let public Row (games: string list) (seats: Model) : string -> string =
    let nameWidth = games |> List.map visualLength |> List.fold max 0

    fun game ->
        let seated =
            match Map.tryFind game seats.Read with
            | Some(Ok names) -> String.concat ", " names
            | Some(Error _) -> "who sat here could not be read"
            | None -> ""

        $"{padRight nameWidth game}   {seated}"
