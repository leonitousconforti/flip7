module public Simulate

open System

open FSharp.Control

open Flip7

/// A seat as a player is written for a simulated game: a name, then
/// optionally a strategy and then a targeting policy, each after a comma, as in
/// "Alice,HitUntilScore 25,PlaysSpitefully". A name alone plays and aims at
/// random. The error says which part could not be read
let public Seat (text: string) : Result<string * Strategy * Targeting, string> =
    let parts = text.Split ','

    let strategy =
        if parts.Length < 2 then
            Some Strategy.Random
        else
            Strategy.TryParse parts[1]

    let targeting =
        if parts.Length < 3 then
            Some Targeting.ChoosesRandomly
        else
            Targeting.TryParse parts[2]

    match strategy, targeting with
    | Some strategy, Some targeting -> Ok(parts[0], strategy, targeting)
    | None, _ -> Error $"invalid strategy for {parts[0]}: {parts[1]}"
    | _, None -> Error $"invalid targeting for {parts[0]}: {parts[2]}"

let public Run
    (host: Mvu.Host)
    (players: (string * Strategy * Targeting) list)
    (seed: int option)
    (pace: int option)
    (cacheCapacity: int option)
    : Async<unit> = async {
    if players.Length < 1 || players.Length > 5 then
        raise (ArgumentException "Please seat one to five players.")

    let random =
        match seed with
        | Some value -> Random(value)
        | None -> Random()

    let game = DateTime.Now.ToString "yyyy-MM-ddTHH-mm-ss"

    use store =
        new Persistence.TimelineStore(
            host.Exists game,
            host.Read game,
            ?ingestDelayMilliseconds = Option.map int64 pace,
            ?cacheCapacity = cacheCapacity,
            emitPlayersInSeatedOrder = true
        )

    use cancellation = new Threading.CancellationTokenSource()

    let! producer =
        Timeline.SimulateWith random players
        |> host.Keep game 0
        |> AsyncSeq.takeWhile (fun _ -> not cancellation.IsCancellationRequested)
        |> AsyncSeq.iter ignore
        |> Async.StartChild

    do! Replay.Run host $"simulated game {game}" store
    cancellation.Cancel()
    do! producer
}
