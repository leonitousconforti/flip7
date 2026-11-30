module public Simulate

open System

open FSharp.Control

open Flip7

let public Run
    (host: Mvu.Host)
    (players: (string * Strategy * Targeting) list)
    (seed: int option)
    (pace: int option)
    (cacheCapacity: int option)
    : Async<unit> = async {
    if players.Length <= 0 then
        raise (ArgumentException "Please provide at least one player name as a command-line argument.")
    if players.Length > 5 then
        raise (ArgumentException "Please provide no more than five player names as command-line arguments.")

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
