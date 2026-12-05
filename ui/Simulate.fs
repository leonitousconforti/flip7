module public Simulate

open System

open FSharp.Control

open Flip7

/// A seat as a player is written for a simulated game: a name, then optionally
/// a strategy and then a targeting policy, each after a comma, as in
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

/// Who plays a simulated game when nobody else is named
let public DefaultLineup = [
    "Alice", Strategy.Random, Targeting.ChoosesRandomly
    "Bob", Strategy.HitUntilScore 20u, Targeting.PlaysSpitefully
    "Carol", Strategy.PlaysLikeAHuman 20u, Targeting.ChoosesRandomly
    "Dave", Strategy.HitUntilScore 25u, Targeting.PlaysGreedily(0.8, 0.2)
]

/// A table checked before a game is simulated at it: one to five players,
/// every one named, with spaces around a name dropped, and no two named alike
/// regardless of case, since they would look alike at the table. The error
/// says what is wrong
let public Check
    (players: (string * Strategy * Targeting) list)
    : Result<(string * Strategy * Targeting) list, string> =
    let players =
        players
        |> List.map (fun (name, strategy, targeting) -> name.Trim(), strategy, targeting)

    let folded (name: string, _, _) = name.ToUpperInvariant()

    if players.Length < 1 || players.Length > 5 then
        Error "Please seat one to five players."
    elif players |> List.exists (fun (name, _, _) -> String.IsNullOrWhiteSpace name) then
        Error "Player names must not be empty."
    elif players |> List.distinctBy folded |> List.length <> players.Length then
        Error "Player names must be unique, regardless of case."
    else
        Ok players

/// Simulates a game at a table and replays it as it unfolds, keeping it on the
/// host. A table Check refuses raises ArgumentException with what is wrong
let public Run
    (host: Mvu.Host)
    (players: (string * Strategy * Targeting) list)
    (seed: int option)
    (pace: int option)
    (cacheCapacity: int option)
    : Async<unit> = async {
    let players =
        match Check players with
        | Ok players -> players
        | Error problem -> raise (ArgumentException problem)

    let random =
        match seed with
        | Some value -> Random(value)
        | None -> Random()

    let game = Mvu.Host.NameNow()
    use cancellation = new Threading.CancellationTokenSource()
    let! producer =
        Timeline.SimulateWith random players
        |> Persistence.WriteTimelineLazy(host.Persistence.Write game)
        |> AsyncSeq.takeWhile (fun _ -> not cancellation.IsCancellationRequested)
        |> AsyncSeq.iter ignore
        |> Async.StartChild

    do! Replay.Run host $"simulated game {game}" game pace cacheCapacity
    cancellation.Cancel()
    do! producer
}
