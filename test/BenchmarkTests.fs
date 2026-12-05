module BenchmarkTests

open Xunit
open Flip7
open Support

// ---- Play and Duel ----

let private opponents: Lineup = [
    "Bob", Strategy.HitUntilScore 25u, Targeting.PlaysSpitefully
    "Carol", Strategy.MaximizesExpectedValue, Targeting.ChoosesRandomly
]

[<Fact>]
let ``a deal played twice the same way is the same game twice`` () =
    let contender =
        Benchmark.Plays Strategy.MaximizesExpectedValue Targeting.PlaysSpitefully

    for seed in 1..30 do
        let measured, referenced =
            Benchmark.Duel contender contender opponents (seed % 3) seed
            |> Async.RunSynchronously

        Assert.Equal(measured, referenced)

[<Fact>]
let ``a deal is played from its seed, wherever the seat sits`` () =
    let contender =
        Benchmark.Plays (Strategy.HitUntilScore 20u) Targeting.ChoosesRandomly

    for place in 0..2 do
        let once = Benchmark.Play contender opponents place 7 |> Async.RunSynchronously
        let again = Benchmark.Play contender opponents place 7 |> Async.RunSynchronously
        Assert.Equal(once, again)

[<Fact>]
let ``the seat plays at the place it is given`` () =
    let seated = System.Collections.Generic.List<string list>()

    // Notes the seating of every game the contender's decider is asked about
    let noting (decider: Strategy.Decider) : Strategy.Decider = {
        decider with
            HitOrStand =
                fun random strategy history round turn player others finished decks ->
                    match Seq.tryHead history with
                    | Some seatedAt -> seated.Add(seatedAt.Players |> List.map (fun player -> player.Name))
                    | None -> ()

                    decider.HitOrStand random strategy history round turn player others finished decks
    }

    let contender = {
        Benchmark.Plays (Strategy.HitUntilScore 20u) Targeting.ChoosesRandomly with
            Deciders = noting
    }

    Benchmark.Play contender opponents 1 3 |> Async.RunSynchronously |> ignore
    Assert.Equal<string list>([ "Bob"; Benchmark.Seat; "Carol" ], seated[0])

// ---- Tally ----

// The stats of a game the seat took a share of the win of
let private took (share: float) : TimelineStats.Stats = {
    TimelineStats.Empty with
        Won = Map [ Benchmark.Seat, share ]
}

[<Fact>]
let ``the edge is the mean of the deal by deal differences, and its error how they spread`` () =
    let tally =
        [ 1.0, 0.0; 0.0, 0.0; 1.0, 1.0; 0.5, 0.0 ]
        |> List.fold
            (fun (tally: Benchmark.Tally) (measured, reference) -> tally.Add((took measured, took reference)))
            Benchmark.Tally.Empty

    Assert.Equal(4, tally.Deals)
    Assert.Equal(2.5 / 4.0, tally.MeasuredRate, 1e-12)
    Assert.Equal(1.0 / 4.0, tally.ReferenceRate, 1e-12)

    // The differences are 1, 0, 0 and 0.5, whose mean is 0.375 and whose
    // sample variance is ((0.625)^2 + 2 (0.375)^2 + (0.125)^2) / 3
    Assert.Equal(0.375, tally.Edge, 1e-12)
    let variance = (0.625 ** 2.0 + 2.0 * 0.375 ** 2.0 + 0.125 ** 2.0) / 3.0
    Assert.Equal(sqrt (variance / 4.0), tally.StandardError.Value, 1e-12)

[<Fact>]
let ``a single deal has no standard error`` () =
    let tally = Benchmark.Tally.Empty.Add((took 1.0, took 0.0))
    Assert.Equal(None, tally.StandardError)

[<Fact>]
let ``tallies merged are the tally of all their deals`` () =
    let deals = [
        took 1.0, took 0.0
        took 0.0, took 0.0
        took 1.0, took 1.0
        took 0.5, took 0.0
    ]
    let add (tally: Benchmark.Tally) games = tally.Add games
    let whole = deals |> List.fold add Benchmark.Tally.Empty

    let merged =
        (deals |> List.take 2 |> List.fold add Benchmark.Tally.Empty)
            .Merge(deals |> List.skip 2 |> List.fold add Benchmark.Tally.Empty)

    Assert.Equal(whole.Deals, merged.Deals)
    Assert.Equal(whole.MeasuredRate, merged.MeasuredRate, 1e-12)
    Assert.Equal(whole.ReferenceRate, merged.ReferenceRate, 1e-12)
    Assert.Equal(whole.Edge, merged.Edge, 1e-12)
    Assert.Equal(whole.StandardError.Value, merged.StandardError.Value, 1e-12)

[<Fact>]
let ``each side's stats are the mean of its games'`` () =
    let scored (points: float) : TimelineStats.Stats = {
        TimelineStats.Empty with
            Points = Map [ 1u, Map [ Benchmark.Seat, points ] ]
    }

    let tally =
        [ scored 10.0, scored 20.0; scored 30.0, scored 40.0 ]
        |> List.fold (fun (tally: Benchmark.Tally) games -> tally.Add games) Benchmark.Tally.Empty

    Assert.Equal(20.0, TimelineStats.Total tally.Measured.Points Benchmark.Seat, 1e-12)
    Assert.Equal(30.0, TimelineStats.Total tally.Reference.Points Benchmark.Seat, 1e-12)
