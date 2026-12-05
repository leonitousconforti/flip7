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
