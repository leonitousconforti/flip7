module StrategyFileTests

open System
open System.IO
open Xunit
open Flip7
open Support

// The example strategy file the repository keeps, which the tests are copied
// beside
let private careful =
    File.ReadAllText(Path.Join(AppContext.BaseDirectory, "strategies", "careful.fsx"))

// Compiles a file and loads what it compiled to, failing with what the
// compiler said if it does not compile
let private load (name: string) (source: string) : StrategyFile.Loaded =
    match StrategyCompiler.Compile name source with
    | assembly, [||] -> StrategyFile.Load name assembly
    | _, said -> failwith (String.concat "\n" said)

// What the compiler says of a file that does not compile
let private said (name: string) (source: string) : string list =
    match StrategyCompiler.Compile name source with
    | _, [||] -> failwith $"{name} compiled"
    | _, said -> List.ofArray said

// The example's hitOrStand, written here rather than compiled from the file
let private careful' (_: Random) : Strategy.HitOrStandDecider =
    fun _ _ _ me others _ (deck, discards) -> async {
        let bust = Simulation.probabilityToBust deck discards me.Hand (List.isEmpty others)

        return
            if bust < 0.3 && Hand.Score me.Hand < 30u then
                Strategy.Hit
            else
                Strategy.Stand
    }

let private opponents: Lineup = [
    "Bob", Strategy.MaximizesExpectedValue, Targeting.PlaysSpitefully
    "Carol", Strategy.PlaysLikeAHuman 16u, Targeting.ChoosesRandomly
]

[<Fact>]
let ``the loader looks in the module the compiler puts a strategy in`` () =
    Assert.Equal(StrategyCompiler.Harness, StrategyFile.Harness)

[<Fact>]
let ``a compiled file plays every deal as the same strategy written in code does`` () =
    let file = load "careful.fsx" careful
    Assert.True file.Target.IsSome

    let written: Benchmark.Contender = {
        Strategy = Strategy.Custom "written"
        Targeting = Targeting.PlaysSpitefully
        Deciders = Strategy.addHitOrStandStrategy "written" careful'
    }

    for seed in 1..40 do
        let place = seed % 3

        let compiled =
            Benchmark.Play (StrategyFile.Contender file) opponents place seed
            |> Async.RunSynchronously

        let inCode = Benchmark.Play written opponents place seed |> Async.RunSynchronously
        Assert.Equal(inCode, compiled)

[<Fact>]
let ``a file that does not aim aims spitefully`` () =
    let source =
        "open Flip7\n\nlet hitOrStand (random: System.Random) : Strategy.HitOrStandDecider =\n    fun _ _ _ _ _ _ _ -> async { return Strategy.Stand }\n"

    let file = load "stands.fsx" source
    Assert.True file.Target.IsNone
    Assert.Equal(Targeting.PlaysSpitefully, (StrategyFile.Contender file).Targeting)

[<Fact>]
let ``a mistake is said where it is in the file, by the file's name`` () =
    let source =
        "open Flip7\n\nlet hitOrStand (random: System.Random) : Strategy.HitOrStandDecider =\n    fun _ _ _ me _ _ _ -> async { return if Hand.Scor me.Hand < 25u then Strategy.Hit else Strategy.Stand }\n"

    let said = said "typo.fsx" source
    Assert.Contains(said, fun line -> line.StartsWith("typo.fsx(4,", StringComparison.Ordinal) && line.Contains "Scor")

[<Fact>]
let ``a file without a hitOrStand says so`` () =
    let said = said "empty.fsx" "open Flip7\n\nlet answer = 42\n"
    Assert.Equal<string list>([ "empty.fsx: defines no hitOrStand at its top level" ], said)

[<Fact>]
let ``a hitOrStand that is not a decider says so`` () =
    let source =
        "open Flip7\n\nlet hitOrStand (random: System.Random) = fun (me: Player) -> Strategy.Hit\n"

    let said = said "shape.fsx" source

    Assert.Contains(
        said,
        fun line -> line.StartsWith("shape.fsx: hitOrStand is not what a strategy needs.", StringComparison.Ordinal)
    )
