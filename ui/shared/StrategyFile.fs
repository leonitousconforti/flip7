/// An F# strategy file the host compiled, loaded to play: the assembly is
/// loaded from its bytes into a load context of its own, which goes once
/// nothing holds on to what it loaded, and its strategy is found in the module
/// the compiler took after the file (see StrategyCompiler in ui/compiler)
module public StrategyFile

open System
open System.IO
open System.Runtime.Loader

open Flip7

/// A strategy file loaded: the name it goes by, how it hits or stands, and how
/// it aims, when it says. Functions have no equality of their own, so each load
/// is equal to itself alone
[<ReferenceEquality>]
type public Loaded = {
    Name: string
    HitOrStand: Random -> Strategy.HitOrStandDecider
    Target: (Random -> Strategy.TargetDecider) option
}

/// The module that holds a compiled file's hitOrStand and target, as
/// StrategyCompiler.Harness names it. The apps load the compiler only to
/// compile, the browser in a load context of its own, so this is the name
/// rather than a reference to it
[<Literal>]
let public Harness = "Flip7Strategy"

/// Loads the assembly a strategy file compiled to, by the name the file goes
/// by and the assembly's bytes
let public Load (name: string) (assembly: byte array) : Loaded =
    let context = AssemblyLoadContext(name, isCollectible = true)
    let harness = context.LoadFromStream(new MemoryStream(assembly)).GetType Harness

    let value (property: string) : obj option =
        harness.GetProperty property
        |> Option.ofObj
        |> Option.map (fun property -> property.GetValue null)

    {
        Name = name
        HitOrStand =
            match value "hitOrStand" with
            | Some hitOrStand -> hitOrStand :?> Random -> Strategy.HitOrStandDecider
            | None -> invalidOp $"{name} compiled to an assembly with no hitOrStand"
        Target =
            value "target"
            |> Option.map (fun target -> target :?> Random -> Strategy.TargetDecider)
    }

/// The way a loaded strategy file plays a seat: the strategy and targeting it
/// declares, both decided by the file under its name, or the targeting
/// PlaysSpitefully when the file does not aim
let public Contender (file: Loaded) : Benchmark.Contender = {
    Strategy = Strategy.Custom file.Name
    Targeting =
        match file.Target with
        | Some _ -> Targeting.ChoosesExternally file.Name
        | None -> Targeting.PlaysSpitefully
    Deciders =
        fun decider ->
            let decider = decider |> Strategy.addHitOrStandStrategy file.Name file.HitOrStand

            match file.Target with
            | Some target -> decider |> Strategy.addTargetingStrategy file.Name target
            | None -> decider
}
