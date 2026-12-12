namespace Flip7

open FSharp.Control

/// <summary>
/// Measures how a way of playing a seat does at a table. Each deal is played
/// twice from the same seed and with the seat at the same place, once played
/// the way being measured and once the way a reference plays it, so both meet
/// the same cards until their choices part them, and each game comes back as
/// its TimelineStats. Each side's games, averaged by TimelineStats.Aggregate,
/// give its win rate and that rate's standard error by TimelineStats.WinRate.
/// Dealt alike, the two rates part by less than two runs dealt apart would, so
/// the errors of their difference are on the safe side.
/// </summary>
module public Benchmark =

    /// <summary>
    /// The name the seat being measured plays under, whichever way it plays.
    /// </summary>
    [<Literal>]
    let public Seat = "You"

    /// <summary>
    /// A way of playing a seat: the strategy and targeting it declares, and
    /// whatever deciders those need added to the engine's, such as the ones a
    /// Custom strategy and a ChoosesExternally targeting are answered by.
    /// </summary>
    type public Contender = {
        Strategy: Strategy
        Targeting: Targeting
        Deciders: Strategy.Decider -> Strategy.Decider
    }

    /// <summary>
    /// A way of playing a seat that the engine's own decider plays, needing no
    /// deciders added.
    /// </summary>
    let public Plays (strategy: Strategy) (targeting: Targeting) : Contender = {
        Strategy = strategy
        Targeting = targeting
        Deciders = id
    }

    /// <summary>
    /// Plays a game with the seat being measured at a place among the
    /// opponents, played by the contender and dealt from a seed, and gives the
    /// game's stats, the seat's under Seat. Whatever a decider raises, the game
    /// raises.
    /// </summary>
    let public Play
        (contender: Contender)
        (opponents: (string * Strategy * Targeting) list)
        (place: int)
        (seed: int)
        : Async<TimelineStats.Stats> = async {
        let players =
            List.insertAt place (Seat, contender.Strategy, contender.Targeting) opponents

        let decider = contender.Deciders Strategy.Decider.Default

        return!
            Timeline.SimulateWithDecider (System.Random seed) decider players
            |> AsyncSeq.fold TimelineStats.Update TimelineStats.Empty
    }

    /// <summary>
    /// A deal played twice from the same seed and with the seat at the same
    /// place, first by the contender and then by the reference: the stats of
    /// each game.
    /// </summary>
    let public Duel
        (contender: Contender)
        (reference: Contender)
        (opponents: (string * Strategy * Targeting) list)
        (place: int)
        (seed: int)
        : Async<TimelineStats.Stats * TimelineStats.Stats> = async {
        let! measured = Play contender opponents place seed
        let! referenced = Play reference opponents place seed
        return measured, referenced
    }
