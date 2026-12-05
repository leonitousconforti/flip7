namespace Flip7

open FSharp.Control

/// <summary>
/// Measures how a way of playing a seat does at a table. Each deal is played
/// twice from the same seed and with the seat at the same place, once played
/// the way being measured and once the way a reference plays it, so both meet
/// the same cards until their choices part them, and the two are compared deal
/// by deal rather than rate against rate. The pairing is what makes an edge of
/// a few points resolvable in a few thousand games.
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

    // The share of a game's win the seat took, or of several games' wins on
    // average
    let private won (stats: TimelineStats.Stats) : float =
        stats.Won |> Map.tryFind Seat |> Option.defaultValue 0.0

    /// <summary>
    /// What the deals of a table played so far add up to: how many there were,
    /// the stats of the games the contender and the reference played, on
    /// average over the deals, and the sums of the deal by deal differences
    /// between the shares of the win the two took and of their squares, from
    /// which the edge and its standard error follow.
    /// </summary>
    type public Tally = {
        Deals: int
        Measured: TimelineStats.Stats
        Reference: TimelineStats.Stats
        Difference: float
        Squares: float
    } with

        /// <summary>
        /// No deals played.
        /// </summary>
        static member public Empty: Tally = {
            Deals = 0
            Measured = TimelineStats.Empty
            Reference = TimelineStats.Empty
            Difference = 0.0
            Squares = 0.0
        }

        /// <summary>
        /// The tally with one more deal: the stats of the games the contender
        /// and the reference played of it.
        /// </summary>
        member public tally.Add((measured: TimelineStats.Stats, reference: TimelineStats.Stats)) : Tally =
            let difference = won measured - won reference

            tally.Merge {
                Deals = 1
                Measured = measured
                Reference = reference
                Difference = difference
                Squares = difference * difference
            }

        /// <summary>
        /// The tally of the deals of both tallies, such as of deals played
        /// apart. The stats are means, so tallies merged in another order can
        /// come out a rounding error apart.
        /// </summary>
        member public tally.Merge(other: Tally) : Tally =
            let deals, others = uint tally.Deals, uint other.Deals

            {
                Deals = tally.Deals + other.Deals
                Measured = TimelineStats.Aggregate (deals, tally.Measured) (others, other.Measured) |> snd
                Reference =
                    TimelineStats.Aggregate (deals, tally.Reference) (others, other.Reference)
                    |> snd
                Difference = tally.Difference + other.Difference
                Squares = tally.Squares + other.Squares
            }

        /// <summary>
        /// The share of the deals the contender won, ties split.
        /// </summary>
        member public tally.MeasuredRate: float = won tally.Measured

        /// <summary>
        /// The share of the deals the reference won, ties split.
        /// </summary>
        member public tally.ReferenceRate: float = won tally.Reference

        /// <summary>
        /// How much more of the win the contender took than the reference, on
        /// average over the deals: the mean of the deal by deal differences.
        /// </summary>
        member public tally.Edge: float = tally.Difference / float tally.Deals

        /// <summary>
        /// The standard error of the edge, from how the deal by deal
        /// differences spread, or None before two deals have been played.
        /// </summary>
        member public tally.StandardError: float option =
            if tally.Deals < 2 then
                None
            else
                let deals = float tally.Deals
                let mean = tally.Difference / deals
                let variance = (tally.Squares - deals * mean * mean) / (deals - 1.0)
                Some(sqrt (max 0.0 variance / deals))
