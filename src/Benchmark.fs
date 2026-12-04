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
    /// The share of a finished game's win a player took: all of it alone at the
    /// top, an even part of it when tied for the most points, and none
    /// otherwise.
    /// </summary>
    let public Share (name: string) (final: Instant) : float =
        let best =
            final.Players |> List.fold (fun best player -> max best player.FirmScore) 0u

        let leaders = final.Players |> List.filter (fun player -> player.FirmScore = best)

        if leaders |> List.exists (fun player -> player.Name = name) then
            1.0 / float leaders.Length
        else
            0.0

    /// <summary>
    /// Plays a game with the seat being measured at a place among the
    /// opponents, played by the contender and dealt from a seed, and gives the
    /// share of the win the seat took. Whatever a decider raises, the game
    /// raises.
    /// </summary>
    let public Play
        (contender: Contender)
        (opponents: (string * Strategy * Targeting) list)
        (place: int)
        (seed: int)
        : Async<float> = async {
        let players =
            List.insertAt place (Seat, contender.Strategy, contender.Targeting) opponents

        let decider = contender.Deciders Strategy.Decider.Default

        let! final =
            Timeline.SimulateWithDecider (System.Random seed) decider players
            |> AsyncSeq.tryLast

        return final |> Option.map (Share Seat) |> Option.defaultValue 0.0
    }

    /// <summary>
    /// A deal played twice from the same seed and with the seat at the same
    /// place, first by the contender and then by the reference: the share of
    /// the win each took.
    /// </summary>
    let public Duel
        (contender: Contender)
        (reference: Contender)
        (opponents: (string * Strategy * Targeting) list)
        (place: int)
        (seed: int)
        : Async<float * float> = async {
        let! measured = Play contender opponents place seed
        let! referenced = Play reference opponents place seed
        return measured, referenced
    }

    /// <summary>
    /// What the deals of a table played so far add up to: how many there were,
    /// the shares of the win the contender and the reference took over them,
    /// and the sums of the deal by deal differences between the two and of
    /// their squares, from which the edge and its standard error follow.
    /// </summary>
    type public Tally = {
        Deals: int
        Measured: float
        Reference: float
        Difference: float
        Squares: float
    } with

        /// <summary>
        /// No deals played.
        /// </summary>
        static member public Empty: Tally = {
            Deals = 0
            Measured = 0.0
            Reference = 0.0
            Difference = 0.0
            Squares = 0.0
        }

        /// <summary>
        /// The tally with one more deal: the shares the contender and the
        /// reference took of it.
        /// </summary>
        member public tally.Add((measured: float, reference: float)) : Tally =
            let difference = measured - reference

            {
                Deals = tally.Deals + 1
                Measured = tally.Measured + measured
                Reference = tally.Reference + reference
                Difference = tally.Difference + difference
                Squares = tally.Squares + difference * difference
            }

        /// <summary>
        /// The share of the deals the contender won, ties split.
        /// </summary>
        member public tally.MeasuredRate: float = tally.Measured / float tally.Deals

        /// <summary>
        /// The share of the deals the reference won, ties split.
        /// </summary>
        member public tally.ReferenceRate: float = tally.Reference / float tally.Deals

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
