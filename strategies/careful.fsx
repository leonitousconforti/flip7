// A strategy to benchmark: run flip7 benchmark strategies/careful.fsx, or save
// it in your downloads and pick it from "benchmark a strategy" in flip7's menu.
// The web app's menu opens a file dialog for one, or takes one dropped on the
// page.
//
// A strategy file defines hitOrStand at its top level, and may define target
// there too to aim its action cards; without target it aims spitefully, as the
// expected value play it is compared with does. Every question comes with a
// Random of its own, so a file that rolls dice rolls them alike every time a
// deal is played again.
//
// The app compiles the file against the Flip7 it runs, so the package below is
// only for an editor and dotnet fsi.
#if INTERACTIVE
#r "nuget: Flip7"
#endif

open Flip7

/// Hits while one more card busts the hand less than three times in ten and
/// the hand is worth less than 30
let hitOrStand (random: System.Random) : Strategy.HitOrStandDecider =
    fun history round turn me others finished (deck, discards) -> async {
        let bust = Simulation.probabilityToBust deck discards me.Hand (List.isEmpty others)

        return
            if bust < 0.3 && Hand.Score me.Hand < 30u then
                Strategy.Hit
            else
                Strategy.Stand
    }

/// Freezes, deals three to and passes a spare second chance on as the engine's
/// spiteful targeting does: at whoever is nearest to winning or to busting, and
/// to whoever is furthest behind
let target (random: System.Random) : Strategy.TargetDecider =
    Strategy.Decider.Default.Target random Targeting.PlaysSpitefully
