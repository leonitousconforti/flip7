module TimelineStatsTests

open Xunit
open Flip7

// The round that ends a game, after which each player stands at a score
let private ended (scores: (string * uint) list) : Instant = {
    Event = RoundEnded(scores |> List.map (fun (name, _) -> name, 0u) |> Map.ofList)
    Players =
        scores
        |> List.map (fun (name, score) -> Player.Make(name, Strategy.AlwaysStands, firmScore = score))
    Deck = Deck.Full
    Discards = Deck.Empty
}

[<Fact>]
let ``the winner alone takes the whole win, and those tied for the most points split it`` () =
    let alone =
        TimelineStats.Update TimelineStats.Empty (ended [ "You", 205u; "Bob", 180u ])

    Assert.Equal<Map<string, float>>(Map [ "You", 1.0 ], alone.Won)

    let tied =
        TimelineStats.Update TimelineStats.Empty (ended [ "You", 210u; "Bob", 210u; "Carol", 120u ])

    Assert.Equal<Map<string, float>>(Map [ "You", 0.5; "Bob", 0.5 ], tied.Won)

[<Fact>]
let ``a win rate is the share of the games sat at that were won, with the error of a coin`` () =
    // Two of eight games won and one tied with a second player, at all eight
    let stats = {
        TimelineStats.Empty with
            Seated = Map [ "You", 1.0 ]
            Won = Map [ "You", 2.5 / 8.0 ]
    }

    let rate, error = (TimelineStats.WinRate (8u, stats) "You").Value
    Assert.Equal(2.5 / 8.0, rate, 1e-12)
    Assert.Equal(sqrt (rate * (1.0 - rate) / 8.0), error, 1e-12)

    // Three of the six games sat at, of twelve, won
    let half = {
        TimelineStats.Empty with
            Seated = Map [ "Bob", 0.5 ]
            Won = Map [ "Bob", 0.25 ]
    }

    let rate, error = (TimelineStats.WinRate (12u, half) "Bob").Value
    Assert.Equal(0.5, rate, 1e-12)
    Assert.Equal(sqrt (0.25 / 6.0), error, 1e-12)

[<Fact>]
let ``a player who sat at fewer than two games has no win rate`` () =
    let once = {
        TimelineStats.Empty with
            Seated = Map [ "You", 1.0 ]
            Won = Map [ "You", 1.0 ]
    }

    Assert.Equal(None, TimelineStats.WinRate (1u, once) "You")
    Assert.Equal(None, TimelineStats.WinRate (8u, once) "Bob")
