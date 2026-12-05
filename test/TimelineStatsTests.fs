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
