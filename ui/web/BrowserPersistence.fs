/// Instants as the page keeps them in IndexedDB: JSON with the event, the
/// players, the deck and the discards as fields. The event, decks and hands are
/// the lines their own Serialize functions write, which their Deserialize
/// functions read back
module public BrowserPersistence

open System.Collections.Generic
open System.Text.Json
open System.Text.Json.Nodes

open Flip7

let private text (value: string) : JsonNode = JsonValue.Create value

let private lines (lines: string seq) : JsonNode =
    JsonArray(lines |> Seq.map text |> Array.ofSeq)

let private fields (fields: (string * JsonNode) list) : JsonNode =
    JsonObject(fields |> List.map KeyValuePair)

let private playerNode (player: Player) : JsonNode =
    fields [
        "name", text player.Name
        "strategy", text (string player.Strategy)
        "targeting", text (string player.Targeting)
        "firmScore", JsonValue.Create player.FirmScore
        "hand", lines (Hand.Serialize player.Hand)
    ]

/// An instant as JSON
let public Serialize (instant: Instant) : string =
    let json =
        fields [
            "event", lines (Event.Serialize instant.Event)
            "players", JsonArray(instant.Players |> List.map playerNode |> Array.ofList)
            "deck", lines (Deck.Serialize instant.Deck)
            "discards", lines (Deck.Serialize instant.Discards)
        ]

    json.ToJsonString()

let private linesOf (json: JsonElement) : string list = [ for line in json.EnumerateArray() -> line.GetString() ]

let private playerOf (json: JsonElement) : Player = {
    Name = json.GetProperty("name").GetString()
    Strategy = Strategy.Parse(json.GetProperty("strategy").GetString())
    Targeting = Targeting.Parse(json.GetProperty("targeting").GetString())
    FirmScore = json.GetProperty("firmScore").GetUInt32()
    Hand = Hand.Deserialize(linesOf (json.GetProperty "hand"))
}

/// Reads an instant back from the JSON Serialize writes
let public Deserialize (json: string) : Instant =
    use document = JsonDocument.Parse json
    let instant = document.RootElement

    {
        Event = Event.Deserialize(linesOf (instant.GetProperty "event"))
        Players = [
            for player in instant.GetProperty("players").EnumerateArray() -> playerOf player
        ]
        Deck = Deck.Deserialize(linesOf (instant.GetProperty "deck"))
        Discards = Deck.Deserialize(linesOf (instant.GetProperty "discards"))
    }
