/// Instants as the page keeps them in IndexedDB: JSON with the event, the
/// players, the deck and the discards as fields. Cards are written the way
/// Card prints and parses them, and an event as its kind and its fields
module public BrowserPersistence

open System.Collections.Generic
open System.Text.Json
open System.Text.Json.Nodes

open Flip7

let private text (value: string) : JsonNode = JsonValue.Create value

let private number (value: uint) : JsonNode = JsonValue.Create value

let private array (values: JsonNode seq) : JsonNode = JsonArray(Array.ofSeq values)

let private fields (fields: (string * JsonNode) list) : JsonNode =
    JsonObject(fields |> List.map KeyValuePair)

let private cardsNode (cards: Card seq) : JsonNode =
    cards |> Seq.map (string >> text) |> array

let private deckNode (deck: Deck) : JsonNode =
    fields [ for KeyValue(card, count) in deck -> string card, number count ]

let private eventNode (event: Event) : JsonNode =
    let kind (name: string) (rest: (string * JsonNode) list) = fields (("kind", text name) :: rest)

    match event with
    | TableSeated -> kind "TableSeated" []
    | Drew(name, card) -> kind "Drew" [ "name", text name; "card", text (string card) ]
    | Stood name -> kind "Stood" [ "name", text name ]
    | Busted(name, card) -> kind "Busted" [ "name", text name; "card", text (string card) ]
    | Froze(source, target) -> kind "Froze" [ "source", text source; "target", text target ]
    | SecondChancePassed(source, target) -> kind "SecondChancePassed" [ "source", text source; "target", text target ]
    | SecondChanceDiscarded name -> kind "SecondChanceDiscarded" [ "name", text name ]
    | Dealt3(source, target, cards, passed) ->
        kind "Dealt3" [
            "source", text source
            "target", text target
            "cards", cardsNode cards
            "passed", passed |> Seq.map text |> array
        ]
    | Flip7Achieved name -> kind "Flip7Achieved" [ "name", text name ]
    | Edited name -> kind "Edited" [ "name", text name ]
    | RoundEnded scores ->
        kind "RoundEnded" [
            "scores", fields [ for KeyValue(name, score) in scores -> name, number score ]
        ]

let private playerNode (player: Player) : JsonNode =
    fields [
        "name", text player.Name
        "strategy", text (string player.Strategy)
        "targeting", text (string player.Targeting)
        "firmScore", number player.FirmScore
        "hand", cardsNode player.Hand
    ]

/// An instant as JSON
let public Serialize (instant: Instant) : string =
    let json =
        fields [
            "event", eventNode instant.Event
            "players", instant.Players |> Seq.map playerNode |> array
            "deck", deckNode instant.Deck
            "discards", deckNode instant.Discards
        ]

    json.ToJsonString()

let private textOf (json: JsonElement) (name: string) : string = json.GetProperty(name).GetString()

let private cardsOf (json: JsonElement) : Card list = [
    for card in json.EnumerateArray() -> Card.Parse(card.GetString())
]

let private deckOf (json: JsonElement) : Deck =
    Map [
        for card in json.EnumerateObject() -> Card.Parse card.Name, card.Value.GetUInt32()
    ]

let private eventOf (json: JsonElement) : Event =
    let field = textOf json

    match field "kind" with
    | "TableSeated" -> TableSeated
    | "Drew" -> Drew(field "name", Card.Parse(field "card"))
    | "Stood" -> Stood(field "name")
    | "Busted" -> Busted(field "name", Card.Parse(field "card"))
    | "Froze" -> Froze(field "source", field "target")
    | "SecondChancePassed" -> SecondChancePassed(field "source", field "target")
    | "SecondChanceDiscarded" -> SecondChanceDiscarded(field "name")
    | "Dealt3" ->
        Dealt3(
            field "source",
            field "target",
            cardsOf (json.GetProperty "cards"),
            [ for name in json.GetProperty("passed").EnumerateArray() -> name.GetString() ]
        )
    | "Flip7Achieved" -> Flip7Achieved(field "name")
    | "Edited" -> Edited(field "name")
    | "RoundEnded" ->
        RoundEnded(
            Map [
                for score in json.GetProperty("scores").EnumerateObject() -> score.Name, score.Value.GetUInt32()
            ]
        )
    | kind -> raise (JsonException $"Unknown event kind: {kind}")

let private playerOf (json: JsonElement) : Player = {
    Name = textOf json "name"
    Strategy = Strategy.Parse(textOf json "strategy")
    Targeting = Targeting.Parse(textOf json "targeting")
    FirmScore = json.GetProperty("firmScore").GetUInt32()
    Hand = cardsOf (json.GetProperty "hand")
}

/// Reads an instant back from the JSON Serialize writes
let public Deserialize (json: string) : Instant =
    use document = JsonDocument.Parse json
    let instant = document.RootElement

    {
        Event = eventOf (instant.GetProperty "event")
        Players = [
            for player in instant.GetProperty("players").EnumerateArray() -> playerOf player
        ]
        Deck = deckOf (instant.GetProperty "deck")
        Discards = deckOf (instant.GetProperty "discards")
    }
