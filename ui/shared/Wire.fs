/// What the apps at one table say to each other. A host plays the game and its
/// guests play from other apps, the terminal's or the web's: the codes that
/// connect them carry each side's session description, compressed, and once
/// connected the host sends every instant and every question put to a guest,
/// and the guest sends back its answers. A guest who joins, or comes back,
/// partway through is sent the game so far first. Every message is a JSON
/// object named by its type
module public Wire

open System
open System.IO
open System.IO.Compression
open System.Text
open System.Text.Json
open System.Text.Json.Nodes

open Flip7

/// What the apps say to each other changes with this, and an app refuses codes
/// from apps of another version, whose messages it might misread
[<Literal>]
let public Version = 1

/// A hit or stand the engine asks a person: the round and turn, how many
/// instants were written before it was asked, which is where it is shown, the
/// player asked, the others still in the round, those finished this round,
/// and the decks
type public Prompt = {
    Round: uint
    Turn: uint
    At: int
    Player: Player
    Others: Player list
    Finished: Player list
    Deck: Deck
    Discards: Deck
}

/// An action card a person has to give to someone: how many instants were
/// written before it was asked, what is aimed, who aims it, whom at, and the
/// decks. There is no round or turn here: a targeting decider is not told them
type public Aim = {
    At: int
    Ask: Strategy.Ask
    Chooser: Player
    Candidates: Player list
    Deck: Deck
    Discards: Deck
}

/// An invitation to a seat: who sends it, the seat, and the host's offer
type public Invite = { From: string; Seat: string; Offer: string }

/// A guest's reply to an invitation: the seat and the guest's answer
type public Reply = { Seat: string; Answer: string }

/// What a host and its guests send each other once connected
type public Message =
    /// Host to guests, before the game: whom the table still waits on to join
    | Seating of waiting: string list
    /// Host to a guest, once the game starts or once the guest comes back:
    /// the game, by the name the app that dealt it keeps it as, and how many
    /// of its instants were kept before then, which are sent next
    | Started of game: string * kept: int
    /// Host to guests: the instant at an index of the game
    | Kept of index: int * instant: Instant
    /// Host to guests: the table waits on a person's answer, asked once the
    /// instants before an index were written
    | Asking of at: int * name: string
    /// Host to a guest: a hit or stand for its seat
    | Prompted of Prompt
    /// Host to a guest: an aim for its seat
    | Aiming of Aim
    /// Host to guests: news of the table, such as who dropped or came back
    | Notice of text: string
    /// Host to guests: the game is over, or the host left it, with what the
    /// host had to say at the end
    | Ended of said: string list
    /// Guest to host: the answer to the hit or stand asked at an index
    | Answered of at: int * choice: Strategy.HitOrStand
    /// Guest to host: whom the aim asked at an index goes to
    | Aimed of at: int * name: string
    /// Guest to host: the guest has left the table
    | Left

// Each takes a value of one type, so JsonValue.Create is that type's own
// overload, which trimming keeps, rather than its generic one, which needs
// reflection
let private text (value: string) : JsonNode = JsonValue.Create value
let private number (value: int) : JsonNode = JsonValue.Create value
let private count (value: uint) : JsonNode = JsonValue.Create value

let private texts (values: string list) : JsonNode =
    values |> List.map text |> List.toArray |> JsonArray :> JsonNode

// What the codes start with, so that a code can be told from other text
[<Literal>]
let private Scheme = "flip7"

// A code's text: a JSON object, deflated and written in base64url, which
// survives a link's fragment, a chat app and a terminal untouched
let private encode (json: JsonObject) : string =
    json["version"] <- number Version
    use compressed = new MemoryStream()

    do
        use deflate = new DeflateStream(compressed, CompressionLevel.SmallestSize)
        let bytes = Encoding.UTF8.GetBytes(json.ToJsonString())
        deflate.Write(bytes, 0, bytes.Length)

    Scheme + Buffers.Text.Base64Url.EncodeToString(compressed.ToArray())

// The JSON object a code holds, from text that holds the code: a link to the
// web app with the code after #join=, or the code alone. Whitespace is
// dropped, so a code copied off a screen in lines reads whole
let private decode (what: string) (text: string) : Result<JsonElement, string> =
    let text = String(text |> Seq.filter (Char.IsWhiteSpace >> not) |> Seq.toArray)

    let code =
        match text.LastIndexOf("#join=", StringComparison.Ordinal) with
        | -1 -> text
        | index -> text.Substring(index + "#join=".Length)

    if not (code.StartsWith(Scheme, StringComparison.Ordinal)) then
        Error $"that is not {what}"
    else

    try
        let bytes = Buffers.Text.Base64Url.DecodeFromChars(code.AsSpan(Scheme.Length))
        use deflate = new DeflateStream(new MemoryStream(bytes), CompressionMode.Decompress)
        use reader = new StreamReader(deflate, Encoding.UTF8)
        use document = JsonDocument.Parse(reader.ReadToEnd())
        let json = document.RootElement.Clone()

        match json.TryGetProperty "version" with
        | true, version when version.GetInt32() = Version -> Ok json
        | _ -> Error $"that is {what} from another version of flip7, which this one cannot join"
    with _ ->
        Error $"that is not all of {what} yet"

// What a session description needs for two apps to connect over a data
// channel, which is all a code carries, so that codes stay short enough to
// copy off a screen. The lines a browser adds for media or for information
// alone are dropped, as are the candidates over TCP, which neither app takes a
// connection on, and every detail of a candidate past its type but the address
// it was found from, which parsers read in place of their own
let private trimmed (description: string) : string =
    let unneeded = [ "a=extmap-allow-mixed"; "a=msid-semantic"; "a=ice-options" ]

    let candidate (line: string) : string option =
        let fields = line.Split ' '

        match fields |> Array.tryFindIndex ((=) "typ") with
        | _ when fields.Length > 2 && fields[2].ToLowerInvariant() <> "udp" -> None
        | Some at when at + 1 < fields.Length ->
            let kept = fields |> Array.take (at + 2)

            let related =
                match fields |> Array.tryFindIndex ((=) "raddr") with
                | Some raddr when raddr + 3 < fields.Length && fields[raddr + 2] = "rport" -> fields[raddr .. raddr + 3]
                | _ -> [||]

            Some(String.Join(' ', Array.append kept related))
        | _ -> Some line

    description.Split([| "\r\n"; "\n" |], StringSplitOptions.RemoveEmptyEntries)
    |> Array.choose (fun line ->
        if
            unneeded
            |> List.exists (fun start -> line.StartsWith(start, StringComparison.Ordinal))
        then
            None
        elif line.StartsWith("a=candidate:", StringComparison.Ordinal) then
            candidate line
        else
            Some line
    )
    |> Array.map (fun line -> line + "\r\n")
    |> String.concat ""

/// The code of an invitation
let public InviteCode (invite: Invite) : string =
    let json = JsonObject()
    json["from"] <- text invite.From
    json["seat"] <- text invite.Seat
    json["offer"] <- text (trimmed invite.Offer)
    encode json

/// The code of a reply
let public ReplyCode (reply: Reply) : string =
    let json = JsonObject()
    json["seat"] <- text reply.Seat
    json["answer"] <- text (trimmed reply.Answer)
    encode json

/// A link to the web app that joins with an invitation's code
let public Link (address: string) (code: string) : string = $"{address}#join={code}"

/// Reads an invitation from text holding its code or a link with it, or says
/// what is wrong with the text
let public ReadInvite (text: string) : Result<Invite, string> =
    decode "an invite" text
    |> Result.bind (fun json ->
        match json.TryGetProperty "offer" with
        | true, offer ->
            Ok {
                From = json.GetProperty("from").GetString()
                Seat = json.GetProperty("seat").GetString()
                Offer = offer.GetString()
            }
        | false, _ -> Error "that is a reply, which goes to whoever invited you"
    )

/// Reads a reply from text holding its code, or says what is wrong with the
/// text
let public ReadReply (text: string) : Result<Reply, string> =
    decode "a reply" text
    |> Result.bind (fun json ->
        match json.TryGetProperty "answer" with
        | true, answer ->
            Ok {
                Seat = json.GetProperty("seat").GetString()
                Answer = answer.GetString()
            }
        | false, _ -> Error "that is the invite you sent, not the reply to it"
    )

let private asks: Strategy.Ask list = [
    Strategy.Ask.WhoToFreeze
    Strategy.Ask.WhoReceivesDeal3
    Strategy.Ask.WhoReceivesSecondChance
]

// The lines that an event's, a deck's or a hand's own Serialize writes, as an
// array of them, and back
let private lines (values: string seq) : JsonNode =
    values |> Seq.map text |> Seq.toArray |> JsonArray :> JsonNode

let private linesOf (json: JsonElement) : string list = [ for line in json.EnumerateArray() -> line.GetString() ]

// A player as an object with its name, strategy, targeting, firm score and
// hand, and back
let private player (player: Player) : JsonNode =
    let json = JsonObject()
    json["name"] <- text player.Name
    json["strategy"] <- text (string player.Strategy)
    json["targeting"] <- text (string player.Targeting)
    json["firmScore"] <- count player.FirmScore
    json["hand"] <- player.Hand |> Hand.Serialize |> lines
    json

let private playerOf (json: JsonElement) : Player = {
    Name = json.GetProperty("name").GetString()
    Strategy = Strategy.Parse(json.GetProperty("strategy").GetString())
    Targeting = Targeting.Parse(json.GetProperty("targeting").GetString())
    FirmScore = json.GetProperty("firmScore").GetUInt32()
    Hand = json.GetProperty "hand" |> linesOf |> Hand.Deserialize
}

let private players (players: Player list) : JsonNode =
    players |> List.map player |> List.toArray |> JsonArray :> JsonNode

let private playersOf (json: JsonElement) : Player list =
    json.EnumerateArray() |> Seq.map playerOf |> List.ofSeq

let private deck (deck: Deck) : JsonNode = deck |> Deck.Serialize |> lines

let private deckOf (json: JsonElement) : Deck = json |> linesOf |> Deck.Deserialize

// An instant as an object with its event, players, deck and discards, and back
let private instant (instant: Instant) : JsonNode =
    let json = JsonObject()
    json["event"] <- instant.Event |> Event.Serialize |> lines
    json["deck"] <- deck instant.Deck
    json["discards"] <- deck instant.Discards
    json["players"] <- players instant.Players
    json

let private instantOf (json: JsonElement) : Instant = {
    Event = json.GetProperty "event" |> linesOf |> Event.Deserialize
    Deck = json.GetProperty "deck" |> deckOf
    Discards = json.GetProperty "discards" |> deckOf
    Players = json.GetProperty "players" |> playersOf
}

/// Converts a message to the JSON Deserialize reads back
let public Serialize (message: Message) : string =
    let json = JsonObject()

    let fields (kind: string) (pairs: (string * JsonNode) list) =
        json["type"] <- text kind

        for name, value in pairs do
            json[name] <- value

    match message with
    | Seating waiting -> fields "seating" [ "waiting", texts waiting ]
    | Started(game, kept) -> fields "started" [ "game", text game; "kept", number kept ]
    | Kept(index, kept) -> fields "kept" [ "index", number index; "instant", instant kept ]
    | Asking(at, name) -> fields "asking" [ "at", number at; "name", text name ]
    | Prompted prompt ->
        fields "prompted" [
            "at", number prompt.At
            "round", count prompt.Round
            "turn", count prompt.Turn
            "player", player prompt.Player
            "others", players prompt.Others
            "finished", players prompt.Finished
            "deck", deck prompt.Deck
            "discards", deck prompt.Discards
        ]
    | Aiming aim ->
        fields "aiming" [
            "at", number aim.At
            "ask", text (string aim.Ask)
            "chooser", player aim.Chooser
            "candidates", players aim.Candidates
            "deck", deck aim.Deck
            "discards", deck aim.Discards
        ]
    | Notice notice -> fields "notice" [ "text", text notice ]
    | Ended said -> fields "ended" [ "said", texts said ]
    | Answered(at, choice) -> fields "answered" [ "at", number at; "choice", text (string choice) ]
    | Aimed(at, name) -> fields "aimed" [ "at", number at; "name", text name ]
    | Left -> fields "left" []

    json.ToJsonString()

/// Reads a message back from the JSON Serialize writes, or says why it cannot
let public Deserialize (message: string) : Result<Message, string> =
    try
        use document = JsonDocument.Parse message
        let json = document.RootElement
        let field (name: string) = json.GetProperty name
        let texts (name: string) = [ for value in (field name).EnumerateArray() -> value.GetString() ]

        match (field "type").GetString() with
        | "seating" -> Ok(Seating(texts "waiting"))
        | "started" -> Ok(Started((field "game").GetString(), (field "kept").GetInt32()))
        | "kept" -> Ok(Kept((field "index").GetInt32(), instantOf (field "instant")))
        | "asking" -> Ok(Asking((field "at").GetInt32(), (field "name").GetString()))
        | "prompted" ->
            Ok(
                Prompted {
                    Round = (field "round").GetUInt32()
                    Turn = (field "turn").GetUInt32()
                    At = (field "at").GetInt32()
                    Player = playerOf (field "player")
                    Others = playersOf (field "others")
                    Finished = playersOf (field "finished")
                    Deck = deckOf (field "deck")
                    Discards = deckOf (field "discards")
                }
            )
        | "aiming" ->
            let ask = (field "ask").GetString()

            match asks |> List.tryFind (fun candidate -> string candidate = ask) with
            | None -> Error $"no card is aimed as {ask}"
            | Some ask ->
                Ok(
                    Aiming {
                        At = (field "at").GetInt32()
                        Ask = ask
                        Chooser = playerOf (field "chooser")
                        Candidates = playersOf (field "candidates")
                        Deck = deckOf (field "deck")
                        Discards = deckOf (field "discards")
                    }
                )
        | "notice" -> Ok(Notice((field "text").GetString()))
        | "ended" -> Ok(Ended(texts "said"))
        | "answered" ->
            match (field "choice").GetString() with
            | "Hit" -> Ok(Answered((field "at").GetInt32(), Strategy.Hit))
            | "Stand" -> Ok(Answered((field "at").GetInt32(), Strategy.Stand))
            | choice -> Error $"{choice} is neither a hit nor a stand"
        | "aimed" -> Ok(Aimed((field "at").GetInt32(), (field "name").GetString()))
        | "left" -> Ok Left
        | kind -> Error $"no message is of type {kind}"
    with error ->
        Error error.Message
