/// What the apps at one table say to each other. A host plays the game and its
/// guests play from other apps, the terminal's or the web's: the codes that
/// connect them carry each side's session description, compressed, and once
/// connected the host sends every instant and every question put to a guest,
/// and the guest sends back its answers. A guest who joins, or comes back,
/// partway through is sent the game so far first. An instant is sent as the
/// files Persistence keeps it in, and a question names the players it is
/// about, whom the guest knows from the instants before it. Every message and
/// code is lines of text, the first saying what it is
module public Wire

open System
open System.Collections.Concurrent
open System.Globalization
open System.IO
open System.IO.Compression
open System.Text

open Flip7

/// What the apps say to each other changes with this, and an app refuses codes
/// from apps of another version, whose messages it might misread
[<Literal>]
let public Version = 1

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
    /// Host to guests: the instant at an index of the game, as the files
    /// Persistence keeps it in, by their names
    | Kept of index: int * files: Map<string, string>
    /// Host to guests: the table waits on a person's answer, asked once the
    /// instants before an index were written
    | Asking of at: int * name: string
    /// Host to a guest: a hit or stand for its seat, asked once the instants
    /// before an index were written, in a round and turn, of the player named,
    /// with the others still in the round and those finished this round. It is
    /// asked in just the state the instant before it holds
    | Prompted of at: int * round: uint * turn: uint * player: string * others: string list * finished: string list
    /// Host to a guest: an aim for its seat, asked once the instants before an
    /// index were written: the card, who aims it, and whom it can go to. It is
    /// asked partway through a draw, which no instant holds
    | Aiming of at: int * ask: Strategy.Ask * chooser: string * candidates: string list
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

/// Writes an instant through write, as Persistence keeps it, and answers the
/// files it is kept in, by their names, once all of it is written: a copy of
/// each file as it is written, so that a host sends just what it keeps
let public FilesOf (write: Persistence.InstantFileWriter) (instant: Instant) : Async<Map<string, string>> = async {
    let files = ConcurrentDictionary<string, string>()

    let! _ =
        Persistence.WriteInstantAsync
            (fun file contents -> async {
                do! write file contents
                files[file.Name] <- contents
            })
            instant

    return files |> Seq.map (fun file -> file.Key, file.Value) |> Map.ofSeq
}

/// Reads an instant back from the files Persistence keeps it in, by their
/// names, as it reads them through a host
let public InstantOf (files: Map<string, string>) : Async<Result<Instant, exn>> =
    Persistence.ReadInstantAsync(fun file -> async { return Map.tryFind file.Name files })

// Text written as lines, read a field at a time: a line, a number on a line,
// a list as how many it holds and then each on a line of its own, or a text
// as its length and then itself, over as many lines as it runs. A line holds
// no line break: names cannot (see Play.Check), and the rest are numbers and
// words. A text cut short, such as a code pasted in part, does not read
type private Fields(text: string) =
    let mutable at = 0

    member _.Line() : string =
        let ends =
            match text.IndexOf('\n', at) with
            | -1 -> text.Length
            | ends -> ends

        let line = text.Substring(at, ends - at)
        at <- min text.Length (ends + 1)
        line

    member fields.Number() : int =
        Int32.Parse(fields.Line(), NumberStyles.None, CultureInfo.InvariantCulture)

    member fields.Lines() : string list = [ for _ in 1 .. fields.Number() -> fields.Line() ]

    member fields.Text() : string =
        let length = fields.Number()
        let text' = text.Substring(at, length)
        at <- min text.Length (at + length + 1)
        text'

// Writes fields as Fields reads them
let private line (value: string) : string list = [ value ]
let private number (value: int) : string list = [ string value ]
let private lines (values: string list) : string list = string values.Length :: values
let private text (value: string) : string list = [ string value.Length; value ]
let private written (fields: string list list) : string =
    fields |> List.concat |> String.concat "\n"

// What the codes start with, so that a code can be told from other text
[<Literal>]
let private Scheme = "flip7"

// A code's text: its fields after the version, deflated and written in
// base64url, which survives a link's fragment, a chat app and a terminal
// untouched
let private encode (fields: string list list) : string =
    use compressed = new MemoryStream()

    do
        use deflate = new DeflateStream(compressed, CompressionLevel.SmallestSize)
        let bytes = Encoding.UTF8.GetBytes(written (number Version :: fields))
        deflate.Write(bytes, 0, bytes.Length)

    Scheme + Buffers.Text.Base64Url.EncodeToString(compressed.ToArray())

// What a code of a kind holds, read from text that holds the code: a link to
// the web app with the code after #join=, or the code alone. Whitespace is
// dropped, so a code copied off a screen in lines reads whole. A code is its
// version, the kind of code it is, invite or reply, and then its fields, and
// other says what is wrong with a code of the other kind
let private decode
    (what: string)
    (kind: string)
    (other: string)
    (read: Fields -> 'T)
    (text: string)
    : Result<'T, string> =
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
        let fields = Fields(reader.ReadToEnd())

        if fields.Number() <> Version then
            Error $"that is {what} from another version of flip7, which this one cannot join"
        else
            match fields.Line() with
            | read' when read' = kind -> Ok(read fields)
            | "invite"
            | "reply" -> Error other
            | _ -> Error $"that is not all of {what} yet"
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
    encode [
        line "invite"
        line invite.From
        line invite.Seat
        text (trimmed invite.Offer)
    ]

/// The code of a reply
let public ReplyCode (reply: Reply) : string =
    encode [ line "reply"; line reply.Seat; text (trimmed reply.Answer) ]

/// A link to the web app that joins with an invitation's code
let public Link (address: string) (code: string) : string = $"{address}#join={code}"

/// Reads an invitation from text holding its code or a link with it, or says
/// what is wrong with the text
let public ReadInvite (text: string) : Result<Invite, string> =
    text
    |> decode
        "an invite"
        "invite"
        "that is a reply, which goes to whoever invited you"
        (fun fields ->
            let from = fields.Line()
            let seat = fields.Line()
            { From = from; Seat = seat; Offer = fields.Text() }
        )

/// Reads a reply from text holding its code, or says what is wrong with the
/// text
let public ReadReply (text: string) : Result<Reply, string> =
    text
    |> decode
        "a reply"
        "reply"
        "that is the invite you sent, not the reply to it"
        (fun fields ->
            let seat = fields.Line()
            { Seat = seat; Answer = fields.Text() }
        )

let private asks: Strategy.Ask list = [
    Strategy.Ask.WhoToFreeze
    Strategy.Ask.WhoReceivesDeal3
    Strategy.Ask.WhoReceivesSecondChance
]

/// Converts a message to the text Deserialize reads back
let public Serialize (message: Message) : string =
    let fields =
        match message with
        | Seating waiting -> [ line "seating"; lines waiting ]
        | Started(game, kept) -> [ line "started"; line game; number kept ]
        | Kept(index, files) -> [
            line "kept"
            number index
            number files.Count
            for KeyValue(name, contents) in files do
                line name
                text contents
          ]
        | Asking(at, name) -> [ line "asking"; number at; line name ]
        | Prompted(at, round, turn, player, others, finished) -> [
            line "prompted"
            number at
            number (int round)
            number (int turn)
            line player
            lines others
            lines finished
          ]
        | Aiming(at, ask, chooser, candidates) -> [
            line "aiming"
            number at
            line (string ask)
            line chooser
            lines candidates
          ]
        | Notice notice -> [ line "notice"; line notice ]
        | Ended said -> [ line "ended"; lines said ]
        | Answered(at, choice) -> [ line "answered"; number at; line (string choice) ]
        | Aimed(at, name) -> [ line "aimed"; number at; line name ]
        | Left -> [ line "left" ]

    written fields

/// Reads a message back from the text Serialize writes, or says why it cannot
let public Deserialize (message: string) : Result<Message, string> =
    try
        let fields = Fields message

        match fields.Line() with
        | "seating" -> Ok(Seating(fields.Lines()))
        | "started" ->
            let game = fields.Line()
            Ok(Started(game, fields.Number()))
        | "kept" ->
            let index = fields.Number()

            let files = [
                for _ in 1 .. fields.Number() do
                    let name = fields.Line()
                    name, fields.Text()
            ]

            Ok(Kept(index, Map.ofList files))
        | "asking" ->
            let at = fields.Number()
            Ok(Asking(at, fields.Line()))
        | "prompted" ->
            let at = fields.Number()
            let round = fields.Number()
            let turn = fields.Number()
            let player = fields.Line()
            let others = fields.Lines()
            Ok(Prompted(at, uint round, uint turn, player, others, fields.Lines()))
        | "aiming" ->
            let at = fields.Number()
            let ask = fields.Line()

            match asks |> List.tryFind (fun candidate -> string candidate = ask) with
            | None -> Error $"no card is aimed as {ask}"
            | Some ask ->
                let chooser = fields.Line()
                Ok(Aiming(at, ask, chooser, fields.Lines()))
        | "notice" -> Ok(Notice(fields.Line()))
        | "ended" -> Ok(Ended(fields.Lines()))
        | "answered" ->
            let at = fields.Number()

            match fields.Line() with
            | "Hit" -> Ok(Answered(at, Strategy.Hit))
            | "Stand" -> Ok(Answered(at, Strategy.Stand))
            | choice -> Error $"{choice} is neither a hit nor a stand"
        | "aimed" ->
            let at = fields.Number()
            Ok(Aimed(at, fields.Line()))
        | "left" -> Ok Left
        | kind -> Error $"no message is of type {kind}"
    with error ->
        Error error.Message
