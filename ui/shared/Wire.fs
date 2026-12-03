/// What the apps at one table say to each other. A host plays the game and its
/// guests play from other apps, the terminal's or the web's: the codes that
/// connect them carry each side's session description, compressed, and once
/// connected the host sends every instant and every question put to a guest,
/// and the guest sends back its answers. A guest who joins, or comes back,
/// partway through is sent the game so far first. An instant is sent as the
/// files Persistence keeps it in, and a question names the players it is
/// about, whom the guest knows from the instants before it. Every message and
/// code is JSON, as System.Text.Json writes F# records and unions
module public Wire

open System
open System.Collections.Concurrent
open System.Diagnostics.CodeAnalysis
open System.IO
open System.IO.Compression
open System.Runtime.CompilerServices
open System.Text.Encodings.Web
open System.Text.Json
open System.Text.Json.Serialization.Metadata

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

/// What a code holds: an invitation, or the reply to one
[<RequireQualifiedAccess>]
type public Code =
    | Invite of invite: Invite
    | Reply of reply: Reply

/// A code as it is written: the version of the app that wrote it, which every
/// version writes, and what the code holds. It and Code are public because
/// System.Text.Json writes only public members, and F# makes every member of
/// a private or internal type internal
type public Coded = { Version: int; Code: Code }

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

// What System.Text.Json writes and reads the messages and codes by:
// reflection, which a trimmed app such as the published web app turns off
// unless it is asked for by name, as here. Trimming keeps only what code
// names, so this names what reflection reads: every member of the types sent,
// and what of FSharp.Core System.Text.Json looks up by name, a generic method
// by its name and count of type parameters. It is never inlined, so that
// trimming sees it called and keeps what it names
[<MethodImpl(MethodImplOptions.NoInlining)>]
[<DynamicDependency(DynamicallyAccessedMemberTypes.All, typeof<Coded>)>]
[<DynamicDependency(DynamicallyAccessedMemberTypes.All, typeof<Code>)>]
[<DynamicDependency(DynamicallyAccessedMemberTypes.All, typeof<Invite>)>]
[<DynamicDependency(DynamicallyAccessedMemberTypes.All, typeof<Reply>)>]
[<DynamicDependency(DynamicallyAccessedMemberTypes.All, typeof<Message>)>]
[<DynamicDependency(DynamicallyAccessedMemberTypes.All, typeof<Strategy.Ask>)>]
[<DynamicDependency(DynamicallyAccessedMemberTypes.All, typeof<Strategy.HitOrStand>)>]
[<DynamicDependency("get_SourceConstructFlags", "Microsoft.FSharp.Core.CompilationMappingAttribute", "FSharp.Core")>]
[<DynamicDependency("OfSeq``1", "Microsoft.FSharp.Collections.ListModule", "FSharp.Core")>]
[<DynamicDependency("OfSeq``2", "Microsoft.FSharp.Collections.MapModule", "FSharp.Core")>]
[<DynamicDependency("GetUnionCases", "Microsoft.FSharp.Reflection.FSharpType", "FSharp.Core")>]
[<DynamicDependency("PreComputeUnionConstructor", "Microsoft.FSharp.Reflection.FSharpValue", "FSharp.Core")>]
[<DynamicDependency("PreComputeUnionReader", "Microsoft.FSharp.Reflection.FSharpValue", "FSharp.Core")>]
[<DynamicDependency("PreComputeUnionTagReader", "Microsoft.FSharp.Reflection.FSharpValue", "FSharp.Core")>]
[<DynamicDependency(DynamicallyAccessedMemberTypes.All, "Microsoft.FSharp.Reflection.UnionCaseInfo", "FSharp.Core")>]
let private resolver () : IJsonTypeInfoResolver = DefaultJsonTypeInfoResolver()

// How messages and codes are written: as System.Text.Json writes them, with
// only what JSON itself needs escaped, since none of it is read as HTML, so a
// session description's + signs and a name's letters are kept as they are
let private options =
    JsonSerializerOptions(TypeInfoResolver = resolver (), Encoder = JavaScriptEncoder.UnsafeRelaxedJsonEscaping)

// What the codes start with, so that a code can be told from other text
[<Literal>]
let private Scheme = "flip7"

// A code's text: what it holds, as JSON, deflated and written in base64url,
// which survives a link's fragment, a chat app and a terminal untouched
let private encode (code: Code) : string =
    use compressed = new MemoryStream()

    do
        use deflate = new DeflateStream(compressed, CompressionLevel.SmallestSize)
        JsonSerializer.Serialize<Coded>(deflate, { Version = Version; Code = code }, options)

    Scheme + Buffers.Text.Base64Url.EncodeToString(compressed.ToArray())

// What a code holds, read from text that holds the code: a link to the web app
// with the code after #join=, or the code alone. Whitespace is dropped, so a
// code copied off a screen in lines reads whole. A code's version is read
// before anything else in it, so that a code from another version is told
// apart however else it differs, and other says what is wrong with a code of
// the other kind
let private decode (what: string) (other: string) (read: Code -> 'T option) (text: string) : Result<'T, string> =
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
        use document = JsonDocument.Parse(deflate)

        if document.RootElement.GetProperty("Version").GetInt32() <> Version then
            Error $"that is {what} from another version of flip7, which this one cannot join"
        else
            match read (JsonSerializer.Deserialize<Coded>(document, options)).Code with
            | Some value -> Ok value
            | None -> Error other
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
    encode (Code.Invite { invite with Offer = trimmed invite.Offer })

/// The code of a reply
let public ReplyCode (reply: Reply) : string =
    encode (Code.Reply { reply with Answer = trimmed reply.Answer })

/// A link to the web app that joins with an invitation's code
let public Link (address: string) (code: string) : string = $"{address}#join={code}"

/// Reads an invitation from text holding its code or a link with it, or says
/// what is wrong with the text
let public ReadInvite (text: string) : Result<Invite, string> =
    text
    |> decode
        "an invite"
        "that is a reply, which goes to whoever invited you"
        (function
        | Code.Invite invite -> Some invite
        | Code.Reply _ -> None
        )

/// Reads a reply from text holding its code, or says what is wrong with the
/// text
let public ReadReply (text: string) : Result<Reply, string> =
    text
    |> decode
        "a reply"
        "that is the invite you sent, not the reply to it"
        (function
        | Code.Reply reply -> Some reply
        | Code.Invite _ -> None
        )

/// Writes a message as the JSON Deserialize reads back
let public Serialize (message: Message) : string =
    JsonSerializer.Serialize(message, options)

/// Reads a message back from the JSON Serialize writes, or says why it cannot
let public Deserialize (message: string) : Result<Message, string> =
    try
        match JsonSerializer.Deserialize<Message>(message, options) with
        | read when isNull (box read) -> Error "no message is null"
        | read -> Ok read
    with error ->
        Error error.Message
