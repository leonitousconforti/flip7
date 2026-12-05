/// Where the players at a table connect, before the game starts or to come
/// back to it partway through. A host invites a player to each seat it keeps
/// for one, an invitation each, and takes the reply each player sends back; a
/// player joins from an invitation and sends back the reply it makes. The
/// codes are carried by hand, copied and pasted between devices, so no server
/// is needed to connect them
module public Lobby

open System
open System.Collections.Concurrent

open Flip7

// How long a connection may take once the reply is in, before the seat is
// invited again
let private connectSeconds = 45

// What went wrong, as the error that started it says it, rather than as the
// task that carried it does
let rec private reason (error: exn) : string =
    match error with
    | :? AggregateException as error when error.InnerExceptions.Count = 1 -> reason error.InnerException
    | error -> error.Message

// How many columns a line of a code takes, after the two it is indented by
let private codeColumns = 78

// The characters a code, or a link to the web app with one, is written in,
// which is all a field takes, so that other keys can mean something else
// there: a space copies, say. Letters and digits typed one at a time are
// taken too, so a code can be typed in by hand
let private codeCharacter (character: char) : bool =
    Char.IsAsciiLetterOrDigit character || "-_:/.#=?&%+~".Contains character

// What a key does to a field: a code's character joins it and backspace takes
// the last one off. None for any other key
let private typed (key: Mvu.Key) (field: string) : string option =
    match key.Key with
    | ConsoleKey.Backspace -> Some(field.Substring(0, max 0 (field.Length - 1)))
    | _ when codeCharacter key.KeyChar -> Some(field + string key.KeyChar)
    | _ -> None

/// The invitations to the seats at a table, from the players named as from.
/// A seat's is made when first asked for and kept until it is answered, so an
/// invitation already sent stays good however often its seat comes on screen,
/// and an answer that cannot connect has the seat invited afresh
type public Invitations(host: Mvu.Host, from: string) =
    let offered =
        ConcurrentDictionary<string, Lazy<Threading.Tasks.Task<string * (string -> Async<Mvu.Peer>)>>>()

    /// The code of a seat's invitation, made unless one is out. An offer that
    /// could not be made is made afresh when next asked for
    member _.Code(seat: string) : Async<string> = async {
        let made =
            offered.GetOrAdd(seat, fun _ -> lazy (Async.StartAsTask host.Multiplayer.Offer))

        try
            let! description, _ = made.Value |> Async.Await
            return Wire.InviteCode { From = from; Seat = seat; Offer = description }
        with error ->
            offered.TryRemove(Collections.Generic.KeyValuePair(seat, made)) |> ignore
            return raise error
    }

    /// Connects a seat with the answer to its invitation. An invitation is
    /// answered once, so the seat is invited afresh from then on, connected or
    /// not
    member _.Connect(seat: string, answer: string) : Async<Mvu.Peer> = async {
        match offered.TryRemove seat with
        | true, offer ->
            let! _, accept = offer.Value |> Async.Await
            return! accept answer
        | false, _ -> return invalidOp $"{seat} has no invite out"
    }

// How far a seat's invitation has got
type private Standing =
    // Nothing is made yet: the first heartbeat turns every seat to Offering
    | Uninvited
    // Its offer is being made: turning a seat to this is what requests it
    | Offering
    // Its invitation is out, awaiting the reply
    | Invited of code: string
    // The reply was taken and the connection is being made: turning a seat to
    // this is what makes it
    | Connecting of code: string * answer: string
    // The player has joined
    | Joined
    // No offer could be made, which another try would not mend
    | Broken of problem: string

type private Hosting = {
    // Every seat invited, in order, and how far its invitation has got
    Seats: (string * Standing) list
    // The seat whose invitation is on screen
    Shown: string
    // The reply being typed or pasted
    Typed: string
    // What to say under the screen: a problem with the reply, or whether the
    // invitation was copied
    Notice: string option
    // The text to copy: turning this on is what copies it
    Copying: string option
    Quit: bool
}

type private HostingMsg =
    | Pressed of Mvu.Key
    | Offered of seat: string * code: string
    | Unoffered of seat: string * problem: string
    | Connected of seat: string
    | Failed of seat: string * problem: string
    | Copied of bool
    | Tick

type private HostingEffect =
    | MakeOffer of seat: string
    | Connect of seat: string * answer: string
    | CopyText of string

let private standingOf (seat: string) (model: Hosting) : Standing =
    model.Seats |> List.find (fun (name, _) -> name = seat) |> snd

let private standing (seat: string) (standing: Standing) (model: Hosting) : Hosting = {
    model with
        Seats =
            model.Seats
            |> List.map (fun (name, was) -> if name = seat then name, standing else name, was)
}

let private everyoneJoined (model: Hosting) : bool =
    model.Seats |> List.forall (fun (_, standing) -> standing = Joined)

// Takes the reply typed so far. One that does not read yet is kept, since a
// code copied off a screen in lines is pasted with a line break after each,
// which arrives as enter, and the lines after it still have to join it
let private takeReply (model: Hosting) : Hosting =
    if model.Typed = "" then
        model
    else

    match Wire.ReadReply model.Typed with
    | Error problem -> { model with Notice = Some problem }
    | Ok reply ->
        let model = { model with Typed = "" }

        match model.Seats |> List.tryFind (fun (name, _) -> name = reply.Seat) with
        | None -> {
            model with
                Notice = Some $"nobody named {reply.Seat} is invited to this table"
          }
        | Some(_, Invited code) -> {
            standing reply.Seat (Connecting(code, reply.Answer)) model with
                Shown = reply.Seat
                Notice = None
          }
        | Some(_, Joined) -> {
            model with
                Notice = Some $"{reply.Seat} has already joined"
          }
        | Some(_, Connecting _) -> {
            model with
                Notice = Some $"{reply.Seat} is already connecting"
          }
        | Some _ -> {
            model with
                Notice = Some $"{reply.Seat} has no invite out yet"
          }

// A lobby partway through a game invites players back to the seats they left,
// over the game, which goes on underneath, rather than before it is dealt
let private hostingUpdate (address: string) (during: bool) (msg: HostingMsg) (model: Hosting) : Hosting =
    match msg with
    | Tick -> {
        model with
            Seats =
                model.Seats
                |> List.map (fun (name, standing) -> name, (if standing = Uninvited then Offering else standing))
      }
    | Offered(seat, code) -> standing seat (Invited code) model
    | Unoffered(seat, problem) -> standing seat (Broken problem) model
    // The next seat still to join comes on screen
    | Connected seat ->
        let model = standing seat Joined model

        {
            model with
                Shown =
                    model.Seats
                    |> List.tryFind (fun (_, standing) -> standing <> Joined)
                    |> Option.map fst
                    |> Option.defaultValue seat
                Notice = Some(if during then $"{seat} is back" else $"{seat} joined")
        }
    // An offer is answered once, so the seat is offered again
    | Failed(seat, problem) -> {
        standing seat Offering model with
            Shown = seat
            Notice = Some $"{seat} could not connect ({problem}), so here is a new invite for them"
      }
    | Copied copied -> {
        model with
            Copying = None
            Notice =
                Some(
                    if copied then
                        $"copied {model.Shown}'s invite"
                    else
                        $"if {model.Shown}'s invite did not copy, select it and copy it yourself"
                )
      }
    | Pressed key ->
        let seats = model.Seats |> List.map fst
        let index = seats |> List.findIndex ((=) model.Shown)
        let show (step: int) = {
            model with
                Shown = List.item ((index + step + seats.Length) % seats.Length) seats
        }

        match key.Key with
        | ConsoleKey.Escape when model.Typed = "" -> { model with Quit = true }
        | ConsoleKey.Escape -> { model with Typed = ""; Notice = None }
        | ConsoleKey.Enter -> takeReply model
        | ConsoleKey.UpArrow
        | ConsoleKey.LeftArrow -> show -1
        | ConsoleKey.DownArrow
        | ConsoleKey.RightArrow -> show 1
        | ConsoleKey.Spacebar ->
            match standingOf model.Shown model with
            | Invited code -> { model with Copying = Some(Wire.Link address (code)) }
            | _ -> model
        | _ ->
            match typed key model.Typed with
            | Some field -> { model with Typed = field; Notice = None }
            | None -> model

let private hostingEffects (before: Hosting) (after: Hosting) : HostingEffect list = [
    for seat, standing in after.Seats do
        if standing <> standingOf seat before then
            match standing with
            | Offering -> MakeOffer seat
            | Connecting(_, answer) -> Connect(seat, answer)
            | _ -> ()

    if after.Copying <> before.Copying then
        match after.Copying with
        | Some text -> CopyText text
        | None -> ()
]

// How a seat stands, as its row says it
let private described (standing: Standing) : string =
    match standing with
    | Uninvited
    | Offering -> "making invite"
    | Invited _ -> "invited"
    | Connecting _ -> "connecting"
    | Joined -> "joined"
    | Broken _ -> "no invite"

let private hostingView (address: string) (during: bool) (model: Hosting) : string =
    let joined =
        model.Seats
        |> List.filter (fun (_, standing) -> standing = Joined)
        |> List.length

    let seats =
        model.Seats
        |> List.map (fun (name, standing) ->
            let text = $"{name}: {described standing}"

            if name = model.Shown then
                styled [ Ansi.Inverse ] $" {text} "
            else
                $" {text} "
        )
        |> String.concat " "

    // The invitation is shown as the link that opens the web app on it, when
    // that fits beside the seats and the reply, or else as the code alone,
    // which either app joins with too. Space is left around it when there is
    // room
    let room = contentRows - 2

    let caption, invite =
        match standingOf model.Shown model with
        | Uninvited
        | Offering -> $"making {model.Shown}'s invite...", []
        | Invited code ->
            let link = Chunks codeColumns (Wire.Link address code)
            let shown =
                if link.Length <= room then
                    link
                else
                    Chunks codeColumns code
            $"send {model.Shown} this invite, then paste the reply they send back", shown |> List.map ((+) "  ")
        | Connecting _ -> $"connecting to {model.Shown}...", []
        | Joined -> $"{model.Shown} has joined", []
        | Broken problem -> $"no invite could be made for {model.Shown}: {problem}", []

    let field = Field "reply: " model.Typed

    let lines =
        if invite.Length + 4 <= contentRows then
            [ " " + seats; "" ] @ invite @ [ ""; field ]
        else
            [ " " + seats ] @ invite @ [ field ]

    let title, status, back =
        if during then
            "invite back: players rejoin with flip7 join or the link", "back", "back to the table"
        else
            "invite: players join with flip7 join or the link", "joined", "quit"

    RenderLobby
        title
        $"{joined} of {model.Seats.Length} {status}"
        caption
        lines
        model.Notice
        $"[space] copy invite   [↔] seat   [enter] take reply   [esc] {back}"

// Invites a player to each seat named, on their invitations: shows a seat's
// invitation at a time, takes the reply each player sends back, connects to
// them and hands each connection to joined. Returns whether every seat was
// taken before the host left
let private inviting
    (host: Mvu.Host)
    (invitations: Invitations)
    (seats: string list)
    (joined: string -> Mvu.Peer -> unit)
    (during: bool)
    : Async<bool> = async {
    let execute (dispatch: HostingMsg -> unit) (effect: HostingEffect) : unit =
        match effect with
        | MakeOffer seat ->
            async {
                try
                    let! code = invitations.Code seat
                    dispatch (Offered(seat, code))
                with error ->
                    dispatch (Unoffered(seat, reason error))
            }
            |> Async.Start
        | Connect(seat, answer) ->
            async {
                try
                    let! connecting =
                        Async.StartChild(invitations.Connect(seat, answer), connectSeconds * 1000)
                    let! peer = connecting
                    joined seat peer
                    dispatch (Connected seat)
                with
                | :? TimeoutException -> dispatch (Failed(seat, $"no connection within {connectSeconds} seconds"))
                | error -> dispatch (Failed(seat, reason error))
            }
            |> Async.Start
        // Started on the loop's own thread, which draws the screen, since a
        // terminal is asked to copy by writing to it
        | CopyText text ->
            async {
                let! copied = host.Clipboard.Copy text
                dispatch (Copied copied)
            }
            |> Async.StartImmediate

    let! model, () =
        Mvu.run host {
            Init = {
                Seats = seats |> List.map (fun seat -> seat, Uninvited)
                Shown = List.head seats
                Typed = ""
                Notice = None
                Copying = None
                Quit = false
            }
            Update = hostingUpdate host.Multiplayer.Address during
            Effects = hostingEffects
            Execute = execute
            Subscribe = ignore
            ViewKey = id
            View = hostingView host.Multiplayer.Address during
            Quit = fun model -> model.Quit || everyoneJoined model
            Key = Pressed
            Tick = Tick
        }

    return everyoneJoined model
}

/// Invites a player to each seat named, from the players named as from: shows
/// a seat's invitation at a time, takes the reply each player sends back, and
/// connects to them. Returns every seat's connection once every seat is taken,
/// or None if the host quits first. Each player is told whom the table still
/// waits on whenever someone joins
let public Invite (host: Mvu.Host) (from: string) (seats: string list) : Async<Map<string, Mvu.Peer> option> = async {
    let peers = ConcurrentDictionary<string, Mvu.Peer>()

    let joined (seat: string) (peer: Mvu.Peer) : unit =
        peers[seat] <- peer
        let waiting = seats |> List.filter (peers.ContainsKey >> not)
        let seating = Wire.Serialize(Wire.Seating waiting)

        for joined in peers.Values do
            joined.Send seating

    match! inviting host (Invitations(host, from)) seats joined false with
    | true -> return Some(peers |> Seq.map (fun pair -> pair.Key, pair.Value) |> Map.ofSeq)
    | false ->
        for peer in peers.Values do
            peer.Close()

        return None
}

/// Invites the players named back to their seats partway through a game,
/// over the game's screen, which goes on underneath: shows a seat's invitation
/// at a time, the one it was given until it is answered, takes the reply each
/// player sends back, and hands each who connects to joined. Returns once
/// every seat is taken again or the host goes back to the game
let public InviteBack
    (host: Mvu.Host)
    (invitations: Invitations)
    (seats: string list)
    (joined: string -> Mvu.Peer -> unit)
    : Async<unit> =
    inviting host invitations seats joined true |> Async.Ignore

// How far joining a table has got
type private Joining =
    // The invitation given at the start is read on the first heartbeat
    | Given of text: string
    // The invitation is being typed or pasted
    | Pasting
    // The reply to it is being made: turning to this is what makes it
    | Answering of Wire.Invite
    // The reply is out, awaiting the host to take it
    | Replied of Wire.Invite * code: string
    // Connected, the table waiting on these players to join
    | Seated of Wire.Invite * waiting: string list
    // The game has started, or goes on, under the name the app that dealt it
    // keeps it as, with how many of its instants were kept before then
    | Begun of Wire.Invite * game: string * kept: int
    // The connection could not be made, or the host left before the game began
    | Lost of problem: string

type private Guest = {
    Joining: Joining
    // The invitation being typed or pasted
    Typed: string
    // What to say under the screen: a problem with the invitation, or whether
    // the reply was copied
    Notice: string option
    // The text to copy: turning this on is what copies it
    Copying: string option
    Quit: bool
}

type private GuestMsg =
    | Pressed of Mvu.Key
    | Answered of code: string
    | Connected
    | Waiting of names: string list
    | Started of game: string * kept: int
    | Dropped of problem: string
    | Copied of bool
    | Tick

type private GuestEffect =
    | MakeAnswer of Wire.Invite
    | CopyText of string

// Reads the invitation typed so far, keeping it if it does not read yet, as a
// reply is kept
let private takeInvite (text: string) (model: Guest) : Guest =
    match Wire.ReadInvite text with
    | Ok invite -> {
        model with
            Joining = Answering invite
            Typed = ""
            Notice = None
      }
    | Error problem -> {
        model with
            Joining = Pasting
            Typed = text
            Notice = Some problem
      }

let private guestUpdate (msg: GuestMsg) (model: Guest) : Guest =
    match msg, model.Joining with
    | Tick, Given text -> takeInvite text model
    | Tick, _ -> model
    | Answered code, Answering invite -> { model with Joining = Replied(invite, code) }
    | Connected, Replied(invite, _) -> { model with Joining = Seated(invite, []); Notice = None }
    | Waiting names, Seated(invite, _) -> { model with Joining = Seated(invite, names) }
    | Started(game, kept), Seated(invite, _) -> { model with Joining = Begun(invite, game, kept) }
    | Dropped problem, _ -> { model with Joining = Lost problem; Notice = None }
    | Copied copied, _ -> {
        model with
            Copying = None
            Notice =
                Some(
                    if copied then
                        "copied the reply"
                    else
                        "if the reply did not copy, select it and copy it yourself"
                )
      }
    | Pressed _, Lost _ -> { model with Quit = true }
    | Pressed key, Pasting ->
        match key.Key with
        | ConsoleKey.Escape when model.Typed = "" -> { model with Quit = true }
        | ConsoleKey.Escape -> { model with Typed = ""; Notice = None }
        | ConsoleKey.Enter when model.Typed <> "" -> takeInvite model.Typed model
        | _ ->
            match typed key model.Typed with
            | Some field -> { model with Typed = field; Notice = None }
            | None -> model
    | Pressed key, Replied(_, code) when key.Key = ConsoleKey.Spacebar -> { model with Copying = Some code }
    | Pressed key, _ when key.Key = ConsoleKey.Escape -> { model with Quit = true }
    | _ -> model

let private guestEffects (before: Guest) (after: Guest) : GuestEffect list = [
    match after.Joining with
    | Answering invite when before.Joining <> after.Joining -> MakeAnswer invite
    | _ -> ()

    if after.Copying <> before.Copying then
        match after.Copying with
        | Some text -> CopyText text
        | None -> ()
]

// Joining partway through a game, the game's screen is gone back to rather
// than left
let private guestView (during: bool) (model: Guest) : string =
    let status (invite: Wire.Invite) =
        $"join: {invite.From}'s table", $"you sit as {invite.Seat}"

    let quit = if during then "back to the table" else "quit"

    let (left, right), caption, lines, keys =
        match model.Joining with
        | Given _
        | Pasting ->
            ("join: a table", ""),
            (if during then
                 "paste the invite whoever hosts the game now sent you, then press enter"
             else
                 "paste the invite you were sent, then press enter"),
            [ Field "invite: " model.Typed ],
            $"[enter] join   [esc] {quit}"
        | Answering invite ->
            status invite,
            $"{invite.From} invited you to sit as {invite.Seat}",
            [ "  making your reply..." ],
            $"[esc] {quit}"
        | Replied(invite, code) ->
            status invite,
            $"send {invite.From} this reply, then wait for them to paste it",
            Chunks codeColumns code |> List.map ((+) "  "),
            $"[space] copy reply   [esc] {quit}"
        | Seated(invite, []) -> status invite, "connected", [ "  waiting for the game to start..." ], "[esc] leave"
        | Seated(invite, waiting) ->
            status invite, "connected", [ $"""  waiting for {String.concat ", " waiting} to join...""" ], "[esc] leave"
        | Begun(invite, _, _) -> status invite, "the game is starting", [], ""
        | Lost problem ->
            ("join: a table", ""), problem, [], (if during then $"[any key] {quit}" else "[any key] leave")

    RenderLobby left right caption lines model.Notice keys

// Joins a table from an invitation, asked for here unless given, before its
// game starts or during it
let private joining
    (host: Mvu.Host)
    (invite: string option)
    (during: bool)
    : Async<(Wire.Invite * Mvu.Peer * string * int) option> = async {
    let mutable peer: Mvu.Peer option = None

    // Set once the lobby is left before the game starts, so that a connection
    // still opening then is closed once it opens, rather than left open
    let mutable left = false

    // What the host says before the game, until it starts. The messages after
    // that are left for the table to read
    let rec listen (dispatch: GuestMsg -> unit) (connection: Mvu.Peer) : Async<unit> = async {
        match! connection.Receive with
        | None -> dispatch (Dropped "the host left before the game started")
        | Some message ->
            match Wire.Deserialize message with
            | Ok(Wire.Seating waiting) ->
                dispatch (Waiting waiting)
                return! listen dispatch connection
            | Ok(Wire.Started(game, kept)) -> dispatch (Started(game, kept))
            | Ok(Wire.Ended _) -> dispatch (Dropped "the host left before the game started")
            | _ -> return! listen dispatch connection
    }

    let execute (dispatch: GuestMsg -> unit) (effect: GuestEffect) : unit =
        match effect with
        | MakeAnswer invite ->
            async {
                try
                    let! answer, opened = host.Multiplayer.Answer invite.Offer
                    dispatch (Answered(Wire.ReplyCode { Seat = invite.Seat; Answer = answer }))
                    let! connection = opened

                    if left then
                        connection.Send(Wire.Serialize Wire.Left)
                        connection.Close()
                    else
                        peer <- Some connection
                        dispatch Connected
                        do! listen dispatch connection
                with error ->
                    dispatch (Dropped $"could not connect to {invite.From}: {reason error}")
            }
            |> Async.Start
        | CopyText text ->
            async {
                let! copied = host.Clipboard.Copy text
                dispatch (Copied copied)
            }
            |> Async.StartImmediate

    let! model, () =
        Mvu.run host {
            Init = {
                Joining =
                    match invite with
                    | Some text when not (String.IsNullOrWhiteSpace text) -> Given text
                    | _ -> Pasting
                Typed = ""
                Notice = None
                Copying = None
                Quit = false
            }
            Update = guestUpdate
            Effects = guestEffects
            Execute = execute
            Subscribe = ignore
            ViewKey = id
            View = guestView during
            Quit =
                fun model ->
                    match model.Joining with
                    | Begun _ -> true
                    | _ -> model.Quit
            Key = Pressed
            Tick = Tick
        }

    match model.Joining, peer with
    | Begun(invite, game, kept), Some connection -> return Some(invite, connection, game, kept)
    | _, Some connection ->
        left <- true
        connection.Send(Wire.Serialize Wire.Left)
        connection.Close()
        return None
    | _, None ->
        left <- true
        return None
}

/// Joins a table from an invitation, asked for here unless given, whether as
/// its code or as a link with it: makes the reply to send back, shows it, and
/// connects once the host takes it. Returns the invitation, the connection,
/// the name the app that dealt the game keeps it as, and how many instants of
/// it were kept before then, which the host sends first, once the game starts,
/// or None if the player leaves first or the connection is lost. Whom the
/// table still waits on is shown until then. A game already under way, which
/// a player can be invited back to, has started
let public Join (host: Mvu.Host) (invite: string option) : Async<(Wire.Invite * Mvu.Peer * string * int) option> =
    joining host invite false

/// Joins a table again from an invitation pasted here, over the screen of the
/// game the connection to was lost, which is gone back to instead of left
let public Rejoin (host: Mvu.Host) : Async<(Wire.Invite * Mvu.Peer * string * int) option> = joining host None true
