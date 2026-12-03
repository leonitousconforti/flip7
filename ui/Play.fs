module public Play

open System
open System.Threading.Channels
open System.Threading.Tasks

open FSharp.Control

open Flip7

let private paceMilliseconds = 400
let private terminalPrompt = "TerminalPrompt"
let private sageName = "Sage"

// What every seat a guest plays from another device is asked under. The host
// answers each such question by putting it to that guest
let private guestPrompt = "Guest"

// How long a question put to a person who dropped from a shared table waits
// for them to come back
let private comebackSeconds = 30

// How a person away from a shared table plays meanwhile: at random
let private awayStrategy = Strategy.Random
let private awayTargeting = Targeting.ChoosesRandomly

/// The bots that fill the seats people leave open, each playing the same
/// strategy under the same name in every game, so that studying earlier games
/// by name learns each bot, where a name dealt a new strategy every game would
/// pool them all into one player nobody plays like. They aim at random
let public Bots = [
    "Alice", Strategy.HitUntilScore 22u
    "Bob", Strategy.HitUntilScore 26u
    "Chloe", Strategy.HitUntilNumCards 5u
    "Dave", Strategy.HitUntilBustProbability 0.35
    "Eve", Strategy.HitUntilNaiveBustProbability 0.4
    "Frank", Strategy.SoftHitUntilScore(24u, 3.0)
    "Grace", Strategy.ChasesFlip7(20u, 5u)
    "Hank", Strategy.EmboldenedBySecondChance 22u
    "Ivy", Strategy.HitWhileBehindLeader 12u
    "Jack", Strategy.MaximizesExpectedValue
]

/// Who sits in a seat at a game played here: a person, asked at their turns,
/// a guest, a person invited to play at another device, who joins before the
/// game is dealt, Sage, or one of the bots, by name
[<RequireQualifiedAccess>]
type public Seat =
    | Person of name: string
    | Guest of name: string
    | Sage
    | Bot of name: string

    /// The name the seat plays under
    member seat.Name: string =
        match seat with
        | Person name
        | Guest name
        | Bot name -> name
        | Sage -> sageName

/// A table checked before it is played at: one to five seats, at least one of
/// them a person's here, who invites any guests, every person and guest named,
/// with spaces around a name dropped, since a name is shown padded to its column
/// where they cannot be seen, none holding a line break or another control
/// character, since the apps at a table send each name on a line of its own,
/// no two players named alike regardless of case,
/// since they would look alike at the table, no person under an AI's name,
/// whether or not that AI is seated, since Sage studies everyone by name, and
/// Sage and each bot seated once at most. The error says what is wrong
let public Check (seats: Seat list) : Result<Seat list, string> =
    let seats =
        seats
        |> List.map (fun seat ->
            match seat with
            | Seat.Person name -> Seat.Person(name.Trim())
            | Seat.Guest name -> Seat.Guest(name.Trim())
            | seat -> seat
        )

    let names = seats |> List.map _.Name

    let people =
        seats
        |> List.choose (fun seat ->
            match seat with
            | Seat.Person name
            | Seat.Guest name -> Some name
            | _ -> None
        )

    let here =
        seats
        |> List.exists (fun seat ->
            match seat with
            | Seat.Person _ -> true
            | _ -> false
        )

    let folded (name: string) = name.ToUpperInvariant()
    let reserved = sageName :: List.map fst Bots

    let unknown =
        seats
        |> List.tryPick (fun seat ->
            match seat with
            | Seat.Bot name when not (Bots |> List.exists (fun (bot, _) -> bot = name)) -> Some name
            | _ -> None
        )

    let taken =
        people
        |> List.tryFind (fun name -> reserved |> List.exists (fun ai -> folded ai = folded name))

    if seats.Length < 1 || seats.Length > playerSlots then
        Error "A table seats one to five players."
    elif people.IsEmpty then
        Error "Seat at least one person to play: a table of AIs alone is a simulation."
    elif not here then
        Error "Seat a person here too, to invite the guests to the table."
    elif people |> List.exists String.IsNullOrWhiteSpace then
        Error "Player names must not be empty."
    elif people |> List.exists (String.exists Char.IsControl) then
        Error "Player names must not hold line breaks or other control characters."
    elif unknown.IsSome then
        Error $"""{unknown.Value} is not one of the bots: {String.Join(", ", List.map fst Bots)}."""
    elif taken.IsSome then
        Error
            $"""{taken.Value} is the name of one of the AIs, please pick another. The AIs keep their names from game to game: {String.Join(", ", reserved)}."""
    elif people |> List.distinctBy folded |> List.length <> people.Length then
        Error "Player names must be unique, regardless of case."
    // No person goes by an AI's name by now, so only an AI can be seated twice
    elif names |> List.distinct |> List.length <> names.Length then
        Error "Sage and each bot sit at a table once at most."
    else
        Ok seats

/// The table people sit at when they only give their names: them, then Sage in
/// the first free seat and the bots, drawn from a seed, in the rest, so a table
/// the people fill has no Sage, all in an order drawn from the seed. The same
/// names in the same order and the same seed seat the same table
let public Lineup (names: string list) (seed: int) : Seat list =
    // The lineup is drawn on a Random of its own, because Sage can only work
    // out the seed of a Random that has drawn nothing by the time the table is
    // seated
    let shuffler = Random(seed)
    let sageSeated = names.Length < playerSlots

    let drawn =
        Bots
        |> List.sortBy (fun _ -> shuffler.Next())
        |> List.truncate (max 0 (playerSlots - names.Length - (if sageSeated then 1 else 0)))

    (names |> List.map Seat.Person)
    @ (if sageSeated then [ Seat.Sage ] else [])
    @ (drawn |> List.map (fst >> Seat.Bot))
    |> List.sortBy (fun _ -> shuffler.Next())

// Some of the bots play strategies between the points of the default candidate
// grid, which no study over it could ever name, so Sage studies everyone over
// the grid and every bot's own strategy. Every bot aims at random, which the
// default policy grid holds, so it studies their aims over that grid alone
let private strategies =
    Inference.DefaultStrategyCandidates
    @ (Bots |> List.map snd |> List.except Inference.DefaultStrategyCandidates)

/// What Sage makes of everyone in whole games, given in the order they were
/// played, each under its name: the games of a day are a sitting, whose sides
/// carry from one game into the next, and every day before today is over, so
/// what it showed of anyone's sides is forgotten. A game not named for when it
/// started is a sitting of its own. Every game is studied with 10% of each
/// choice out of character, as Sage scores the game it plays, over the default
/// grids and every bot's own strategy
let public StudyOf (games: (string * Instant list) seq) : Async<Study> = async {
    // A day is read off a name as written, as a game's is written when it
    // starts
    let today = DateTime.Now.ToString "yyyy-MM-dd"

    let dayOf (game: string) : string =
        match
            DateTime.TryParseExact(
                game,
                Mvu.Host.NameFormat,
                Globalization.CultureInfo.CurrentCulture,
                Globalization.DateTimeStyles.None
            )
        with
        | true, _ -> game.Substring(0, today.Length)
        | false, _ -> game

    let sittings =
        games
        |> Array.ofSeq
        |> Array.map (fun (game, instants) -> game, AsyncSeq.ofSeq instants)
        |> Array.groupBy (fst >> dayOf)

    let over, current = sittings |> Array.partition (fun (day, _) -> day <> today)
    let! nobody =
        Study.OfTimelinesWith strategies Inference.DefaultTargetingCandidates []

    let! studied =
        over
        |> AsyncSeq.ofSeq
        |> AsyncSeq.foldAsync
            (fun study (_, sitting) -> async {
                let! studied = Study.ContinueWith 0.1 (Array.map snd sitting) study
                return Study.Conclude studied
            })
            nobody

    return! Study.ContinueWith 0.1 (current |> Array.collect snd |> Array.map snd) studied
}

// What Sage makes of everyone in the games played here before, but the one
// named, if any, saying what it reads while it reads them. A timeline is read
// whole before it is studied, so that one that cannot be read, such as one
// written by an older version, is skipped rather than studied in part.
// Simulated games are written under the same root with whatever names and
// strategies were asked for, and games were played here before each bot kept
// its name, and either would blend into a bot's study under its name. So a
// game is studied only if its first instant, read before the rest, seats a
// Custom strategy and seats every bot it does as a game played here would:
// every game played here seats a person on a Custom strategy, and a simulated
// game that declares one stops at the first question it asks of that seat.
// Reading takes some 50 ms a game on disk, so a long history takes seconds
let private studyHere (host: Mvu.Host) (except: string option) (say: string -> unit) : Async<Study> = async {
    let studies (seated: Instant) : bool =
        seated.Players |> List.exists (fun player -> player.Strategy.IsCustom)
        && seated.Players
           |> List.forall (fun player ->
               Bots
               |> List.forall (fun (name, strategy) ->
                   player.Name <> name
                   || (player.Strategy, player.Targeting) = (strategy, Targeting.ChoosesRandomly)
               )
           )

    let! games = host.Persistence.Games
    let games = games |> List.filter (fun game -> Some game <> except)

    match games.Length with
    | 0 -> ()
    | 1 -> say "Sage is reading the game played here before..."
    | count -> say $"Sage is reading the {count} games played here before..."

    let! timelines =
        Async.Parallel(
            games
            |> List.map (fun game -> async {
                try
                    match! Persistence.ReadInstantAsync(host.Persistence.Read game 0) with
                    | Ok seated when studies seated ->
                        let! instants =
                            Persistence.ReadTimeline(host.Persistence.Read game) |> AsyncSeq.toListAsync
                        return Some(game, instants)
                    | _ -> return None
                with _ ->
                    return None
            }),
            maxDegreeOfParallelism = Environment.ProcessorCount
        )

    return! StudyOf(Array.choose id timelines)
}

// A quit, and an edit with the game it splices in, each unwind the engine from
// the question it is paused at
type private QuitException() =
    inherit Exception()

type private EditException(splice: Editor.Splice) =
    inherit Exception()
    member _.Splice = splice

type private Prompt = {
    Round: uint
    Turn: uint
    At: int
    Player: Player
    Others: Player list
    Finished: Player list
    Deck: Deck
    Discards: Deck
}

// An action card the human has to give to someone. There is no round or turn
// here: a targeting decider is not told them, which is also why the editor
// cannot be opened mid-aim - it needs both to splice a timeline
type private Aim = {
    At: int
    Ask: Strategy.Ask
    Chooser: Player
    Candidates: Player list
    Deck: Deck
    Discards: Deck
}

type private Decision =
    | Answered of Strategy.HitOrStand
    | Aimed of Player
    | Forked of Editor.Splice
    | Quitting

// Who this app is at a table: alone at it, hosting it for people at other
// devices too, following the game another device hosts, or cut off from that
// host, and why. Cut off, it can join the game again or host it from here
type private Role =
    | Alone
    | Hosts
    | Follows
    | Lost of why: string

type private Model = {
    // The open ask, held here from the decider's dispatch until answered
    Prompt: Prompt option
    // The open target ask, held the same way. Only ever one of the two: the
    // engine suspends at whichever it asked
    Aim: Aim option
    // Which candidate the picker sits on, kept by name so that it reads the
    // same way the editor's cursor does
    Choice: string option
    // Who was asked, against the instant their ask arrived at. Keyed by instant
    // rather than holding only the latest: the engine races on once an answer
    // is sent and can raise the next ask while the screen is still on the frame
    // the last one arrived at, so which player a frame is waiting on is a
    // property of that frame, not of whichever ask happens to be open now
    AskedAt: Map<int, string>
    // The editing overlay; only ever opened while a prompt is being asked
    Editor: Editor.Model option
    // The newest instant shown, which the cursor follows once the last it
    // moved to has been read: the screen is always a view of its frame
    Scrubber: Scrubber.Model
    // The answer to the current prompt: declaring it here is what sends it
    Resolved: Decision option
    // Who this app is at the table. Turning from cut off to hosting is what
    // takes the game over. At a table shared with other devices an edit would
    // change the game under everyone at it, so the editor never opens, and a
    // player may leave between turns rather than only at their own
    Role: Role
    // The people at other devices away from the table this app hosts
    Away: string list
    // Whether a panel is open over the table, which has the keys meanwhile:
    // one inviting the people away back to a table this app hosts, or one
    // joining the game again once cut off from its host. Opening it is what
    // shows it
    Panel: bool
    // What to say while nobody here is asked anything, such as who has left
    Notice: string option
    Quit: bool
}

type private Msg =
    | Pressed of Mvu.Key
    | Prompted of Prompt
    | Aiming of Aim
    // The table waits on someone at another device, asked once the instants
    // before an index were written
    | Waiting of at: int * name: string
    | Noticed of string
    // Who is away from the table this app hosts, now
    | Away of names: string list
    // The connection to the host was lost, or the host left a game it never
    // finished
    | Lost of why: string
    // Connected to the game's host again
    | Found
    // The panel over the table is closed
    | Closed
    | Scrubbed of Scrubber.Msg
    | Quitted
    | Tick

type private Effect =
    | Scrub of Scrubber.Effect
    | Resolve of Decision
    // Opens the panel over the table that its role calls for
    | Open
    // Hosts the rest of the game here, from the game kept so far
    | TakeOver

let private init: Model = {
    Prompt = None
    Aim = None
    Choice = None
    AskedAt = Map.empty
    Editor = None
    Scrubber = Scrubber.Empty
    Resolved = None
    Role = Alone
    Away = []
    Panel = false
    Notice = None
    Quit = false
}

// There is no phase machine: what the screen is doing is derived from the facts
// above. The index of the frame on screen is the cursor once its read has
// landed
let private showing (model: Model) : int option =
    Scrubber.Settled model.Scrubber |> Option.map (fun _ -> model.Scrubber.Cursor)

// A prompt is asked only once every instant preceding it has been shown
let private asking (model: Model) : Prompt option =
    model.Prompt
    |> Option.filter (fun prompt -> showing model = Some(prompt.At - 1))

// ...and so is a target ask
let private aiming (model: Model) : Aim option =
    model.Aim |> Option.filter (fun aim -> showing model = Some(aim.At - 1))

// The candidates in the order they sit on screen, which the store already emits
// seated, so the picker moves the way the eye does. Falls back to the engine's
// rotation order if the frame does not cover every candidate
let private inSeatedOrder (model: Model) (aim: Aim) : Player list =
    let seated =
        match model.Scrubber.Frame with
        | Some(Ok instant) ->
            instant.Players
            |> List.choose (fun seat -> aim.Candidates |> List.tryFind (fun c -> c.Name = seat.Name))
        | _ -> []

    if List.length seated = List.length aim.Candidates then
        seated
    else
        aim.Candidates

// Who the picker is on: the remembered candidate while they are still one,
// otherwise the first on screen
let private chosen (model: Model) (aim: Aim) : Player =
    let order = inSeatedOrder model aim

    model.Choice
    |> Option.bind (fun name -> order |> List.tryFind (fun candidate -> candidate.Name = name))
    |> Option.defaultValue (List.head order)

// Who the frame on screen is waiting on, if anyone. Answered from the moment
// the ask lands until the screen moves past that frame, which outlasts the ask
// itself: answering resumes the engine, but the instant that follows still
// takes a pace interval to be written, ingested and read. Tying this to the
// open ask instead drops the annotation and pops the previous actor's highlight
// back on for that whole gap, one repaint after the answer.
let private parked (model: Model) : string option =
    showing model
    |> Option.bind (fun shown -> Map.tryFind (shown + 1) model.AskedAt)

// The game is over once the final instant of a complete timeline has been shown
let private gameOver (model: Model) : bool =
    let snapshot = model.Scrubber.Snapshot
    snapshot.IsComplete
    && snapshot.Count > 0
    && showing model = Some(snapshot.Count - 1)

// Whether the table is shared with apps on other devices
let private shared (model: Model) : bool = model.Role <> Alone

// Whether the people away from the table this app hosts can be invited back
let private invitingBack (model: Model) : bool =
    model.Role = Hosts && not model.Away.IsEmpty

// The editor's players come from the prompt in rotation order, but its rows
// follow the shown frame's order, which the store already emits seated
let private editorFor (model: Model) (prompt: Prompt) : Editor.Model =
    let seating =
        match model.Scrubber.Frame with
        | Some(Ok instant) -> Some(instant.Players |> List.map (fun player -> player.Name))
        | _ -> None

    Editor.Make
        prompt.Round
        prompt.Turn
        seating
        (prompt.Player :: prompt.Others)
        prompt.Finished
        prompt.Deck
        prompt.Discards

let private update (msg: Msg) (model: Model) : Model =
    match msg with
    // The store meters ingestion to the pace, so following the newest instant,
    // once the last has been read, is what unfolds the game at a watchable
    // speed, and a backlog it takes in at once, such as the game so far that a
    // player joining partway through is sent, is skipped to its end. No guard
    // against moving past an open prompt is needed: the engine is suspended at
    // the ask, so no instant past it exists yet
    | Tick ->
        let scrubber = Scrubber.Refresh model.Scrubber

        if scrubber.Reading.IsNone && scrubber.Cursor < scrubber.Snapshot.Count - 1 then
            {
                model with
                    Scrubber = Scrubber.Move (scrubber.Snapshot.Count - 1) scrubber
            }
        else
            { model with Scrubber = scrubber }

    | Scrubbed msg -> { model with Scrubber = Scrubber.Update msg model.Scrubber }

    // A new question has no answer yet. The reset is load-bearing: two prompts
    // in a row answered identically must still each produce a Resolved change
    // for the effects diff to send
    | Prompted prompt -> {
        model with
            Prompt = Some prompt
            AskedAt = Map.add prompt.At prompt.Player.Name model.AskedAt
            Resolved = None
      }

    | Aiming aim -> {
        model with
            Aim = Some aim
            Choice = None
            AskedAt = Map.add aim.At aim.Chooser.Name model.AskedAt
            Resolved = None
      }

    | Waiting(at, name) -> { model with AskedAt = Map.add at name model.AskedAt }

    | Noticed notice -> { model with Notice = Some notice }

    | Away names -> { model with Away = names }

    // The host that asked is gone, so whatever it asked is no longer open
    | Lost why -> {
        model with
            Role = Role.Lost why
            Prompt = None
            Aim = None
            Choice = None
      }

    | Found when model.Role.IsLost -> { model with Role = Follows }
    | Found -> model

    | Closed -> { model with Panel = false }

    | Quitted -> { model with Quit = true }

    | Pressed key ->
        match model.Editor, asking model, aiming model with
        | Some editor, Some _, _ ->
            match Editor.Key key editor with
            | Editor.Editing editor' -> { model with Editor = Some editor' }
            | Editor.Cancelled -> { model with Editor = None }
            | Editor.Committed splice -> {
                model with
                    Editor = None
                    Prompt = None
                    Resolved = Some(Forked splice)
              }

        | _, _, Some aim ->
            let order = inSeatedOrder model aim
            let current = chosen model aim

            let move (step: int) =
                let index = order |> List.findIndex (fun candidate -> candidate.Name = current.Name)
                let index' = (index + step + List.length order) % List.length order
                { model with Choice = Some (List.item index' order).Name }

            match key.Key with
            | ConsoleKey.UpArrow
            | ConsoleKey.LeftArrow -> move -1
            | ConsoleKey.DownArrow
            | ConsoleKey.RightArrow -> move 1
            | ConsoleKey.Enter -> {
                model with
                    Aim = None
                    Choice = None
                    Resolved = Some(Aimed current)
              }
            | ConsoleKey.Q
            | ConsoleKey.Escape -> {
                model with
                    Aim = None
                    Choice = None
                    Resolved = Some Quitting
              }
            | _ -> model

        | _, Some prompt, _ ->
            match key.Key with
            | ConsoleKey.H -> {
                model with
                    Prompt = None
                    Resolved = Some(Answered Strategy.Hit)
              }
            | ConsoleKey.S -> {
                model with
                    Prompt = None
                    Resolved = Some(Answered Strategy.Stand)
              }
            | ConsoleKey.Q
            | ConsoleKey.Escape -> { model with Prompt = None; Resolved = Some Quitting }
            | ConsoleKey.E when not (shared model) -> { model with Editor = Some(editorFor model prompt) }
            | ConsoleKey.I when invitingBack model -> { model with Panel = true }
            | _ -> model

        | _, _, _ when gameOver model -> { model with Quit = true }

        // Cut off from its host, the game can be joined again from a new
        // invite, from whoever hosts it now, or hosted from here
        | _ when model.Role.IsLost ->
            match key.Key with
            | ConsoleKey.J -> { model with Panel = true }
            | ConsoleKey.H -> { model with Role = Hosts; Notice = None }
            | ConsoleKey.Q
            | ConsoleKey.Escape -> { model with Quit = true }
            | _ -> model

        | _ when key.Key = ConsoleKey.I && invitingBack model -> { model with Panel = true }

        // At a table shared with other devices nobody here need be asked
        // anything to leave: a guest's host plays on without them, and a host
        // stops the game and tells its guests, who can play it on themselves
        | _ when shared model && (key.Key = ConsoleKey.Q || key.Key = ConsoleKey.Escape) -> { model with Quit = true }
        | _ -> model

let private effects (before: Model) (after: Model) : Effect list = [
    yield! Scrubber.Effects before.Scrubber after.Scrubber |> List.map Scrub

    if after.Resolved <> before.Resolved then
        match after.Resolved with
        | Some decision -> Resolve decision
        | None -> ()

    if after.Panel && not before.Panel then
        Open

    if before.Role.IsLost && after.Role = Hosts then
        TakeOver
]

let private viewKey (model: Model) =
    model.Editor,
    asking model,
    aiming model,
    parked model,
    model.Choice,
    gameOver model,
    (model.Role, model.Away, model.Notice),
    model.Scrubber.Frame,
    model.Scrubber.Snapshot.RoundOf model.Scrubber.Cursor

// A footer's line, cut to the screen's width rather than wrapped, which would
// leave a torn line behind on the next frame
let private footerLine (styles: string list) (text: string) : string =
    text |> fit width |> centered width |> styled styles

// The editor is offered only at a table no other device shares
let private promptFooter (model: Model) (prompt: Prompt) : string =
    let bust =
        Simulation.probabilityToBust prompt.Deck prompt.Discards prompt.Player.Hand (List.isEmpty prompt.Others)
        * 100.0

    let ev =
        Simulation.expectedValueOfHit prompt.Deck prompt.Discards prompt.Player.Hand

    let keys =
        if invitingBack model then
            "[h]it   [s]tand   [i]nvite   [q]uit"
        elif shared model then
            "[h]it   [s]tand   [q]uit"
        else
            "[h]it   [s]tand   [e]dit   [q]uit"

    $"{prompt.Player.Name}: %d{Hand.Score prompt.Player.Hand}pts in hand, %.0f{bust}%% bust, EV %+.1f{ev}   {keys}"
    |> footerLine [ Ansi.Bright ]

let private aimFooter (aim: Aim) (choice: Player) : string =
    let card =
        match aim.Ask with
        | Strategy.Ask.WhoToFreeze -> "Freeze"
        | Strategy.Ask.WhoReceivesDeal3 -> "Deal3"
        | Strategy.Ask.WhoReceivesSecondChance -> "SecondChance"

    let verb =
        if choice.Name = aim.Chooser.Name then
            "keep it yourself"
        else
            $"give it to {choice.Name}"

    // Every row already carries its own points and bust odds, and the footer
    // has to stay inside the 80 columns or it wraps and leaves a torn line
    // behind on the next frame
    $"{aim.Chooser.Name} flipped {card}: {verb}?   [↕] pick   [enter] give   [q]uit"
    |> footerLine [ Ansi.Bright ]

let private view (game: string) (model: Model) : string =
    match model.Editor with
    | Some editor when editor.Help -> RenderEditorHelp()
    | Some editor -> RenderEditor editor
    | None ->
        let scrubber = model.Scrubber

        match scrubber.Frame with
        | None -> ""
        | Some(Error error) -> RenderError game scrubber.Snapshot scrubber.Cursor error
        | Some(Ok instant) ->
            let round = scrubber.Snapshot.RoundOf scrubber.Cursor
            let prompting = parked model
            let aimedAt = aiming model |> Option.map (fun aim -> (chosen model aim).Name)

            let footer =
                match asking model, aiming model with
                | Some prompt, _ -> promptFooter model prompt
                | _, Some aim -> aimFooter aim (chosen model aim)
                | _ when gameOver model ->
                    let winner = instant.Players |> List.maxBy (fun player -> player.FirmScore)

                    $"game over: {winner.Name} wins with {winner.FirmScore}pts!   [any key]"
                    |> footerLine [ Ansi.BrightGreen ]
                | _ ->
                    match model.Role with
                    | Role.Lost why ->
                        $"{why}   [j] join again   [h] host it here   [q] leave"
                        |> footerLine [ Ansi.Yellow ]
                    | role ->
                        let keys =
                            match role with
                            | Alone -> "[q at your turn] quit"
                            | _ when invitingBack model -> "[i] invite   [q] leave"
                            | _ -> "[q] leave"

                        match model.Notice with
                        | Some notice -> $"{notice}   {keys}" |> footerLine [ Ansi.Yellow ]
                        | None -> keys |> footerLine [ Ansi.Dim; Ansi.Cyan ]

            RenderPlay round instant prompting aimedAt footer

// What Sage made of a person once the game is over. Sage follows the game only
// through its seat's questions, so it reads everyone by what they did up to the
// last of them
let private readOf (sage: Sage) (name: string) : string =
    let model = sage.ModelOf name

    let aiming =
        model
        |> Option.filter (fun model -> model.Aims > 0)
        |> Option.map (fun model ->
            let aiming, probability = List.head model.TargetingPosterior
            $"aiming {aiming} (%.0f{probability * 100.0}%% sure, {model.Aims} aims)"
        )

    match model |> Option.filter (fun model -> model.Observations > 0), aiming with
    | Some model, aiming ->
        let strategy, probability = List.head model.StrategyPosterior

        let read =
            $"Sage read {name} as {strategy} (%.0f{probability * 100.0}%% sure, {model.Observations} decisions)"

        match aiming with
        | Some aiming -> $"{read}, {aiming}"
        | None -> read
    | None, Some aiming -> $"Sage never saw {name} decide, but read them {aiming}"
    | None, None -> $"Sage never saw {name} decide"

// Runs the table on a host until it quits, returning the model it quit on and
// what drive returned: the store reads the game as it is kept, drive connects
// whatever plays the game, and act takes the effects that reach past the
// screen: each decision made at the keyboard, a panel to open over the table,
// and taking the game over. The role is who this app starts out as at the
// table
let private table
    (host: Mvu.Host)
    (game: string)
    (store: Persistence.TimelineStore)
    (role: Role)
    (drive: (Msg -> unit) -> Task<unit>)
    (act: (Msg -> unit) -> Effect -> unit)
    : Async<Model * Task<unit>> =
    let execute (dispatch: Msg -> unit) : Effect -> unit =
        fun effect ->
            match effect with
            | Scrub effect -> Scrubber.Execute store (Scrubbed >> dispatch) effect
            | effect -> act dispatch effect

    Mvu.run host {
        Init = { init with Role = role }
        Update = update
        Effects = effects
        Execute = execute
        Subscribe = drive
        ViewKey = viewKey
        View = view game
        Quit = fun model -> model.Quit
        Key = Pressed
        Tick = Tick
    }

// A person who plays a seat at a table this app hosts from another device, as
// this app sees them: their connection while they are here, and the answers
// read off it, which wait for the question they answer to take them. Every
// question put to a person who dropped waits comebackSeconds for them to come
// back, one put to a person who left does not, and whatever they are not here
// to answer goes unanswered. Either may come back over a new connection, and
// away tells whenever they go, and whether they left. Released, the person
// answers nothing more, while their connection stays open to say goodbye
type private Remote(name: string, away: bool -> unit) =
    let sync = obj ()
    let guarded (work: unit -> 'T) : 'T = lock sync work
    let answers = Channel.CreateUnbounded<Wire.Message>()
    let released =
        TaskCompletionSource(TaskCreationOptions.RunContinuationsAsynchronously)

    // The connection while the person is here, and what completes once it
    // goes
    let mutable connection: (Mvu.Peer * Task) option = None

    // Completes once the person is back
    let mutable back =
        TaskCompletionSource(TaskCreationOptions.RunContinuationsAsynchronously)

    // Whether the person left on purpose rather than dropped
    let mutable left = false

    // The answer read so far to the question asked at an index, dropping any
    // to earlier questions
    let matching (at: int) : Wire.Message option =
        let mutable found = None

        while found.IsNone && answers.Reader.Count > 0 do
            match answers.Reader.TryRead() with
            | true, (Wire.Answered(answeredAt, _) as answered) when answeredAt = at -> found <- Some answered
            | true, (Wire.Aimed(aimedAt, _) as aimed) when aimedAt = at -> found <- Some aimed
            | _ -> ()

        found

    // The answer to the question asked at an index, or None once the
    // connection it was asked over goes, or the person is released. One that
    // came in just before the connection went still counts
    let rec answer (at: int) (going: Task) : Async<Wire.Message option> = async {
        match matching at with
        | Some answered -> return Some answered
        | None ->
            let ready = answers.Reader.WaitToReadAsync().AsTask() :> Task
            let! first = Task.WhenAny(ready, going, released.Task) |> Async.Await

            if obj.ReferenceEquals(first, ready) then
                return! answer at going
            else
                return matching at
    }

    member _.Name = name

    /// Whether the person is at the table
    member _.Here: bool = guarded (fun () -> connection.IsSome)

    /// Takes the connection the person joined over, or came back over
    member _.Attach(peer: Mvu.Peer) : unit =
        let going = TaskCompletionSource(TaskCreationOptions.RunContinuationsAsynchronously)

        guarded (fun () ->
            connection <- Some(peer, going.Task)
            left <- false
            back.TrySetResult() |> ignore
        )

        async {
            let mutable reading = true
            let mutable leaving = false

            while reading do
                match! peer.Receive with
                | None -> reading <- false
                | Some message ->
                    match Wire.Deserialize message with
                    | Ok(Wire.Answered _ as answered)
                    | Ok(Wire.Aimed _ as answered) -> answers.Writer.TryWrite answered |> ignore
                    | Ok Wire.Left ->
                        leaving <- true
                        reading <- false
                    | _ -> ()

            let gone =
                guarded (fun () ->
                    match connection with
                    | Some(attached, _) when obj.ReferenceEquals(attached, peer) ->
                        connection <- None
                        left <- leaving
                        back <- TaskCompletionSource(TaskCreationOptions.RunContinuationsAsynchronously)
                        true
                    | _ -> false
                )

            going.TrySetResult() |> ignore

            if gone && not released.Task.IsCompleted then
                peer.Close()
                away leaving
        }
        |> Async.Start

    member _.Send(message: string) : unit =
        match guarded (fun () -> connection) with
        | Some(peer, _) -> peer.Send message
        | None -> ()

    /// Puts a question asked at an index to the person and awaits their
    /// answer: while they are here, at once, and once they are back if they
    /// dropped and come back within comebackSeconds. None if they do not, if
    /// they left, or once released
    member _.Ask(question: Wire.Message, at: int) : Async<Wire.Message option> =
        let text = Wire.Serialize question

        let rec ask () = async {
            if released.Task.IsCompleted then
                return None
            else

            let attached, coming, gone = guarded (fun () -> connection, back.Task, left)

            match attached with
            | Some(peer, going) ->
                peer.Send text

                match! answer at going with
                | Some answered -> return Some answered
                | None -> return! ask ()
            | None when gone -> return None
            | None ->
                let waited = Task.Delay(TimeSpan.FromSeconds(float comebackSeconds))
                let! first = Task.WhenAny(coming, waited, released.Task) |> Async.Await

                if obj.ReferenceEquals(first, coming) then
                    return! ask ()
                else
                    return None
        }

        ask ()

    member _.Release() : unit = released.TrySetResult() |> ignore

    member _.Close() : unit =
        match guarded (fun () -> connection) with
        | Some(peer, _) -> peer.Close()
        | None -> ()

// The app a table's game is played at: it plays the engine, asking the people
// here at the keyboard, Sage and the bots, and the people at other devices
// over their connections, and keeps every instant as game and sends it to
// everyone at other devices. Everyone who joins, or comes back, is sent the
// game so far first, from the game's history, which a game this app took
// over starts with, each instant with the files it is sent as, under id, the
// name the app that dealt the game keeps it as. Bots aim at random, Sage
// answers for its seat itself, and whatever a person away from the table goes
// without answering is answered at random
type private Dealer
    (
        host: Mvu.Host,
        game: string,
        id: string,
        here: string list,
        others: string list,
        sage: Sage option,
        random: Random,
        history: (Instant * Map<string, string>) list,
        dispatch: Msg -> unit
    )
    =
    let sync = obj ()
    let guarded (work: unit -> 'T) : 'T = lock sync work

    // Every instant of the game so far, the files each is sent as, and how many
    // were written: the decider stamps each question with the count, so the
    // screens can catch up before asking
    let drained = ResizeArray<Instant>(List.map fst history)
    let sent = ResizeArray<Map<string, string>>(List.map snd history)
    let mutable written = history.Length

    // Who was asked last, and once how many instants were written
    let mutable asked: (int * string) option = None

    // Set once the table here has been left before the game ended, so that the
    // engine stops wherever it is rather than playing on unwatched
    let mutable quitting = false

    // Set once the game is played out or stopped, after which whoever leaves
    // misses no turn
    let mutable over = false

    // The one reply channel. The engine suspends at each prompt, so prompts are
    // strictly sequential and a single shared channel is safe by construction;
    // and channels never run continuations synchronously by default, so
    // answering a prompt from the runtime loop never re-enters the engine
    // inline
    let replies = Channel.CreateUnbounded<Decision>()

    let invitations = Lobby.Invitations(host, String.concat " and " here)

    // Everyone at other devices, set once they are made, since each tells
    // the table here when they go
    let mutable remotes: Map<string, Remote> = Map.empty

    let awayNow () : string list =
        others |> List.filter (fun name -> not remotes[name].Here)

    // Says the same to everyone at other devices. Under the lock, so that
    // nothing comes between the game so far and whatever follows it
    let broadcast (message: Wire.Message) : unit =
        guarded (fun () ->
            if not remotes.IsEmpty then
                let text = Wire.Serialize message

                for remote in remotes.Values do
                    remote.Send text
        )

    // The table here and everyone at other devices hear the same news
    let tell (notice: string) : unit =
        dispatch (Noticed notice)
        dispatch (Away(awayNow ()))
        broadcast (Wire.Notice notice)

    let absent (name: string) (leaving: bool) : unit =
        if not quitting && not over then
            if leaving then
                tell $"{name} left: their turns go random"
            else
                tell $"{name} dropped: their turns wait {comebackSeconds}s, then go random"

    do remotes <- others |> List.map (fun name -> name, Remote(name, absent name)) |> Map.ofList

    // The question about to be asked of someone, shown to everyone
    let asking (at: int) (name: string) : unit =
        guarded (fun () ->
            asked <- Some(at, name)
            broadcast (Wire.Asking(at, name))
        )

    // What Sage made of every person at the table, here or at other devices,
    // in the order they sit
    let readings () : string list =
        match sage with
        | None -> []
        | Some sage ->
            let people = here @ others

            let seated =
                match Seq.tryHead drained with
                | Some first ->
                    first.Players
                    |> List.map _.Name
                    |> List.filter (fun name -> List.contains name people)
                | None -> people

            seated |> List.map (readOf sage)

    // Every person is asked under a prompt label, here or at another device,
    // and answered by where they sit, so that a game taken over by a guest
    // asks the guest here and the host's people over their connections. A
    // person away is answered for at random on the question's own Random,
    // unless the table here was left, which stops the game
    let hitOrStand: Random -> Strategy.HitOrStandDecider =
        fun random history round turn player others finished decks -> async {
            let deck, discards = decks
            let at = written

            let prompt: Prompt = {
                Round = round
                Turn = turn
                At = at
                Player = player
                Others = others
                Finished = finished
                Deck = deck
                Discards = discards
            }

            asking at player.Name

            if List.contains player.Name here then
                dispatch (Prompted prompt)

                match! replies.Reader.ReadAsync() |> Async.Await with
                | Answered decision -> return decision
                | Forked splice -> return raise (EditException splice)
                | Quitting -> return raise (QuitException())
                | decision -> return invalidOp $"answered a hit-or-stand ask with {decision}"
            else
                dispatch (Waiting(at, player.Name))

                let question =
                    Wire.Prompted(at, round, turn, player.Name, List.map _.Name others, List.map _.Name finished)

                match! remotes[player.Name].Ask(question, at) with
                | Some(Wire.Answered(_, choice)) -> return choice
                | _ when quitting -> return raise (QuitException())
                | _ ->
                    return!
                        Strategy.Decider.Default.HitOrStand
                            random
                            awayStrategy
                            history
                            round
                            turn
                            player
                            others
                            finished
                            decks
        }

    // ...and so is every aim, a person at another device answering with
    // whom it goes to, by name, which has to be one of the candidates
    let target: Random -> Strategy.TargetDecider =
        fun random history ask chooser candidates finished decks -> async {
            let deck, discards = decks
            let at = written

            let aim: Aim = {
                At = at
                Ask = ask
                Chooser = chooser
                Candidates = candidates
                Deck = deck
                Discards = discards
            }

            asking at chooser.Name

            if List.contains chooser.Name here then
                dispatch (Aiming aim)

                match! replies.Reader.ReadAsync() |> Async.Await with
                | Aimed player -> return player
                | Quitting -> return raise (QuitException())
                // The engine is suspended at this one ask, and the picker is
                // the only thing the keyboard can answer it with
                | decision -> return invalidOp $"answered a target ask with {decision}"
            else
                dispatch (Waiting(at, chooser.Name))

                let candidate (name: string) =
                    candidates |> List.tryFind (fun candidate -> candidate.Name = name)

                let question = Wire.Aiming(at, ask, chooser.Name, List.map _.Name candidates)

                match! remotes[chooser.Name].Ask(question, at) with
                | Some(Wire.Aimed(_, name)) when (candidate name).IsSome -> return (candidate name).Value
                | _ when quitting -> return raise (QuitException())
                | _ ->
                    return!
                        Strategy.Decider.Default.Target
                            random
                            awayTargeting
                            history
                            ask
                            chooser
                            candidates
                            finished
                            decks
        }

    // Sage, when seated, answers for its own seat on the same decider, which
    // answers every other question, and the game so far its seat's questions
    // come with is how it follows the game
    let decide: Strategy.Decider =
        let people =
            Strategy.Decider.Default
            |> Strategy.addHitOrStandStrategy terminalPrompt hitOrStand
            |> Strategy.addTargetingStrategy terminalPrompt target
            |> Strategy.addHitOrStandStrategy guestPrompt hitOrStand
            |> Strategy.addTargetingStrategy guestPrompt target

        match sage with
        | Some sage ->
            sage.Strategies
            |> Map.fold
                (fun decider name (hitOrStand, target) ->
                    decider
                    |> Strategy.addHitOrStandStrategy name hitOrStand
                    |> Strategy.addTargetingStrategy name target
                )
                people
        | None -> people

    /// The invitations back to the table for whoever is away
    member _.Invitations: Lobby.Invitations = invitations

    /// The people at other devices away from the table now
    member _.Away: string list = awayNow ()

    /// Seats a person at another device over a connection, once they join
    /// or come back: sends them the game so far, and who it waits on, before
    /// anything that follows, and tells everyone a person who came back is
    /// back
    member _.Attach(name: string, peer: Mvu.Peer, back: bool) : unit =
        guarded (fun () ->
            let send (message: Wire.Message) = peer.Send(Wire.Serialize message)
            send (Wire.Started(id, drained.Count))
            sent |> Seq.iteri (fun index files -> send (Wire.Kept(index, files)))

            match asked with
            | Some(at, name) -> send (Wire.Asking(at, name))
            | None -> ()

            remotes[name].Attach peer
        )

        if back then
            tell $"{name} is back"

    /// Answers the question open at the keyboard
    member _.Resolve(decision: Decision) : unit =
        replies.Writer.TryWrite decision |> ignore

    /// Drains the engine into the host until the game ends on its own,
    /// playing the timeline play makes on the decider. A quit or an edit
    /// unwinds the paused engine with an exception, which async propagates
    /// here with its original type - an edit continues the same game, right
    /// behind the instants already written, on the same decider. Everyone at
    /// other devices hears what Sage made of everyone as soon as nothing more
    /// of the game will come, rather than once the screen here is left
    member _.Drive(play: Strategy.Decider -> Timeline) : Task<unit> =
        let rec drain (timeline: Timeline) : Async<unit> = async {
            try
                do!
                    timeline
                    |> AsyncSeq.takeWhile (fun _ -> not quitting)
                    |> AsyncSeq.iterAsync (fun instant -> async {
                        let! files = Wire.FilesOf (host.Persistence.Write game written) instant

                        guarded (fun () ->
                            drained.Add instant
                            sent.Add files
                            broadcast (Wire.Kept(written, files))
                            written <- written + 1
                        )
                    })
            with
            | :? QuitException -> dispatch Quitted
            | :? EditException as edit ->
                let fork = Editor.Fork random decide (List.ofSeq drained) edit.Splice
                return! drain fork
        }

        Async.StartAsTask(
            async {
                do! drain (play decide)
                over <- true
                broadcast (Wire.Ended(readings ()))
            }
        )

    /// Stops the game wherever it waits: on a question to this table, which
    /// the quit answers, on a person at another device, who is let go, or on
    /// its next instant
    member _.Quit() : unit =
        quitting <- true
        replies.Writer.TryWrite Quitting |> ignore

        for remote in remotes.Values do
            remote.Release()

    /// What Sage made of everyone, once the game has stopped. Everyone at
    /// other devices has heard all there is to say, and is given a moment to
    /// take it in before the connections close
    member _.Finish(driver: Task<unit>) : Async<string list> = async {
        do! driver |> Async.Await
        let said = readings ()

        if not remotes.IsEmpty then
            do! Async.Sleep 500

            for remote in remotes.Values do
                remote.Close()

        return said
    }

// Opens the panel that invites the people away back to a table a dealer
// hosts, over the table, and says when it closes
let private inviteBack (layers: Mvu.Layers) (dealer: Dealer) (dispatch: Msg -> unit) : unit =
    async {
        match dealer.Away with
        | [] -> ()
        | away ->
            do! Lobby.InviteBack layers.Over dealer.Invitations away (fun name peer -> dealer.Attach(name, peer, true))

        dispatch Closed
    }
    |> Async.Start

// Deals and plays a game at a table on a host, each guest playing at their
// own device, over the connection they joined with
let private deal
    (host: Mvu.Host)
    (seats: Seat list)
    (peers: Map<string, Mvu.Peer>)
    (seed: int option)
    (pace: int option)
    : Async<string list * int> = async {
    let here =
        seats
        |> List.choose (fun seat ->
            match seat with
            | Seat.Person name -> Some name
            | _ -> None
        )

    let guests =
        seats
        |> List.choose (fun seat ->
            match seat with
            | Seat.Guest name -> Some name
            | _ -> None
        )

    let sageSeated = seats |> List.contains Seat.Sage

    // A seed is drawn even when none is given, so that the game can be dealt
    // again from what is said at the end
    let seed = seed |> Option.defaultWith (fun () -> Random.Shared.Next())
    let random = Random(seed)

    let paceMs = defaultArg pace paceMilliseconds

    // Bots aim their action cards at random and the people are asked, here or
    // at their own devices. Sage's labels name no decider but Sage, which
    // answers for its seat itself
    let players =
        seats
        |> List.map (fun seat ->
            match seat with
            | Seat.Person name -> name, Strategy.Custom terminalPrompt, Targeting.ChoosesExternally terminalPrompt
            | Seat.Guest name -> name, Strategy.Custom guestPrompt, Targeting.ChoosesExternally guestPrompt
            | Seat.Sage -> sageName, Strategy.Custom sageName, Targeting.ChoosesExternally sageName
            | Seat.Bot name -> name, List.find (fst >> (=) name) Bots |> snd, Targeting.ChoosesRandomly
        )

    // What Sage knows of everyone before the game: every game played here
    // before, read before this game is kept. A line says why the screen is
    // blank until the first frame draws over it
    let! sage = async {
        if sageSeated then
            let! study = studyHere host None host.Display.Show
            return Some(Sage(sageName, study = study))
        else
            return None
    }

    let game = Mvu.Host.NameNow()

    use store = Scrubber.Open host game (Some paceMs) None

    // The table runs under any panel opened over it
    let layers = Mvu.Layers host

    // Made once the table can be told what happens, which is before anything
    // does
    let mutable dealer: Dealer option = None

    // Every guest learns what the game is kept as before its first instant
    let drive (dispatch: Msg -> unit) : Task<unit> =
        let dealt = Dealer(host, game, game, here, guests, sage, random, [], dispatch)
        dealer <- Some dealt

        for KeyValue(name, peer) in peers do
            dealt.Attach(name, peer, false)

        dealt.Drive(fun decide -> Timeline.SimulateWithDecider random decide players)

    let act (dispatch: Msg -> unit) (effect: Effect) : unit =
        match effect, dealer with
        | Resolve decision, Some dealt -> dealt.Resolve decision
        | Open, Some dealt -> inviteBack layers dealt dispatch
        | _ -> ()

    let role = if guests.IsEmpty then Alone else Hosts
    let! _, driver = table layers.Under game store role drive act

    // Left before the game ended, the engine stops wherever it waits
    let dealt = dealer.Value
    dealt.Quit()
    let! said = dealt.Finish driver
    return said, seed
}

/// Plays a game at a table on a host, returning what to say once the game is
/// off the screen, since anything shown while the game is on screen is drawn
/// over, and the seed it dealt, if it dealt one, so that each app can say how
/// to deal the game again. Every guest is invited in a lobby first and plays at
/// their own device, and a table left before all of them have joined is never
/// dealt. A guest who drops can be invited back while the game goes on, and is
/// waited for at each of their turns for a while before it is played at
/// random. A table Check refuses raises ArgumentException with what is wrong
let public Run
    (host: Mvu.Host)
    (seatsAsGiven: Seat list)
    (seed: int option)
    (pace: int option)
    : Async<string list * int option> = async {
    let seats =
        match Check seatsAsGiven with
        | Ok seats -> seats
        | Error problem -> raise (ArgumentException problem)

    let here =
        seats
        |> List.choose (fun seat ->
            match seat with
            | Seat.Person name -> Some name
            | _ -> None
        )

    let invited =
        seats
        |> List.choose (fun seat ->
            match seat with
            | Seat.Guest name -> Some name
            | _ -> None
        )

    // Everyone invited joins before the game is dealt
    let! guests =
        if invited.IsEmpty then
            async.Return(Some Map.empty)
        else
            Lobby.Invite host (String.concat " and " here) invited

    match guests with
    | None -> return [ "The table was left before everyone invited joined, so no game was dealt." ], None
    | Some guests ->
        let! said, seed = deal host seats guests seed pace
        return said, Some seed
}

// The name a guest keeps a game as: when it started here, a second later for
// each name taken, such as the host's own when it plays on the same device
let rec private keptAs (host: Mvu.Host) (hostGame: string) (at: DateTime) : Async<string> = async {
    let name = at.ToString Mvu.Host.NameFormat
    let! games = host.Persistence.Games
    let taken = List.contains name games

    if taken || name = hostGame then
        return! keptAs host hostGame (at.AddSeconds 1.0)
    else
        return name
}

// How following a game another app hosts ended: played out or left, with what
// to say, or on a game to follow afresh, because the host joined again plays
// on from somewhere other than the game kept here so far, from the instants
// they share and the one they part at, over the connection to that host
type private Followed =
    | Done of said: string list
    | Afresh of Wire.Invite * Mvu.Peer * game: string * kept: int * seed: Instant list

// Plays a seat at a game another device hosts, over the connection made in
// the lobby: every instant the host sends is kept here, so the game can be
// replayed later and Sage studies it as it does a game played here, and every
// question put to the seat is asked here and answered back. The host sends
// the game so far first, of which the seed has come already, and any of it
// sent before is skipped, and the screen skips to its end. Cut off from the
// host, the game can be joined again from a new invite, from whoever hosts it
// then, or hosted from here, from every instant kept so far, with everyone
// else at the table invited back from here
let private follow
    (host: Mvu.Host)
    (invitation: Wire.Invite)
    (peer: Mvu.Peer)
    (id: string)
    (kept: int)
    (seed: Instant list)
    (pace: int option)
    : Async<Followed> = async {
    let! game = keptAs host id DateTime.Now

    use store = Scrubber.Open host game (Some(defaultArg pace paceMilliseconds)) None

    store.CatchUp kept

    // The table runs under any panel opened over it
    let layers = Mvu.Layers host

    // Every instant kept here so far, in order, and how they reach the store:
    // in the order they come, behind whatever is being written
    let held = ResizeArray<Instant>()
    let instants = Channel.CreateUnbounded<Instant>()

    let hold (instant: Instant) : unit =
        held.Add instant
        instants.Writer.TryWrite instant |> ignore

    for instant in seed do
        hold instant

    let keeping =
        asyncSeq {
            let mutable more = true

            while more do
                let! ready = instants.Reader.WaitToReadAsync() |> Async.Await

                match ready, instants.Reader.TryRead() with
                | true, (true, instant) -> yield instant
                | true, _ -> ()
                | false, _ -> more <- false
        }
        |> Persistence.WriteTimelineLazy(host.Persistence.Write game)
        |> AsyncSeq.iter ignore
        |> Async.StartAsTask

    // Whether the last instant kept ends the game, as the RoundEnded in which
    // someone first reaches 200 points does
    let finished () : bool =
        held.Count > 0
        && held[held.Count - 1].Event.IsRoundEnded
        && held[held.Count - 1].Players
           |> List.exists (fun player -> player.FirmScore >= 200u)

    // What the host said at the end
    let mutable said: string list = []

    // The index of the question open at this seat, which its answer names
    let mutable asked = 0

    // The connection to the host, while there is one, the invitation it was
    // made from, and how many instants the host had kept when it was made
    let mutable connection: Mvu.Peer option = Some peer
    let mutable seat = invitation
    let mutable hostKept = kept

    // Set once the game is to be followed afresh
    let mutable afresh: Followed option = None

    // Set once the game is hosted from here, with its driver
    let mutable dealer: (Dealer * Task<unit>) option = None

    // The players a question names, as the instant written just before it
    // holds them, once that instant is here. A hit or stand is asked in just
    // the state that instant holds. An aim is asked partway through a draw,
    // which no instant holds, but only the names in it are shown here
    let namedBefore (at: int) (names: string list) : (Instant * Player list) option =
        if at < 1 || at > held.Count then
            None
        else
            let instant = held[at - 1]

            let players =
                names
                |> List.choose (fun name -> instant.Players |> List.tryFind (fun player -> player.Name = name))

            if players.Length = names.Length then
                Some(instant, players)
            else
                None

    let rec listen (dispatch: Msg -> unit) (peer: Mvu.Peer) : Async<unit> = async {
        match! peer.Receive with
        | None -> return! cut dispatch peer $"lost {seat.From}'s table"
        | Some message ->
            match Wire.Deserialize message with
            | Ok(Wire.Kept(index, files)) when index <= held.Count ->
                match! Wire.InstantOf files with
                | Ok instant when index < held.Count && held[index] <> instant ->
                    afresh <- Some(Afresh(seat, peer, id, hostKept, List.ofSeq (Seq.take index held) @ [ instant ]))
                    dispatch Quitted
                | Ok instant when index = held.Count ->
                    hold instant
                    return! listen dispatch peer
                | _ -> return! listen dispatch peer
            | Ok(Wire.Asking(at, name)) ->
                dispatch (Waiting(at, name))
                return! listen dispatch peer
            | Ok(Wire.Prompted(at, round, turn, name, others, finished)) ->
                match namedBefore at (name :: others @ finished) with
                | Some(instant, player :: rest) ->
                    asked <- at

                    dispatch (
                        Prompted {
                            Round = round
                            Turn = turn
                            At = at
                            Player = player
                            Others = List.take others.Length rest
                            Finished = List.skip others.Length rest
                            Deck = instant.Deck
                            Discards = instant.Discards
                        }
                    )
                | _ -> ()

                return! listen dispatch peer
            | Ok(Wire.Aiming(at, ask, chooser, candidates)) ->
                match namedBefore at (chooser :: candidates) with
                | Some(instant, chooser' :: candidates') ->
                    asked <- at

                    dispatch (
                        Aiming {
                            At = at
                            Ask = ask
                            Chooser = chooser'
                            Candidates = candidates'
                            Deck = instant.Deck
                            Discards = instant.Discards
                        }
                    )
                | _ -> ()

                return! listen dispatch peer
            | Ok(Wire.Notice notice) ->
                dispatch (Noticed notice)
                return! listen dispatch peer
            | Ok(Wire.Ended lines) ->
                said <- lines
                return! cut dispatch peer $"{seat.From} left the game"
            | _ -> return! listen dispatch peer
    }

    // The host is gone, which a game played to its end leaves it once it has
    // said all there is to say
    and cut (dispatch: Msg -> unit) (peer: Mvu.Peer) (why: string) : Async<unit> = async {
        peer.Close()

        match connection with
        | Some current when obj.ReferenceEquals(current, peer) ->
            connection <- None

            if not (finished ()) then
                dispatch (Lost why)
        | _ -> ()
    }

    // Takes the game over: what the host sent is all kept, and the game goes on
    // here from it, with this seat asked here and every other person's invited
    // back from here, waited for meanwhile as anyone who dropped is, and Sage
    // studying the games played here
    let takeOver (dispatch: Msg -> unit) : Async<unit> = async {
        instants.Writer.TryComplete() |> ignore
        do! keeping |> Async.Await

        match List.ofSeq held with
        | [] -> dispatch (Lost $"none of {seat.From}'s game came here to host")
        | history ->
            let seated = history.Head.Players

            let others =
                seated
                |> List.filter (fun player ->
                    player.Name <> seat.Seat
                    && (player.Strategy = Strategy.Custom terminalPrompt
                        || player.Strategy = Strategy.Custom guestPrompt)
                )
                |> List.map (fun player -> player.Name)

            let sageSeated =
                seated |> List.exists (fun player -> player.Strategy = Strategy.Custom sageName)

            let! sage =
                if sageSeated then
                    async {
                        let! study = studyHere host (Some game) (Noticed >> dispatch)
                        return Some(Sage(sageName, study = study))
                    }
                else
                    async.Return None

            // Everyone invited back is sent the game so far as its files, which
            // are kept here already, so they are written nowhere
            let! files =
                history |> List.map (Wire.FilesOf(fun _ _ -> async.Zero())) |> Async.Sequential
            let random = Random(Random.Shared.Next())

            let dealt =
                Dealer(
                    host,
                    game,
                    id,
                    [ seat.Seat ],
                    others,
                    sage,
                    random,
                    List.zip history (List.ofArray files),
                    dispatch
                )
            let driver =
                dealt.Drive(fun decide -> Observation.ContinueWith random decide history)
            dealer <- Some(dealt, driver)
            dispatch (Away dealt.Away)
            dispatch (Noticed "you host the game now")
    }

    // Joins the game again from an invite, from whoever hosts it now: the same
    // game goes on, or a game other than this one is followed afresh
    let rejoin (dispatch: Msg -> unit) : Async<unit> = async {
        let! joined = Lobby.Rejoin layers.Over
        dispatch Closed

        match joined with
        | Some(invite, peer, game', kept') when game' = id ->
            seat <- invite
            hostKept <- kept'
            connection <- Some peer
            store.CatchUp kept'
            dispatch Found
            do! listen dispatch peer
        | Some(invite, peer, game', kept') ->
            afresh <- Some(Afresh(invite, peer, game', kept', []))
            dispatch Quitted
        | None -> ()
    }

    let drive (dispatch: Msg -> unit) : Task<unit> =
        listen dispatch peer |> Async.StartAsTask

    let act (dispatch: Msg -> unit) (effect: Effect) : unit =
        match effect, dealer with
        | Resolve decision, Some(dealt, _) -> dealt.Resolve decision
        | Resolve decision, None ->
            match decision, connection with
            | Answered choice, Some peer -> peer.Send(Wire.Serialize(Wire.Answered(asked, choice)))
            | Aimed player, Some peer -> peer.Send(Wire.Serialize(Wire.Aimed(asked, player.Name)))
            | Quitting, _ -> dispatch Quitted
            | _ -> ()
        | Open, Some(dealt, _) -> inviteBack layers dealt dispatch
        | Open, None -> rejoin dispatch |> Async.Start
        | TakeOver, None -> takeOver dispatch |> Async.Start
        | _ -> ()

    let! _ = table layers.Under game store Follows drive act

    let! said =
        match dealer with
        | Some(dealt, driver) ->
            dealt.Quit()
            dealt.Finish driver
        | None ->
            // Leaving before the host is done tells it, so the seat is played
            // at random
            match afresh, connection with
            | None, Some peer ->
                peer.Send(Wire.Serialize Wire.Left)
                peer.Close()
            | _ -> ()

            async.Return said

    instants.Writer.TryComplete() |> ignore
    do! keeping |> Async.Await

    match afresh with
    | Some afresh -> return afresh
    | None ->
        let hosted = if dealer.IsSome then ", and hosted the rest of it" else ""

        return
            Done(
                said
                @ [
                    $"You sat as {invitation.Seat} at {invitation.From}'s table{hosted}. The game is kept here as {game}."
                ]
            )
}

/// Joins a game another device hosts, from an invitation, asked for unless
/// given, whether as its code or a link with it: the reply to send back is
/// shown, and once the host takes it and everyone invited has joined, the game
/// is played here as at the host, every instant of it kept here too, or, for a
/// game under way, from where it stands. Cut off from the host, the game can
/// be joined again from a new invite or hosted from here. Returns what to say
/// once the game is off the screen
let public Join (host: Mvu.Host) (invite: string option) (pace: int option) : Async<string list> = async {
    let rec following (invitation: Wire.Invite) (peer: Mvu.Peer) (game: string) (kept: int) (seed: Instant list) = async {
        match! follow host invitation peer game kept seed pace with
        | Done said -> return said
        | Afresh(invitation, peer, game, kept, seed) -> return! following invitation peer game kept seed
    }

    match! Lobby.Join host invite with
    | None -> return []
    | Some(invitation, peer, game, kept) -> return! following invitation peer game kept []
}
