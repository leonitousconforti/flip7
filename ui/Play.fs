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

// Who plays a guest's seat once the guest has left the table: a bot that plays
// as people tend to and aims at random
let private standIn = Strategy.PlaysLikeAHuman 20u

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
/// where they cannot be seen, no two players named alike regardless of case,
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

// What Sage knows of everyone before a game: every game played here before,
// read before the game is kept. A timeline is read whole before it is studied,
// so that one that cannot be read, such as one written by an older version, is
// skipped rather than studied in part. Simulated games are written under the
// same root with whatever names and strategies were asked for, and games were
// played here before each bot kept its name, and either would blend into a
// bot's study under its name. So a game is studied only if its first instant,
// read before the rest, seats a Custom strategy and seats every bot it does as
// a game played here would: every game played here seats a person on a Custom
// strategy, and a simulated game that declares one stops at the first question
// it asks of that seat. Reading takes some 50 ms a game on disk, so a long
// history keeps the screen blank for seconds, and a line says why until the
// first frame draws over it
let private studyHere (host: Mvu.Host) : Async<Study> = async {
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

    match games.Length with
    | 0 -> ()
    | 1 -> host.Display.Show "Sage is reading the game played here before..."
    | count -> host.Display.Show $"Sage is reading the {count} games played here before..."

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

// A hit or stand asked of the person at the keyboard, as a guest is sent one
type private Prompt = Wire.Prompt

// An action card the person at the keyboard has to give to someone. There is
// no round or turn here: a targeting decider is not told them, which is also
// why the editor cannot be opened mid-aim - it needs both to splice a timeline
type private Aim = Wire.Aim

type private Decision =
    | Answered of Strategy.HitOrStand
    | Aimed of Player
    | Forked of Editor.Splice
    | Quitting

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
    // The newest instant shown, which the cursor follows one instant at a
    // time, never past one unread: the screen is always a view of its frame
    Scrubber: Scrubber.Model
    // The answer to the current prompt: declaring it here is what sends it
    Resolved: Decision option
    // Whether the table is shared with apps on other devices. An edit would
    // change the game under everyone at it, so the editor never opens, and a
    // player may leave between turns rather than only at their own
    Shared: bool
    // What to say while nobody here is asked anything, such as who has left
    Notice: string option
    // Whether the host has left a game it never finished, so that any key
    // leaves
    Ended: bool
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
    | Over
    | Scrubbed of Scrubber.Msg
    | Quitted
    | Tick

type private Effect =
    | Scrub of Scrubber.Effect
    | Resolve of Decision

let private init: Model = {
    Prompt = None
    Aim = None
    Choice = None
    AskedAt = Map.empty
    Editor = None
    Scrubber = Scrubber.Empty
    Resolved = None
    Shared = false
    Notice = None
    Ended = false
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

// The host has left a game it never finished, so nothing more of it will come
let private abandoned (model: Model) : bool = model.Ended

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
    // The store meters ingestion to the pace, so following the newest instant
    // one at a time, once the last has been read, is what unfolds the game at
    // a watchable speed. No guard against moving past an open prompt is
    // needed: the engine is suspended at the ask, so no instant past it exists
    // yet
    | Tick ->
        let scrubber = Scrubber.Refresh model.Scrubber

        if scrubber.Reading.IsNone && scrubber.Cursor < scrubber.Snapshot.Count - 1 then
            {
                model with
                    Scrubber = Scrubber.Move (scrubber.Cursor + 1) scrubber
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

    | Over -> { model with Ended = true }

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
            | ConsoleKey.E when not model.Shared -> { model with Editor = Some(editorFor model prompt) }
            | _ -> model

        | _, _, _ when gameOver model || abandoned model -> { model with Quit = true }

        // At a table shared with other devices nobody here need be asked
        // anything to leave: a guest's host plays on without them, and a host
        // stops the game and tells its guests
        | _ when model.Shared && (key.Key = ConsoleKey.Q || key.Key = ConsoleKey.Escape) -> { model with Quit = true }
        | _ -> model

let private effects (before: Model) (after: Model) : Effect list = [
    yield! Scrubber.Effects before.Scrubber after.Scrubber |> List.map Scrub

    if after.Resolved <> before.Resolved then
        match after.Resolved with
        | Some decision -> Resolve decision
        | None -> ()
]

let private viewKey (model: Model) =
    model.Editor,
    asking model,
    aiming model,
    parked model,
    model.Choice,
    gameOver model,
    abandoned model,
    model.Notice,
    model.Scrubber.Frame,
    model.Scrubber.Snapshot.RoundOf model.Scrubber.Cursor

// The editor is offered only at a table no other device shares
let private promptFooter (shared: bool) (prompt: Prompt) : string =
    let bust =
        Simulation.probabilityToBust prompt.Deck prompt.Discards prompt.Player.Hand (List.isEmpty prompt.Others)
        * 100.0

    let ev =
        Simulation.expectedValueOfHit prompt.Deck prompt.Discards prompt.Player.Hand

    let keys =
        if shared then
            "[h]it   [s]tand   [q]uit"
        else
            "[h]it   [s]tand   [e]dit   [q]uit"

    $"{prompt.Player.Name}: %d{Hand.Score prompt.Player.Hand}pts in hand, %.0f{bust}%% bust, EV %+.1f{ev}   {keys}"
    |> centered width
    |> styled [ Ansi.Bright ]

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
    |> centered width
    |> styled [ Ansi.Bright ]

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
                | Some prompt, _ -> promptFooter model.Shared prompt
                | _, Some aim -> aimFooter aim (chosen model aim)
                | _ when gameOver model ->
                    let winner = instant.Players |> List.maxBy (fun player -> player.FirmScore)

                    $"game over: {winner.Name} wins with {winner.FirmScore}pts!   [any key]"
                    |> centered width
                    |> styled [ Ansi.BrightGreen ]
                | _ when abandoned model ->
                    "the host left the game   [any key]" |> centered width |> styled [ Ansi.Yellow ]
                | _ ->
                    let quit =
                        if model.Shared then
                            "[q] leave"
                        else
                            "[q at your turn] quit"

                    match model.Notice with
                    | Some notice -> $"{notice}   {quit}" |> centered width |> styled [ Ansi.Yellow ]
                    | None -> keys quit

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
// whatever plays the game, and resolve takes each decision made at the
// keyboard. A shared table is one other devices play at too
let private table
    (host: Mvu.Host)
    (game: string)
    (store: Persistence.TimelineStore)
    (shared: bool)
    (drive: (Msg -> unit) -> Task<unit>)
    (resolve: (Msg -> unit) -> Decision -> unit)
    : Async<Model * Task<unit>> =
    let execute (dispatch: Msg -> unit) : Effect -> unit =
        fun effect ->
            match effect with
            | Resolve decision -> resolve dispatch decision
            | Scrub effect -> Scrubber.Execute store (Scrubbed >> dispatch) effect

    Mvu.run host {
        Init = { init with Shared = shared }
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

// A guest at the table, as its host sees it: the connection, and the answers
// read off it, which wait for the question they answer to take them. A guest
// who leaves, or whose connection closes, is gone for good, and every question
// put to it from then on is answered as having no answer. Released, a guest
// answers no more questions, while the connection stays open to say goodbye
type private Guest(name: string, peer: Mvu.Peer) =
    let answers = Channel.CreateUnbounded<Wire.Message>()
    let gone = TaskCompletionSource(TaskCreationOptions.RunContinuationsAsynchronously)

    do
        async {
            let mutable listening = true

            while listening do
                match! peer.Receive with
                | None -> listening <- false
                | Some message ->
                    match Wire.Deserialize message with
                    | Ok(Wire.Answered _ as answer)
                    | Ok(Wire.Aimed _ as answer) -> answers.Writer.TryWrite answer |> ignore
                    | Ok Wire.Left -> listening <- false
                    | _ -> ()

            answers.Writer.TryComplete() |> ignore
            gone.TrySetResult() |> ignore
        }
        |> Async.Start

    member _.Name = name

    /// Completes once the guest has left the table
    member _.Gone: Task = gone.Task

    member _.Send(message: string) : unit = peer.Send message

    /// Puts a question asked at an index to the guest and awaits its answer,
    /// or None once the guest is gone or released
    member _.Ask(question: Wire.Message, at: int) : Async<Wire.Message option> = async {
        peer.Send(Wire.Serialize question)

        let rec answer () = async {
            match! answers.Reader.WaitToReadAsync() |> Async.Await with
            | false -> return None
            | true ->
                match answers.Reader.TryRead() with
                | true, (Wire.Answered(answeredAt, _) as answered) when answeredAt = at -> return Some answered
                | true, (Wire.Aimed(aimedAt, _) as aimed) when aimedAt = at -> return Some aimed
                | _ -> return! answer ()
        }

        return! answer ()
    }

    member _.Release() : unit = answers.Writer.TryComplete() |> ignore

    member _.Close() : unit = peer.Close()

// Deals and plays a game at a table on a host, each guest playing at their
// own device, over the connection they joined with
let private deal
    (host: Mvu.Host)
    (seats: Seat list)
    (peers: Map<string, Mvu.Peer>)
    (seed: int option)
    (pace: int option)
    : Async<string list * int> = async {
    // Everyone asked at their turns, here or at other devices
    let people =
        seats
        |> List.choose (fun seat ->
            match seat with
            | Seat.Person name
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

    let! sage = async {
        if sageSeated then
            let! study = studyHere host
            return Some(Sage(sageName, study = study))
        else
            return None
    }

    let game = Mvu.Host.NameNow()

    use store = Scrubber.Open host game (Some paceMs) None

    // Instants written so far: the driver advances it, and the decider stamps
    // each prompt with it so the viewer can catch up before asking
    let mutable written = 0

    // Each guest, by the seat they play
    let guests = peers |> Map.map (fun name peer -> Guest(name, peer))

    // Says the same to every guest
    let broadcast (message: Wire.Message) : unit =
        if not guests.IsEmpty then
            let text = Wire.Serialize message

            for guest in guests.Values do
                guest.Send text

    // Set once the table here has been left before the game ended, so that the
    // engine stops wherever it is rather than playing on unwatched
    let mutable quitting = false

    // The one reply channel. The engine suspends at each prompt, so prompts are
    // strictly sequential and a single shared channel is safe by construction;
    // and channels never run continuations synchronously by default, so
    // answering a prompt from the runtime loop never re-enters the engine
    // inline
    let replies = Channel.CreateUnbounded<Decision>()

    // What Sage made of every person at the table, here or at other devices
    let readings () : string list =
        match sage with
        | Some sage -> people |> List.map (readOf sage)
        | None -> []

    let decider (dispatch: Msg -> unit) : Strategy.Decider =
        Strategy.Decider.Default
        |> Strategy.addTargetingStrategy
            terminalPrompt
            (fun _random _history ask chooser candidates finished decks -> async {
                let deck, discards = decks
                broadcast (Wire.Asking(written, chooser.Name))

                dispatch (
                    Aiming {
                        At = written
                        Ask = ask
                        Chooser = chooser
                        Candidates = candidates
                        Deck = deck
                        Discards = discards
                    }
                )

                match! replies.Reader.ReadAsync() |> Async.Await with
                | Aimed player -> return player
                | Quitting -> return raise (QuitException())
                // The engine is suspended at this one ask, and the picker is
                // the only thing the keyboard can answer it with
                | decision -> return invalidOp $"answered a target ask with {decision}"
            })
        |> Strategy.addHitOrStandStrategy
            terminalPrompt
            (fun _random _history round turn player others finished decks -> async {
                let deck, discards = decks
                broadcast (Wire.Asking(written, player.Name))

                dispatch (
                    Prompted {
                        Round = round
                        Turn = turn
                        At = written
                        Player = player
                        Others = others
                        Finished = finished
                        Deck = deck
                        Discards = discards
                    }
                )

                match! replies.Reader.ReadAsync() |> Async.Await with
                | Answered decision -> return decision
                | Forked splice -> return raise (EditException splice)
                | Quitting -> return raise (QuitException())
                | decision -> return invalidOp $"answered a hit-or-stand ask with {decision}"
            })
        // A guest's seat is asked over its connection, and the table here marks
        // whom it waits on as the guests' screens do. A guest who has left, or
        // whose answer names nobody the card can go to, is answered for by a
        // stand-in bot on the question's own Random, unless the table here was
        // left, which stops the game
        |> Strategy.addHitOrStandStrategy
            guestPrompt
            (fun random history round turn player others finished decks -> async {
                let deck, discards = decks
                let at = written
                dispatch (Waiting(at, player.Name))
                broadcast (Wire.Asking(at, player.Name))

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

                match! guests[player.Name].Ask(Wire.Prompted prompt, at) with
                | Some(Wire.Answered(_, choice)) -> return choice
                | _ when quitting -> return raise (QuitException())
                | _ ->
                    return!
                        Strategy.Decider.Default.HitOrStand
                            random
                            standIn
                            history
                            round
                            turn
                            player
                            others
                            finished
                            decks
            })
        |> Strategy.addTargetingStrategy
            guestPrompt
            (fun random history ask chooser candidates finished decks -> async {
                let deck, discards = decks
                let at = written
                dispatch (Waiting(at, chooser.Name))
                broadcast (Wire.Asking(at, chooser.Name))

                let aim: Aim = {
                    At = at
                    Ask = ask
                    Chooser = chooser
                    Candidates = candidates
                    Deck = deck
                    Discards = discards
                }

                let candidate (name: string) =
                    candidates |> List.tryFind (fun candidate -> candidate.Name = name)

                match! guests[chooser.Name].Ask(Wire.Aiming aim, at) with
                | Some(Wire.Aimed(_, name)) when (candidate name).IsSome -> return (candidate name).Value
                | _ when quitting -> return raise (QuitException())
                | _ ->
                    return!
                        Strategy.Decider.Default.Target
                            random
                            Targeting.ChoosesRandomly
                            history
                            ask
                            chooser
                            candidates
                            finished
                            decks
            })

    // The driver: drains the engine into the host until the game ends on its
    // own. A quit or an edit unwinds the paused engine with an exception, which
    // async propagates here with its original type - an edit continues the same
    // game, right behind the instants already written. Sage, when seated,
    // answers for its own seat on the terminal's decider, which answers every
    // other question, and the game so far its seat's questions come with is how
    // it follows the game, so the continuation after an edit is played on that
    // decider too
    let drive (dispatch: Msg -> unit) : Task<unit> =
        // The table here is told when a guest leaves. The other guests see a
        // bot play on in that seat
        for guest in guests.Values do
            async {
                do! guest.Gone |> Async.Await

                if not quitting then
                    dispatch (Noticed $"{guest.Name} left, so a bot plays their seat")
            }
            |> Async.Start

        let decide =
            match sage with
            | Some sage ->
                sage.Strategies
                |> Map.fold
                    (fun decider name (hitOrStand, target) ->
                        decider
                        |> Strategy.addHitOrStandStrategy name hitOrStand
                        |> Strategy.addTargetingStrategy name target
                    )
                    (decider dispatch)
            | None -> decider dispatch

        // Every instant drained so far, newest first, so that a game continued
        // after an edit shows its deciders the whole game rather than only what
        // came after the edit
        let mutable drained: Instant list = []

        let rec drain (timeline: Timeline) : Async<unit> = async {
            try
                do!
                    timeline
                    |> AsyncSeq.takeWhile (fun _ -> not quitting)
                    |> Persistence.WriteTimelineLazyFrom (host.Persistence.Write game) written
                    |> AsyncSeq.iter (fun instant ->
                        drained <- instant :: drained
                        broadcast (Wire.Kept(written, instant))
                        written <- written + 1
                    )
            with
            | :? QuitException -> dispatch Quitted
            | :? EditException as edit ->
                let fork = Editor.Fork random decide (List.rev drained) edit.Splice
                return! drain fork
        }

        // The guests hear what Sage made of everyone as soon as nothing more
        // of the game will come, rather than once the screen here is left
        let driver = async {
            do! (random, decide, players) |||> Timeline.SimulateWithDecider |> drain
            broadcast (Wire.Ended(readings ()))
        }

        Async.StartAsTask driver

    // Every guest learns what the game is kept as before its first instant
    broadcast (Wire.Started game)

    let resolve (_: Msg -> unit) (decision: Decision) : unit =
        replies.Writer.TryWrite decision |> ignore

    let! _, driver = table host game store (not guests.IsEmpty) drive resolve

    // Left before the game ended, the engine stops wherever it waits: on a
    // question to this table, which the quit answers, on a guest, who is let
    // go, or on its next instant
    quitting <- true
    replies.Writer.TryWrite Quitting |> ignore

    for guest in guests.Values do
        guest.Release()

    do! driver |> Async.Await

    let said = readings ()

    // The guests have heard all there is to say, and are given a moment to
    // take it in before the connections close
    if not guests.IsEmpty then
        do! Async.Sleep 500

        for guest in guests.Values do
            guest.Close()

    return said, seed
}

/// Plays a game at a table on a host, returning what to say once the game is
/// off the screen, since anything shown while the game is on screen is drawn
/// over, and the seed it dealt, if it dealt one, so that each app can say how
/// to deal the game again. Every guest is invited in a lobby first and plays at
/// their own device, and a table left before all of them have joined is never
/// dealt. A table Check refuses raises ArgumentException with what is wrong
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

// Plays a seat at a game another device hosts, over the connection made in
// the lobby: every instant the host sends is kept here, so the game can be
// replayed later and Sage studies it as it does a game played here, and every
// question put to the seat is asked here and answered back
let private follow
    (host: Mvu.Host)
    (invitation: Wire.Invite)
    (peer: Mvu.Peer)
    (hostGame: string)
    (pace: int option)
    : Async<string list> = async {
    let! game = keptAs host hostGame DateTime.Now

    use store = Scrubber.Open host game (Some(defaultArg pace paceMilliseconds)) None

    // What the host said at the end, and whether it has finished saying
    // anything, having ended the game or left it
    let mutable said: string list = []
    let mutable ended = false

    // Whether the last instant the host sent ends the game, as the RoundEnded
    // in which someone first reaches 200 points does
    let mutable finished = false

    // The index of the question open at this seat, which its answer names
    let mutable asked = 0

    // The connection is read in order. Instants are kept in the order they
    // come, behind whatever is being written, and a question waits on screen
    // until the instants before it have been shown
    let drive (dispatch: Msg -> unit) : Task<unit> =
        let instants = Channel.CreateUnbounded<Instant>()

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

        async {
            let! kept = Async.StartChild keeping
            let mutable listening = true

            while listening do
                match! peer.Receive with
                | None -> listening <- false
                | Some message ->
                    match Wire.Deserialize message with
                    | Ok(Wire.Kept(_, instant)) ->
                        finished <-
                            instant.Event.IsRoundEnded
                            && instant.Players |> List.exists (fun player -> player.FirmScore >= 200u)

                        instants.Writer.TryWrite instant |> ignore
                    | Ok(Wire.Asking(at, name)) -> dispatch (Waiting(at, name))
                    | Ok(Wire.Prompted prompt) ->
                        asked <- prompt.At
                        dispatch (Prompted prompt)
                    | Ok(Wire.Aiming aim) ->
                        asked <- aim.At
                        dispatch (Aiming aim)
                    | Ok(Wire.Ended lines) ->
                        said <- lines
                        listening <- false
                    | _ -> ()

            instants.Writer.TryComplete() |> ignore
            do! kept
            ended <- true

            // A game played to its end is over once its last instant is shown,
            // which may be a while after the host says so, as this screen
            // shows the game at its own pace
            if not finished then
                dispatch Over
        }
        |> Async.StartAsTask

    let resolve (dispatch: Msg -> unit) (decision: Decision) : unit =
        match decision with
        | Answered choice -> peer.Send(Wire.Serialize(Wire.Answered(asked, choice)))
        | Aimed player -> peer.Send(Wire.Serialize(Wire.Aimed(asked, player.Name)))
        | Forked _
        | Quitting -> dispatch Quitted

    let! _, driver = table host game store true drive resolve

    // Leaving before the host is done tells it, so a bot takes the seat
    if not ended then
        peer.Send(Wire.Serialize Wire.Left)

    peer.Close()
    do! driver |> Async.Await

    return
        said
        @ [
            $"You sat as {invitation.Seat} at {invitation.From}'s table. The game is kept here as {game}."
        ]
}

/// Joins a game another device hosts, from an invitation, asked for unless
/// given, whether as its code or a link with it: the reply to send back is
/// shown, and once the host takes it and everyone invited has joined, the game
/// is played here as at the host, every instant of it kept here too. Returns
/// what to say once the game is off the screen
let public Join (host: Mvu.Host) (invite: string option) (pace: int option) : Async<string list> = async {
    match! Lobby.Join host invite with
    | None -> return []
    | Some(invitation, peer, hostGame) -> return! follow host invitation peer hostGame pace
}
