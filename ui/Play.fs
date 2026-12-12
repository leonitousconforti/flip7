module public Play

open System
open System.Threading.Channels
open System.Threading.Tasks

open FSharp.Control

open Flip7

let private paceMilliseconds = 400
let private terminalPrompt = "TerminalPrompt"
let private sageName = "Sage"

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
/// Sage, or one of the bots, by name
[<RequireQualifiedAccess>]
type public Seat =
    | Person of name: string
    | Sage
    | Bot of name: string

    /// The name the seat plays under
    member seat.Name: string =
        match seat with
        | Person name
        | Bot name -> name
        | Sage -> sageName

// The names of the people seated, in the order they sit
let private peopleAt (seats: Seat list) : string list =
    seats
    |> List.choose (fun seat ->
        match seat with
        | Seat.Person name -> Some name
        | _ -> None
    )

/// A table checked before it is played at: one to five seats, at least one of
/// them a person's, every person named, with spaces around a name dropped,
/// since a name is shown padded to its column where they cannot be seen, no two
/// players named alike regardless of case, since they would look alike at the
/// table, no person under an AI's name, whether or not that AI is seated, since
/// Sage studies everyone by name, and Sage and each bot seated once at most.
/// The error says what is wrong
let public Check (seats: Seat list) : Result<Seat list, string> =
    let seats =
        seats
        |> List.map (fun seat ->
            match seat with
            | Seat.Person name -> Seat.Person(name.Trim())
            | seat -> seat
        )

    let names = seats |> List.map _.Name
    let people = peopleAt seats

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

/// The table a game kept was played at, read off its first instant, as Run
/// seats it: a person asked at their turns, Sage, or a bot under its name
/// playing its strategy at random, in every seat. A game seating anyone else,
/// such as a simulated one, or a table Check refuses, was not played at a table
/// here, and gives None
let public SeatsOf (seated: Instant) : Seat list option =
    let seats =
        seated.Players
        |> List.map (fun player ->
            match player.Strategy, player.Targeting with
            | Strategy.Custom asks, Targeting.ChoosesExternally aims when
                asks = terminalPrompt && aims = terminalPrompt
                ->
                Some(Seat.Person player.Name)
            | Strategy.Custom asks, Targeting.ChoosesExternally aims when
                asks = sageName && aims = sageName && player.Name = sageName
                ->
                Some Seat.Sage
            | strategy, Targeting.ChoosesRandomly when List.contains (player.Name, strategy) Bots ->
                Some(Seat.Bot player.Name)
            | _ -> None
        )

    if List.forall Option.isSome seats then
        seats |> List.choose id |> Check |> Result.toOption
    else
        None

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

// What Sage knows of everyone before a game: every game played here before, but
// the one named, if any, which is the game itself when it is continued, read
// before the game is kept. A timeline is read whole before it is studied,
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
let private studyHere (host: Mvu.Host) (except: string option) : Async<Study> = async {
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
    Quit: bool
}

type private Msg =
    | Pressed of Mvu.Key
    | Prompted of Prompt
    | Aiming of Aim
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
            | ConsoleKey.E -> { model with Editor = Some(editorFor model prompt) }
            | _ -> model

        | _, _, _ when gameOver model -> { model with Quit = true }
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
    model.Scrubber.Frame,
    model.Scrubber.Snapshot.RoundOf model.Scrubber.Cursor

let private promptFooter (prompt: Prompt) : string =
    let bust =
        Simulation.probabilityToBust prompt.Deck prompt.Discards prompt.Player.Hand (List.isEmpty prompt.Others)
        * 100.0

    let ev =
        Simulation.expectedValueOfHit prompt.Deck prompt.Discards prompt.Player.Hand

    $"{prompt.Player.Name}: %d{Hand.Score prompt.Player.Hand}pts in hand, %.0f{bust}%% bust, EV %+.1f{ev}   [h]it   [s]tand   [e]dit   [q]uit"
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
                | Some prompt, _ -> promptFooter prompt
                | _, Some aim -> aimFooter aim (chosen model aim)
                | _ when gameOver model ->
                    let winner = instant.Players |> List.maxBy (fun player -> player.FirmScore)

                    $"game over: {winner.Name} wins with {winner.FirmScore}pts!   [any key]"
                    |> centered width
                    |> styled [ Ansi.BrightGreen ]
                | _ -> keys "[q at your turn] quit"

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

// Plays a game at a table on a host, under its name and dealt from its Random,
// returning what to say once the game is off the screen. A game that has kept
// no instants yet is dealt from the start, and one that has kept some plays on
// from the last of them, which the screen opens on
let private sit
    (host: Mvu.Host)
    (seats: Seat list)
    (game: string)
    (random: Random)
    (kept: Instant list)
    (pace: int option)
    : Async<string list> = async {
    let humanNames = peopleAt seats

    let sageSeated = seats |> List.contains Seat.Sage

    let paceMs = defaultArg pace paceMilliseconds

    // Bots aim their action cards at random and the humans are asked. Sage's
    // labels name no decider but Sage, which answers for its seat itself
    let players =
        seats
        |> List.map (fun seat ->
            match seat with
            | Seat.Person name -> name, Strategy.Custom terminalPrompt, Targeting.ChoosesExternally terminalPrompt
            | Seat.Sage -> sageName, Strategy.Custom sageName, Targeting.ChoosesExternally sageName
            | Seat.Bot name -> name, List.find (fst >> (=) name) Bots |> snd, Targeting.ChoosesRandomly
        )

    let! sage = async {
        if sageSeated then
            let! study = studyHere host (Some game)
            return Some(Sage(sageName, study = study))
        else
            return None
    }

    use store = Scrubber.Open host game (Some paceMs) None

    // The instants kept so far are taken in as soon as each is read, rather
    // than one each pace, since the screen opens on the last of them
    store.CatchUp kept.Length

    // Instants written so far: the driver advances it, and the decider stamps
    // each prompt with it so the viewer can catch up before asking
    let mutable written = kept.Length

    // The one reply channel. The engine suspends at each prompt, so prompts are
    // strictly sequential and a single shared channel is safe by construction;
    // and channels never run continuations synchronously by default, so
    // answering a prompt from the runtime loop never re-enters the engine
    // inline
    let replies = Channel.CreateUnbounded<Decision>()

    let decider (dispatch: Msg -> unit) : Strategy.Decider =
        Strategy.Decider.Default
        |> Strategy.addTargetingStrategy
            terminalPrompt
            (fun _random _history ask chooser candidates finished decks -> async {
                let deck, discards = decks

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

    // The driver: drains the engine into the host until the game ends on its
    // own. A quit or an edit unwinds the paused engine with an exception, which
    // async propagates here with its original type - an edit continues the same
    // game, right behind the instants already written. Sage, when seated,
    // answers for its own seat on the terminal's decider, which answers every
    // other question, and the game so far its seat's questions come with is how
    // it follows the game, so the continuation after an edit is played on that
    // decider too
    let drive (dispatch: Msg -> unit) : Task<unit> =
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
        // came after the edit, starting from the instants kept before
        let mutable drained: Instant list = List.rev kept

        let rec drain (timeline: Timeline) : Async<unit> = async {
            try
                do!
                    timeline
                    |> Persistence.WriteTimelineLazyFrom (host.Persistence.Write game) written
                    |> AsyncSeq.iter (fun instant ->
                        drained <- instant :: drained
                        written <- written + 1
                    )
            with
            | :? QuitException -> dispatch Quitted
            | :? EditException as edit ->
                let fork = Editor.Fork random decide (List.rev drained) edit.Splice
                return! drain fork
        }

        let timeline =
            match kept with
            | [] -> (random, decide, players) |||> Timeline.SimulateWithDecider
            | kept -> Observation.ContinueWith random decide kept

        let driver = drain timeline

        Async.StartAsTask driver

    let execute (dispatch: Msg -> unit) : Effect -> unit =
        fun effect ->
            match effect with
            | Resolve decision -> replies.Writer.TryWrite decision |> ignore
            | Scrub effect -> Scrubber.Execute store (Scrubbed >> dispatch) effect

    let! _, driver =
        Mvu.run host {
            Init = {
                init with
                    Scrubber = { Scrubber.Empty with Cursor = max 0 (kept.Length - 1) }
            }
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

    do! driver |> Async.Await

    let said =
        match sage with
        | Some sage -> humanNames |> List.map (readOf sage)
        | None -> []

    return said
}

/// Plays a game at a table on a host, returning what to say once the game is
/// off the screen, since anything shown while the game is on screen is drawn
/// over, and the seed it dealt, so that each app can say how to deal the game
/// again. A table Check refuses raises ArgumentException with what is wrong
let public Run
    (host: Mvu.Host)
    (seatsAsGiven: Seat list)
    (seed: int option)
    (pace: int option)
    : Async<string list * int> = async {
    let seats =
        match Check seatsAsGiven with
        | Ok seats -> seats
        | Error problem -> raise (ArgumentException problem)

    // A seed is drawn even when none is given, so that the game can be dealt
    // again from what is said at the end
    let seed = seed |> Option.defaultWith (fun () -> Random.Shared.Next())
    let random = Random(seed)

    let! said = sit host seats (Mvu.Host.NameNow()) random [] pace
    return said, seed
}

/// Plays on a game a host keeps from the last instant it kept, at the table
/// SeatsOf reads off its first, returning what to say once the game is off the
/// screen. Sage, when seated, studies every other game played here, and follows
/// this one from its start, as it would have had the game never stopped. Once
/// the cards dealt so far pin the seed the game was dealt from, it deals on from
/// where that seed had got to, the very cards it would have dealt, and otherwise,
/// such as after an edit, from a seed drawn afresh. A game over continues with
/// nothing, and one not played at a table here raises ArgumentException
let public Continue (host: Mvu.Host) (game: string) (pace: int option) : Async<string list> = async {
    let! kept =
        Persistence.ReadTimeline(host.Persistence.Read game) |> AsyncSeq.toListAsync

    let seats =
        kept
        |> List.tryHead
        |> Option.bind SeatsOf
        |> Option.defaultWith (fun () -> raise (ArgumentException $"{game} was not played at a table here."))

    let random =
        kept
        |> List.fold Oracle.Observe Oracle.Start
        |> Oracle.RandomOf
        |> Option.defaultWith (fun () -> Random())

    return! sit host seats game random kept pace
}
