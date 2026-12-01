[<AutoOpen>]
module public Render

open Flip7

let private width = 80
let private playerSlots = 5
let private barWidth = width - 2
let private spinner = [| "⠋"; "⠙"; "⠹"; "⠸"; "⠼"; "⠴"; "⠦"; "⠧"; "⠇"; "⠏" |]

/// How scared a player should be of busting.
let private bustEmoji (probabilityToBust: float) : string =
    if probabilityToBust >= 50.0 then "😵"
    elif probabilityToBust >= 45.0 then "😵‍💫"
    elif probabilityToBust >= 40.0 then "🫪"
    elif probabilityToBust >= 35.0 then "🫣"
    elif probabilityToBust >= 30.0 then "😱"
    elif probabilityToBust >= 25.0 then "😰"
    elif probabilityToBust >= 20.0 then "😬"
    elif probabilityToBust >= 15.0 then "😐"
    elif probabilityToBust >= 10.0 then "🤔"
    elif probabilityToBust >= 5.0 then "🙂"
    else "😎"

/// Compact alternative to Card.ToString for the fixed-width card boxes: the
/// full action card names are too wide and would break the box layout.
let private cardLabel (card: Card) : string =
    match card with
    | ActionCard Card.Deal3 -> "D3"
    | ActionCard Card.Freeze -> "FZ"
    | ActionCard Card.SecondChance -> "SC"
    | _ -> card.ToString()

/// Style for an Event.
let private captionStyle (event: Event) : string list =
    match event with
    | Busted _ -> [ Ansi.BrightRed ]
    | Flip7Achieved _ -> [ Ansi.BrightMagenta ]
    | RoundEnded _ -> [ Ansi.BrightYellow ]
    | Froze _ -> [ Ansi.BrightCyan ]
    | _ -> []

/// Renders a progress bar for the timeline, with round boundaries and the
/// current cursor position marked. Takes plain values rather than the store, so
/// a single Snapshot per frame flows down through the whole render.
let private progressBar (count: int) (roundEnds: int list) (cursor: int) : string =
    let cellOf index = index * barWidth / count
    let cells = Array.create barWidth "─"

    for index in roundEnds do
        cells[cellOf index] <- "┊"

    cells[cellOf cursor] <- styled [ Ansi.BrightGreen ] "●"
    "├" + String.concat "" cells + "┤"

/// The left and right ends of a status row, justified to the full width.
let private statusLine (left: string) (right: string) : string =
    let leftWidth = visualLength left
    let rightWidth = visualLength right
    let middle = String.replicate (max 0 (width - leftWidth - rightWidth)) " "
    left + middle + right

let public playerRow
    (probabilityToBust: float)
    (highlighted: bool)
    (dimmed: bool)
    (annotation: string)
    (player: Player)
    : string =
    let isBusted = Hand.IsBust player.Hand
    let tentativeScore = if isBusted then 0u else Hand.Score player.Hand

    let preamble =
        sprintf
            "%s%s %s (%dpts + %dpts?, %.2f%%): "
            player.Name
            annotation
            (bustEmoji probabilityToBust)
            player.FirmScore
            tentativeScore
            probabilityToBust

    ((String.replicate 40 " ", padRight 40 preamble, String.replicate 40 " "), player.Hand)
    ||> List.fold (fun (topRow, midRow, botRow) card ->
        let c = (cardLabel card).PadRight(2).PadLeft(3)
        topRow + "┌───┐", midRow + $"│{c}│", botRow + "└───┘"
    )
    |> fun (top, mid, bot) ->
        let styles = if highlighted then [ Ansi.Inverse ] else []
        styled styles top, styled styles mid, styled styles bot
    |> fun (top, mid, bot) ->
        let styles = if dimmed then [ Ansi.Dim; Ansi.Italic ] else []
        styled styles top, styled styles mid, styled styles bot
    |> fun (top, mid, bot) -> String.concat "\n" [ top; mid; bot ]

let public playerRows (prompting: string option) (aiming: string option) (instant: Instant) : string list =
    let actor = instant.Event.Actor()

    instant.Players
    |> List.map (fun player ->
        let onlyPlayerNotBusted =
            instant.Players
            |> List.forall (fun p -> Hand.IsBust p.Hand || p.Name = player.Name)

        let probabilityToBust =
            Simulation.probabilityToBust instant.Deck instant.Discards player.Hand onlyPlayerNotBusted
            * 100.0

        let aimed = aiming = Some player.Name
        let annotation =
            if aimed then " (▸)"
            elif prompting = Some player.Name then " (▸)"
            else ""

        let highlighted =
            if aimed then true
            elif prompting = Some player.Name then true
            else prompting.IsNone && actor = Some player.Name

        let dimmed = Hand.IsBust player.Hand
        playerRow probabilityToBust highlighted dimmed annotation player
    )

let public Frame (status: string) (caption: string) (content: string list) (bottom: string) (footer: string) : string =
    let rule = String.replicate width "─"

    [ rule; status; caption; rule ]
    @ content
    @ List.replicate (max 0 (playerSlots - List.length content) * 3) ""
    @ [ rule; bottom; footer ]
    |> String.concat "\n"

let public RenderTable
    (source: string)
    ((count, isComplete, roundEnds): int * bool * int list)
    (cursor: int)
    (instant: Instant)
    : string =
    let round = Persistence.TimelineStore.RoundOf roundEnds cursor
    let knownRounds = Persistence.TimelineStore.RoundOf roundEnds (count - 1)
    let growing = if isComplete then "" else "+"

    let statusRight = $"replay: {source}"
    let statusLeftRound = $"round {round}/{knownRounds}{growing}"
    let statusLeftCursor = $"instant {cursor + 1}/{count}{growing}"
    let status = statusLine statusRight $"{statusLeftRound}   {statusLeftCursor}"

    let caption =
        if isComplete && cursor = count - 1 then
            let winner = instant.Players |> List.maxBy (fun player -> player.FirmScore)

            $"game over: {winner.Name} wins with {winner.FirmScore}pts!"
            |> centered width
            |> styled [ Ansi.BrightGreen ]
        else
            string instant.Event |> centered width |> styled (captionStyle instant.Event)

    let content = playerRows None None instant
    let bottom = $"\n{progressBar count roundEnds cursor}\n"
    let footer =
        "[↔] scrub   [↕] jump rounds   [home/end] start/end   [q/esc] quit"
        |> centered width
        |> styled [ Ansi.Dim; Ansi.Cyan ]

    Frame status caption content bottom footer

let public RenderError
    (source: string)
    ((count, _isComplete, roundEnds): int * bool * int list)
    (cursor: int)
    (error: exn)
    : string =
    let status = statusLine $"replay: {source}" $"instant {cursor + 1}/{count}"
    let caption =
        $"could not read instant {cursor + 1} - {error.Message}"
        |> centered width
        |> styled [ Ansi.BrightRed ]

    let content = []
    let bottom = $"\n{progressBar count roundEnds cursor}\n"
    let footer =
        "[↔] scrub   [↕] jump rounds   [home/end] start/end   [q/esc] quit"
        |> centered width
        |> styled [ Ansi.Dim; Ansi.Cyan ]

    Frame status caption content bottom footer

let public RenderLoading
    (source: string)
    ((count, _isComplete, roundEnds): int * bool * int list)
    (cursor: int)
    (spin: int64)
    : string =
    let status = statusLine $"replay: {source}" $"instant {cursor + 1}/{count}"
    let caption =
        $"{spinner[int (spin % int64 spinner.Length)]} loading instant {cursor + 1}"
        |> centered width
        |> styled [ Ansi.Dim; Ansi.Cyan ]

    let content = []
    let bottom = $"\n{progressBar count roundEnds cursor}\n"
    let footer =
        "[↔] scrub   [↕] jump rounds   [home/end] start/end   [q/esc] quit"
        |> centered width
        |> styled [ Ansi.Dim; Ansi.Cyan ]

    Frame status caption content bottom footer

/// How many lines a screen keeps for what it lists: as many as the player rows
/// take
let public contentRows = playerSlots * 3

// Cuts text to a number of columns, marking the cut with an ellipsis
let private fit (columns: int) (text: string) : string =
    if visualLength text <= columns then
        text
    else
        let elements = System.Globalization.StringInfo.GetTextElementEnumerator text
        let mutable kept = ""

        while elements.MoveNext() && visualLength (kept + elements.GetTextElement()) < columns do
            kept <- kept + elements.GetTextElement()

        kept + "…"

// Text broken at spaces into lines as wide as the screen, less a margin
let private wrapped (text: string) : string list =
    text.Split ' '
    |> Array.fold
        (fun (lines: string list) word ->
            match lines with
            | last :: earlier when visualLength last + 1 + visualLength word <= width - 2 ->
                $"{last} {word}" :: earlier
            | _ -> word :: lines
        )
        []
    |> List.rev

// Lines cut or padded to the lines a screen keeps for what it lists
let private filled (lines: string list) : string list =
    let lines = List.truncate contentRows lines
    lines @ List.replicate (contentRows - List.length lines) ""

let private keys (text: string) : string =
    text |> centered width |> styled [ Ansi.Dim; Ansi.Cyan ]

let private hint (text: string) : string =
    text |> centered width |> styled [ Ansi.Dim ]

// A count of something, as in "1 aim" or "2 aims"
let private countOf (count: int) (thing: string) : string =
    if count = 1 then $"1 {thing}" else $"{count} {thing}s"

// A probability as a bar some columns long, in eighths of a column
let private bar (columns: int) (fraction: float) : string =
    let eighths = int (round (max 0.0 (min 1.0 fraction) * float (columns * 8)))
    let partial = [| ""; "▏"; "▎"; "▍"; "▌"; "▋"; "▊"; "▉" |]
    padRight columns (String.replicate (eighths / 8) "█" + partial[eighths % 8])

/// Rows of a list in a window some lines tall, scrolled to keep the choice in
/// the middle, the chosen row marked and highlighted across the screen. Each
/// row is plain text, cut to fit
let public Choices (visible: int) (choice: int) (rows: string list) : string list =
    let top = max 0 (min (choice - visible / 2) (List.length rows - visible))

    rows
    |> List.skip top
    |> List.truncate visible
    |> List.mapi (fun row line ->
        let line = fit (width - 3) line

        if top + row = choice then
            styled [ Ansi.Inverse ] (padRight width $" ▸ {line}")
        else
            $"   {line}"
    )

/// The menu: what can be done, each with what it does, and what the last game
/// said once it was over, if anything
let public RenderMenu (options: (string * string) list) (choice: int) (notice: string list) : string =
    let status = statusLine "flip7" "first to 200pts wins"
    let caption = hint "what would you like to do?"
    let labelWidth = options |> List.map (fst >> visualLength) |> List.fold max 0

    let rows =
        options
        |> List.map (fun (label, description) -> $"{padRight labelWidth label}   {description}")
        |> Choices options.Length choice

    let notice = notice |> List.collect wrapped |> List.map (fun line -> $" {line}")
    let content = rows @ [ "" ] @ notice

    Frame status caption (filled content) "\n\n" (keys "[↕] pick   [enter] go   [q/esc] quit")

// A row of a list of games: its name, padded to the widest, then who sat at it
// once its first instant is read
let private gameRow
    (nameWidth: int)
    (seats: Map<string, Result<string list, string>>)
    (mark: string)
    (game: string)
    : string =
    let seated =
        match Map.tryFind game seats with
        | Some(Ok names) -> String.concat ", " names
        | Some(Error _) -> "who sat here could not be read"
        | None -> ""

    $"{mark}{padRight nameWidth game}   {seated}"

let private nameWidthOf (games: string list) : int =
    games |> List.map visualLength |> List.fold max 0

// A list of games' caption and keys, unless a question about one of them, or
// what came of one, takes their place
let private captionAndKeys (prompt: (string * string) option) (caption: string) (footer: string) : string * string =
    match prompt with
    | Some(question, answers) -> question |> fit (width - 2) |> centered width |> styled [ Ansi.Yellow ], keys answers
    | None -> hint caption, keys footer

/// The games kept, newest first, each with who was seated at it once its first
/// instant is read, for one to be picked to replay or deleted. A prompt, a
/// question about the game picked or what came of one, and the keys that
/// answer it, takes the place of the caption and the keys
let public RenderGames
    (games: string list)
    (seats: Map<string, Result<string list, string>>)
    (choice: int)
    (prompt: (string * string) option)
    : string =
    let count = List.length games
    let status =
        statusLine "replay: newest first" (if count > 0 then $"game {choice + 1}/{count}" else "")

    let rows =
        games
        |> List.map (gameRow (nameWidthOf games) seats "")
        |> Choices contentRows choice

    let caption, footer =
        if count > 0 then
            captionAndKeys
                prompt
                "pick a game to replay"
                "[↕] pick   [home/end] newest/oldest   [enter] replay   [d] delete   [q/esc] back"
        else
            captionAndKeys prompt "no games are kept yet" "[q/esc] back"

    Frame status caption (filled rows) "\n\n" footer

/// The games kept, newest first, for some to be picked to run inference on,
/// and the stats of those picked once each is read whole: how many games they
/// are and how many rounds each lasted, and for each player, the games they
/// sat at and won, the share of those they won, and per game they sat at,
/// their points, flip7s, busts and decisions to hit or stand. Some picked games
/// may still be being read, and some may not have been read at all. The game
/// the picker sits on can be deleted, and a prompt takes the place of the
/// caption and the keys as in RenderGames
let public RenderPicks
    (games: string list)
    (seats: Map<string, Result<string list, string>>)
    (choice: int)
    (picked: Set<string>)
    ((counted, stats): uint * TimelineStats.Stats)
    (reading: int)
    (unreadable: int)
    (prompt: (string * string) option)
    : string =
    let count = List.length games
    let status =
        statusLine "inference: newest first" $"{picked.Count} of {count} picked"

    let rows =
        games
        |> List.map (fun game -> gameRow (nameWidthOf games) seats (if picked.Contains game then "● " else "○ ") game)
        |> Choices 7 choice

    // A player's tally over every round, per game picked, then per game they
    // sat at
    let total (byRound: Map<uint, Map<string, float>>) (name: string) : float =
        byRound
        |> Map.toSeq
        |> Seq.sumBy (fun (_, players) -> players |> Map.tryFind name |> Option.defaultValue 0.0)

    let summary =
        let state = [
            if counted > 0u then
                $"%.1f{stats.Rounds} rounds a game"
            if reading > 0 then
                $"reading {reading}…"
            if unreadable > 0 then
                $"{unreadable} could not be read"
        ]

        match picked.Count, state with
        | 0, _ -> "pick games with space to see their stats"
        | picks, [] -> $"{picks} picked"
        | picks, state -> $"""{picks} picked: {String.concat ", " state}"""

    let table = [
        if counted > 0u then
            sprintf
                "%s%5s %5s %9s %8s %8s %7s %11s"
                (padRight 14 "player")
                "games"
                "won"
                "win rate"
                "points"
                "flip7s"
                "busts"
                "decisions"

            let players =
                stats.Seated |> Map.toList |> List.sortBy (fun (name, seated) -> -seated, name)

            let shown = if players.Length > 5 then 4 else 5

            for name, seated in List.truncate shown players do
                let perGame (byRound: Map<uint, Map<string, float>>) = total byRound name / seated
                let won = stats.Won |> Map.tryFind name |> Option.defaultValue 0.0

                // Both are shares of the games picked, so their ratio is the
                // share won of the games sat at
                sprintf
                    "%s%5.0f %5.0f %8.0f%% %8.1f %8.2f %7.2f %11.1f"
                    (padRight 14 (fit 14 name))
                    (seated * float counted)
                    (won * float counted)
                    (won / seated * 100.0)
                    (perGame stats.Points)
                    (perGame stats.Flip7s)
                    (perGame stats.Busts)
                    (perGame stats.Decisions)

            if players.Length > shown then
                $"and {players.Length - shown} more"
    ]

    let content =
        rows
        @ List.replicate (7 - rows.Length) ""
        @ [ ""; $" {summary}" ]
        @ (table |> List.map (fun line -> $"   {line}"))

    let caption, footer =
        if count > 0 then
            captionAndKeys
                prompt
                "pick the games to read how everyone plays in them"
                "[↕] move   [space] pick   [a] all   [enter] read   [d] delete   [q/esc] back"
        else
            captionAndKeys prompt "no games are kept yet" "[q/esc] back"

    Frame status caption (filled content) "\n\n" footer

/// A table being seated: lines for what sits in each seat, with the field the
/// cursor is on marked, what is wrong with the table, if anything, and the keys
let public RenderSeating
    ((left, right): string * string)
    (caption: string)
    (lines: string list)
    (focus: int)
    (problem: string option)
    (footer: string)
    : string =
    let bottom =
        match problem with
        | Some problem ->
            match
                wrapped problem
                |> List.map (fun line -> styled [ Ansi.BrightYellow ] $" {line}")
            with
            | [ line ] -> [ ""; line; "" ]
            | lines -> lines @ [ ""; ""; "" ] |> List.truncate 3
        | None -> [ ""; hint "ready: [enter] to begin"; "" ]

    let content = lines |> Choices contentRows focus |> filled
    Frame (statusLine left right) (hint caption) content (String.concat "\n" bottom) (keys footer)

/// Inference over some games under way: what it is reading, or why it failed
let public RenderStudying (games: int) (failure: string option) (spin: int64) : string =
    let status = statusLine "inference" (countOf games "game")

    let caption =
        match failure with
        | Some failure ->
            $"could not read how they play - {failure}"
            |> fit width
            |> centered width
            |> styled [ Ansi.BrightRed ]
        | None ->
            $"{spinner[int (spin % int64 spinner.Length)]} reading how everyone plays"
            |> centered width
            |> styled [ Ansi.Dim; Ansi.Cyan ]

    Frame status caption (filled []) "\n\n" (keys "[q/esc] back")

/// What inference over some games makes of everyone seated at them, most
/// decisions first: how often they hit, the strategy that best explains their
/// decisions to hit or stand and the targeting that best explains how they aim,
/// with the chosen player's most likely three of each, and what they were
/// seated declaring they play, if anything. Some of the games may not have been
/// read, and are left out
let public RenderInference
    (games: int)
    (players: (string * PlayerModel option * string list) list)
    (unread: int)
    (choice: int)
    : string =
    let counted = countOf games "game"
    let position =
        if players.IsEmpty then
            ""
        else
            $"   player {choice + 1}/{players.Length}"
    let status = statusLine "inference" $"{counted}{position}"

    let caption = hint "what inference makes of each player, most decisions first"

    let header = "   player          decisions   hits   aims   plays like"

    let rows =
        players
        |> List.map (fun (name, model, _) ->
            match model with
            | Some model ->
                let plays =
                    if model.Observations > 0 then
                        let strategy, probability = List.head model.StrategyPosterior
                        $"{strategy} (%.0f{probability * 100.0}%%)"
                    else
                        "never seen deciding"

                let hits =
                    if model.Observations > 0 then
                        $"%.0f{model.HitRate * 100.0}%%"
                    else
                        "-"

                $"{padRight 14 (fit 14 name)}{model.Observations, 11}{hits, 7}{model.Aims, 7}   {plays}"
            | None -> $"{padRight 14 (fit 14 name)}{0, 11}{'-', 7}{0, 7}   never seen deciding"
        )
        |> Choices 5 choice

    let rows = rows @ List.replicate (5 - rows.Length) ""

    // The most likely three of a posterior, each with its probability as a bar
    let likeliest (posterior: ('a * float) list) : string list =
        posterior
        |> List.truncate 3
        |> List.map (fun (candidate, probability) ->
            sprintf
                "     %s %s %5.1f%%"
                (padRight 38 (fit 38 (string candidate)))
                (bar 24 probability)
                (probability * 100.0)
        )

    // Three lines for each posterior, so the aims sit at the same place for
    // every player
    let threeOf (lines: string list) =
        lines @ List.replicate (3 - lines.Length) ""

    let detail, declared =
        match List.tryItem choice players with
        | None -> [ "   none of the games could be read" ], ""
        | Some(name, None, declared) ->
            [ $"   {name} was never seen deciding or aiming at one of two or more players" ],
            String.concat "; " declared
        | Some(name, Some model, declared) ->
            let decisions =
                if model.Observations > 0 then
                    $"""   {name} hits or stands like this ({countOf model.Observations "decision"})"""
                    :: threeOf (likeliest model.StrategyPosterior)
                else
                    $"   {name} was never seen deciding to hit or stand" :: threeOf []

            let aims =
                if model.Aims > 0 then
                    $"""   and aims like this ({countOf model.Aims "aim"} at one of two or more players)"""
                    :: likeliest model.TargetingPosterior
                else
                    [ $"   {name} was never seen aiming at one of two or more players" ]

            decisions @ aims, String.concat "; " declared

    let bottom = [
        ""
        (match List.tryItem choice players, declared with
         | Some(name, _, _), declared when declared <> "" ->
             $"   {name} was seated declaring {declared}" |> fit width |> styled [ Ansi.Dim ]
         | _ -> "")
        (if unread > 0 then
             $"   {unread} of the games could not be read and are left out"
             |> styled [ Ansi.BrightYellow ]
         else
             "")
    ]

    let content = [ styled [ Ansi.Dim ] header ] @ rows @ [ "" ] @ detail

    Frame status caption (filled content) (String.concat "\n" bottom) (keys "[↕] player   [q/esc] back")

let public RenderPlay
    (round: int)
    (instant: Instant)
    (prompting: string option)
    (aiming: string option)
    (footer: string)
    : string =
    let status = statusLine "play: first to 200pts wins" $"round {round}"
    let captionStyle = captionStyle instant.Event
    let caption = string instant.Event |> centered width |> styled captionStyle
    let content = playerRows prompting aiming instant
    let bottom = "\n\n"
    Frame status caption content bottom footer
