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

// Lines cut or padded to the lines a screen keeps for what it lists
let private filled (lines: string list) : string list =
    let lines = List.truncate contentRows lines
    lines @ List.replicate (contentRows - List.length lines) ""

let private keys (text: string) : string =
    text |> centered width |> styled [ Ansi.Dim; Ansi.Cyan ]

let private hint (text: string) : string =
    text |> centered width |> styled [ Ansi.Dim ]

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

/// The games kept, newest first, each with who was seated at it once its first
/// instant is read, for some to be picked to delete. A prompt, a question about
/// the games picked or what came of deleting them, and the keys that answer
/// it, takes the place of the caption and the keys
let public RenderDeletions
    (games: string list)
    (seats: Map<string, Result<string list, string>>)
    (choice: int)
    (picked: Set<string>)
    (prompt: (string * string) option)
    : string =
    let count = List.length games
    let status = statusLine "delete: newest first" $"{picked.Count} of {count} picked"

    let rows =
        games
        |> List.map (fun game -> gameRow (nameWidthOf games) seats (if picked.Contains game then "● " else "○ ") game)
        |> Choices contentRows choice

    let caption, footer =
        match prompt, count with
        | Some(question, answers), _ -> question |> fit (width - 2) |> centered width |> styled [ Ansi.Yellow ], answers
        | None, 0 -> hint "no games are kept yet", "[q/esc] quit"
        | None, _ ->
            hint "pick the games to delete for good",
            "[↕] move   [space] pick   [a] all   [enter] delete   [q/esc] quit"

    Frame status caption (filled rows) "\n\n" (keys footer)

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
