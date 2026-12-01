[<AutoOpen>]
module public ReplayScreen

open Flip7

let private barWidth = width - 2

/// Renders a progress bar for the timeline, with round boundaries and the
/// current cursor position marked. Takes plain values rather than the store, so
/// a single Snapshot per frame flows down through the whole render.
let private progressBar (snapshot: Persistence.Snapshot) (cursor: int) : string =
    let cellOf index = index * barWidth / snapshot.Count
    let cells = Array.create barWidth "─"

    for index in snapshot.RoundEnds do
        cells[cellOf index] <- "┊"

    cells[cellOf cursor] <- styled [ Ansi.BrightGreen ] "●"
    "├" + String.concat "" cells + "┤"

// A frame of a replay: the content above the progress bar and its keys
let private replayFrame
    (status: string)
    (caption: string)
    (content: string list)
    (snapshot: Persistence.Snapshot)
    (cursor: int)
    : string =
    let bottom = $"\n{progressBar snapshot cursor}\n"
    let footer =
        keys "[↔] scrub   [↕] jump rounds   [home/end] start/end   [q/esc] quit"
    Frame status caption content bottom footer

// The status of a frame whose instant is not on screen: the game and the cursor
let private cursorStatus (source: string) (snapshot: Persistence.Snapshot) (cursor: int) : string =
    statusLine $"replay: {source}" $"instant {cursor + 1}/{snapshot.Count}"

let public RenderTable (source: string) (snapshot: Persistence.Snapshot) (cursor: int) (instant: Instant) : string =
    let count = snapshot.Count
    let growing = if snapshot.IsComplete then "" else "+"
    let round =
        $"round {snapshot.RoundOf cursor}/{snapshot.RoundOf(count - 1)}{growing}"
    let status =
        statusLine $"replay: {source}" $"{round}   instant {cursor + 1}/{count}{growing}"

    let caption =
        if snapshot.IsComplete && cursor = count - 1 then
            let winner = instant.Players |> List.maxBy (fun player -> player.FirmScore)

            $"game over: {winner.Name} wins with {winner.FirmScore}pts!"
            |> centered width
            |> styled [ Ansi.BrightGreen ]
        else
            string instant.Event |> centered width |> styled (captionStyle instant.Event)

    replayFrame status caption (playerRows None None instant) snapshot cursor

let public RenderError (source: string) (snapshot: Persistence.Snapshot) (cursor: int) (error: exn) : string =
    let caption =
        $"could not read instant {cursor + 1} - {error.Message}"
        |> centered width
        |> styled [ Ansi.BrightRed ]

    replayFrame (cursorStatus source snapshot cursor) caption [] snapshot cursor

let public RenderLoading (source: string) (snapshot: Persistence.Snapshot) (cursor: int) (spin: int64) : string =
    let caption =
        $"{Spinner.View spin} loading instant {cursor + 1}"
        |> centered width
        |> styled [ Ansi.Dim; Ansi.Cyan ]

    replayFrame (cursorStatus source snapshot cursor) caption [] snapshot cursor
