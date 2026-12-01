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

let public RenderTable (source: string) (snapshot: Persistence.Snapshot) (cursor: int) (instant: Instant) : string =
    let count = snapshot.Count
    let round = snapshot.RoundOf cursor
    let knownRounds = snapshot.RoundOf(count - 1)
    let growing = if snapshot.IsComplete then "" else "+"

    let statusRight = $"replay: {source}"
    let statusLeftRound = $"round {round}/{knownRounds}{growing}"
    let statusLeftCursor = $"instant {cursor + 1}/{count}{growing}"
    let status = statusLine statusRight $"{statusLeftRound}   {statusLeftCursor}"

    let caption =
        if snapshot.IsComplete && cursor = count - 1 then
            let winner = instant.Players |> List.maxBy (fun player -> player.FirmScore)

            $"game over: {winner.Name} wins with {winner.FirmScore}pts!"
            |> centered width
            |> styled [ Ansi.BrightGreen ]
        else
            string instant.Event |> centered width |> styled (captionStyle instant.Event)

    let content = playerRows None None instant
    let bottom = $"\n{progressBar snapshot cursor}\n"
    let footer =
        "[↔] scrub   [↕] jump rounds   [home/end] start/end   [q/esc] quit"
        |> centered width
        |> styled [ Ansi.Dim; Ansi.Cyan ]

    Frame status caption content bottom footer

let public RenderError (source: string) (snapshot: Persistence.Snapshot) (cursor: int) (error: exn) : string =
    let status = statusLine $"replay: {source}" $"instant {cursor + 1}/{snapshot.Count}"
    let caption =
        $"could not read instant {cursor + 1} - {error.Message}"
        |> centered width
        |> styled [ Ansi.BrightRed ]

    let content = []
    let bottom = $"\n{progressBar snapshot cursor}\n"
    let footer =
        "[↔] scrub   [↕] jump rounds   [home/end] start/end   [q/esc] quit"
        |> centered width
        |> styled [ Ansi.Dim; Ansi.Cyan ]

    Frame status caption content bottom footer

let public RenderLoading (source: string) (snapshot: Persistence.Snapshot) (cursor: int) (spin: int64) : string =
    let status = statusLine $"replay: {source}" $"instant {cursor + 1}/{snapshot.Count}"
    let caption =
        $"{Spinner.View spin} loading instant {cursor + 1}"
        |> centered width
        |> styled [ Ansi.Dim; Ansi.Cyan ]

    let content = []
    let bottom = $"\n{progressBar snapshot cursor}\n"
    let footer =
        "[↔] scrub   [↕] jump rounds   [home/end] start/end   [q/esc] quit"
        |> centered width
        |> styled [ Ansi.Dim; Ansi.Cyan ]

    Frame status caption content bottom footer
