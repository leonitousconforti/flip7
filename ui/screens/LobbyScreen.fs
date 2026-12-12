[<AutoOpen>]
module public LobbyScreen

/// Text broken into lines of at most a number of columns, anywhere, for codes,
/// which have no spaces to break at
let public Chunks (columns: int) (text: string) : string list = [
    for start in 0..columns .. text.Length - 1 -> text.Substring(start, min columns (text.Length - start))
]

/// A field's label and what has been typed into it, with the cursor after it.
/// The end of what was typed stays in view, the start cut off before it
let public Field (label: string) (typed: string) : string =
    let room = width - visualLength label - 4

    let shown =
        if typed.Length > room then
            "…" + typed.Substring(typed.Length - room + 1)
        else
            typed

    $"  {label}{shown}" + styled [ Ansi.Inverse ] " "

/// A screen of the lobby, where the players at a table connect before the game
/// starts: the two ends of the status line, a caption, the lines it shows, a
/// notice under them, such as what was wrong with the code pasted, and its
/// keys
let public RenderLobby
    (left: string)
    (right: string)
    (caption: string)
    (lines: string list)
    (notice: string option)
    (footer: string)
    : string =
    let bottom =
        match notice with
        | Some notice -> [ ""; notice |> fit (width - 2) |> centered width |> styled [ Ansi.Yellow ] ]
        | None -> []

    Frame (statusLine left right) (hint (fit (width - 2) caption)) lines bottom (keys footer)
