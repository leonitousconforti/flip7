[<AutoOpen>]
module public SeatingScreen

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
    // A problem on one line sits where the line saying the table is ready does
    let bottom =
        match problem with
        | Some problem ->
            match
                wrapped problem
                |> List.map (fun line -> styled [ Ansi.BrightYellow ] $" {line}")
            with
            | [ line ] -> [ ""; line ]
            | lines -> lines
        | None -> [ ""; hint "ready: [enter] to begin" ]

    // The lines of a seat can repeat, so they are shown by where the focus is
    // rather than kept in a select
    let content = lines |> Select.Lines width contentRows focus
    Frame (statusLine left right) (hint caption) content bottom (keys footer)
