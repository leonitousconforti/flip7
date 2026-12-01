[<AutoOpen>]
module public MenuScreen

/// The menu: what can be done, each with what it does, and what the last game
/// said once it was over, if anything
let public RenderMenu (options: (string * string) list) (choice: int) (notice: string list) : string =
    let status = statusLine "flip7" "first to 200pts wins"
    let caption = hint "what would you like to do?"
    let labelWidth = options |> List.map (fst >> visualLength) |> List.fold max 0

    let rows =
        options
        |> List.map (fun (label, description) -> $"{padRight labelWidth label}   {description}")
        |> Select.Lines width options.Length choice

    let notice = notice |> List.collect wrapped |> List.map (fun line -> $" {line}")
    let content = rows @ [ "" ] @ notice

    Frame status caption (filled content) "\n\n" (keys "[↕] pick   [enter] go   [q/esc] quit")
