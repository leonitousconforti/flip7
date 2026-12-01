[<AutoOpen>]
module public GameRows

// A row of a list of games: its name, padded to the widest, then who sat at it
// once its first instant is read
let internal gameRow (nameWidth: int) (seats: Map<string, Result<string list, string>>) (game: string) : string =
    let seated =
        match Map.tryFind game seats with
        | Some(Ok names) -> String.concat ", " names
        | Some(Error _) -> "who sat here could not be read"
        | None -> ""

    $"{padRight nameWidth game}   {seated}"

let internal nameWidthOf (games: string list) : int =
    games |> List.map visualLength |> List.fold max 0
