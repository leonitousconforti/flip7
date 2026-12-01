[<AutoOpen>]
module public ReplayListScreen

/// The games kept, newest first, each with who was seated at it once its first
/// instant is read, for one to be picked to replay
let public RenderGames (games: Select.Model<string>) (seats: Map<string, Result<string list, string>>) : string =
    let count = List.length games.Items
    let status =
        statusLine
            "replay: newest first"
            (if count > 0 then
                 $"game {Select.Index games + 1}/{count}"
             else
                 "")

    let caption =
        hint (
            if count > 0 then
                "pick a game to replay"
            else
                "no games are kept yet"
        )

    let rows =
        games |> Select.View width contentRows (gameRow (nameWidthOf games.Items) seats)

    let footer =
        if count > 0 then
            "[↕] pick   [home/end] newest/oldest   [enter] replay   [q/esc] back"
        else
            "[q/esc] back"

    Frame status caption (filled rows) "\n\n" (keys footer)
