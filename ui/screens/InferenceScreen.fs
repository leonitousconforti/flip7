[<AutoOpen>]
module public InferenceScreen

open Flip7

// A count of something, as in "1 aim" or "2 aims"
let private countOf (count: int) (thing: string) : string =
    if count = 1 then $"1 {thing}" else $"{count} {thing}s"

/// How many games RenderPicks lists at once, above the stats of those picked,
/// and so how many a page key moves through
let public pickRows = 7

/// How many players RenderInference lists at once, above the detail of the one
/// chosen, and so how many a page key moves through
let public inferenceRows = 5

/// The games kept, newest first, for some to be picked to run inference on,
/// and the stats of those picked once each is read whole: how many games they
/// are and how many rounds each lasted, and for each player, the games they
/// sat at and won, the share of those they won, and per game they sat at,
/// their points, flip7s, busts and decisions to hit or stand. Some picked games
/// may still be being read, and some may not have been read at all
let public RenderPicks
    (picker: MultiSelect.Model<string>)
    (games: Games.Model)
    ((counted, stats): uint * TimelineStats.Stats)
    (reading: int)
    (unreadable: int)
    : string =
    let count = List.length picker.Select.Items
    let picked = picker.Picked
    let status =
        statusLine "inference: newest first" $"{picked.Count} of {count} picked"

    let caption =
        hint (
            if count > 0 then
                "pick the games to read how everyone plays in them"
            else
                "no games are kept yet"
        )

    let rows = picker |> MultiSelect.View width pickRows (Games.Row games)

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
        filled pickRows rows
        @ [ ""; $" {summary}" ]
        @ (table |> List.map (fun line -> $"   {line}"))

    let footer =
        if count > 0 then
            "[↕] move   [space] pick   [a] all   [enter] read them   [q/esc] quit"
        else
            "[q/esc] quit"

    Frame status caption content [] (keys footer)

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
            $"{Spinner.View spin} reading how everyone plays"
            |> centered width
            |> styled [ Ansi.Dim; Ansi.Cyan ]

    Frame status caption [] [] (keys "[q/esc] back")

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
        |> Select.Lines width inferenceRows choice
        |> filled inferenceRows

    // The most likely three of a posterior, each with its probability as a bar
    let likeliest (posterior: ('a * float) list) : string list =
        posterior
        |> List.truncate 3
        |> List.map (fun (candidate, probability) ->
            sprintf
                "     %s %s %5.1f%%"
                (padRight 38 (fit 38 (string candidate)))
                (ProbabilityBar.View 24 probability)
                (probability * 100.0)
        )

    // Three lines for each posterior, so the aims sit at the same place for
    // every player
    let threeOf = filled 3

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

    Frame status caption content bottom (keys "[↕] player   [q/esc] back")
