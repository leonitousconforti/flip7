[<AutoOpen>]
module public BenchmarkScreen

open System.Text.RegularExpressions

open Flip7

/// The strategy files at hand, for one to be picked to benchmark, or None while
/// they are still being looked for
let public RenderStrategies (picker: Select.Model<string> option) : string =
    let count =
        picker
        |> Option.map (fun picker -> picker.Items.Length)
        |> Option.defaultValue 0

    let status =
        statusLine
            "benchmark: pick a strategy"
            (match picker with
             | Some picker when count > 0 -> $"file {Select.Index picker + 1}/{count}"
             | _ -> "")

    let caption =
        hint (
            match picker with
            | None -> "looking for strategy files"
            | Some _ when count = 0 -> "no strategy files are at hand, such as an F# script saved in your downloads"
            | Some _ -> "an F# script that defines hitOrStand, and target to aim its cards"
        )

    let rows =
        picker
        |> Option.map (Select.View width contentRows System.IO.Path.GetFileName)
        |> Option.defaultValue []

    let footer =
        if count > 0 then
            "[↕] pick   [enter] benchmark   [q/esc] back"
        else
            "[q/esc] back"

    Frame status caption rows [] (keys footer)

/// A strategy file being read or compiled, by the name it goes by
let public RenderCompiling (name: string) (spin: int64) : string =
    let caption =
        $"{Spinner.View spin} compiling"
        |> centered width
        |> styled [ Ansi.Dim; Ansi.Cyan ]

    Frame (statusLine $"benchmark: {name}" "") caption [] [] (keys "[q/esc] back")

/// What the compiler said is wrong with a strategy file, by the name it goes by
let public RenderFailed (name: string) (said: string list) : string =
    let caption = "it does not compile" |> centered width |> styled [ Ansi.BrightRed ]

    // The compiler writes some of what it says over several indented lines, so
    // each thing it says is flowed into one paragraph of its own
    let lines =
        said
        |> List.map (fun said -> Regex.Replace(said.Trim(), @"\s*\n\s*", " "))
        |> List.mapi (fun index said -> [
            if index > 0 then
                ""
            yield! wrapped said |> List.map (fun line -> $" {line}")
        ])
        |> List.concat

    Frame (statusLine $"benchmark: {name}" "") caption lines [] (keys "[q/esc] back")

// A share of games as a percentage, to a tenth
let private percent (share: float) : string = $"%.1f{share * 100.0}%%"

// Text right aligned in a column some characters wide
let private padLeft (columns: int) (text: string) : string =
    String.replicate (max 0 (columns - visualLength text)) " " + text

/// How a strategy file did at each table so far, against the reference playing
/// the same deals from the same seats: each table's name, how many sit at it,
/// and the games the file and the reference played there, as TimelineStats
/// averages them, shown as both win rates and the edge between them, then how
/// the seat played a game each way; then how many deals were played of how
/// many, the seed they were dealt from, and how many the file threw on, with
/// the first of them
let public RenderBenchmark
    (name: string)
    (reference: string)
    (tables: (string * int * (uint * TimelineStats.Stats) * (uint * TimelineStats.Stats)) list)
    (played: int)
    (total: int)
    (seed: int)
    (threw: (int * string) option)
    : string =
    let status =
        statusLine
            $"benchmark: {name}"
            (if played < total then
                 $"{played} of {total} deals"
             else
                 $"{total} deals, done")

    let caption =
        hint (fit width $"each deal played twice from one seed: by the file, and by {reference}")

    let header =
        " "
        + padRight 26 "table"
        + padLeft 6 "par"
        + padLeft 9 "file"
        + padLeft 9 "MEV"
        + padLeft 15 "edge"
        |> styled [ Ansi.Dim ]

    let row (table: string, seats: int, measured, referenced) =
        let par = percent (1.0 / float seats)
        let table = padRight 26 (fit 25 table)

        match TimelineStats.WinRate measured Benchmark.Seat, TimelineStats.WinRate referenced Benchmark.Seat with
        | Some(file, fileError), Some(reference, referenceError) ->
            // The edge between the two rates, whose errors add as those of
            // rates measured apart do
            let edge = file - reference
            let error = sqrt (fileError * fileError + referenceError * referenceError)

            // Marked once it stands three standard errors from even, since the
            // table is looked at again and again as it fills and two would
            // fire on noise far too often
            let settled =
                if edge > 3.0 * error then styled [ Ansi.BrightGreen ] " ▲"
                elif edge < -3.0 * error then styled [ Ansi.BrightRed ] " ▼"
                else ""

            let edge = $"%+.1f{edge * 100.0} ±%.1f{error * 100.0}"
            $" {table}{padLeft 6 par}{padLeft 9 (percent file)}{padLeft 9 (percent reference)}{padLeft 15 edge}{settled}"
        | _ -> $" {table}{padLeft 6 par}"

    // What the seat did a game: the counts the inference screen shows of a
    // player
    let playedHeader =
        " "
        + padRight 26 "per game, file / MEV"
        + padLeft 13 "points"
        + padLeft 13 "flip7s"
        + padLeft 13 "busts"
        + padLeft 13 "decisions"
        |> styled [ Ansi.Dim ]

    let played (table: string, _: int, (games, measured), (_, referenced)) =
        let table = padRight 26 (fit 25 table)

        if games = 0u then
            $" {table}"
        else
            // The seat's count a game, by the file and then by the reference
            let pair (format: float -> string) (count: TimelineStats.Stats -> Map<uint, Map<string, float>>) =
                let perGame (stats: TimelineStats.Stats) =
                    format (TimelineStats.Total (count stats) Benchmark.Seat)

                padLeft 13 $"{perGame measured} / {perGame referenced}"

            let points = pair (sprintf "%.0f") (fun stats -> stats.Points)
            let flip7s = pair (sprintf "%.2f") (fun stats -> stats.Flip7s)
            let busts = pair (sprintf "%.2f") (fun stats -> stats.Busts)
            let decisions = pair (sprintf "%.1f") (fun stats -> stats.Decisions)
            $" {table}{points}{flip7s}{busts}{decisions}"

    let lines = [
        header
        yield! tables |> List.map row
        ""
        playedHeader
        yield! tables |> List.map played
    ]

    let bottom = [
        match threw with
        | Some(count, first) ->
            yield!
                wrapped $"it threw on {count} deals, the first: {first}"
                |> List.truncate 2
                |> List.map (fun line -> styled [ Ansi.BrightYellow ] $" {line}")
        | None -> yield hint "▲ ▼ an edge three standard errors from even"
        yield hint $"dealt from seed {seed}"
    ]

    Frame status caption lines bottom (keys "[q/esc] back")
