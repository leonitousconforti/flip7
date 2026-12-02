module public Sparkline

// A cell filled an eighth at a time, from the bottom
let private eighths = [| "▁"; "▂"; "▃"; "▄"; "▅"; "▆"; "▇"; "█" |]

/// A series as columns of bars some rows tall, each scaled to the tallest,
/// which fills the rows, and the cursor's bar highlighted. A bar above zero
/// shows at least an eighth of a cell
let public View (rows: int) (cursor: 'a option) (series: ('a * float) list) : string list =
    let tallest = series |> List.map snd |> List.max

    let cell (value: float) (row: int) =
        let filled = value / tallest * float rows - float row

        if filled >= 1.0 then "█"
        elif filled > 0.0 then eighths[min 7 (int (filled * 8.0))]
        else " "

    [ rows - 1 .. -1 .. 0 ]
    |> List.map (fun row ->
        series
        |> List.map (fun (label, value) ->
            if cursor = Some label then
                styled [ Ansi.BrightGreen ] (cell value row)
            else
                cell value row
        )
        |> String.concat ""
    )
