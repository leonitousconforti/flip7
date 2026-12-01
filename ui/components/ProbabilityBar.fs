module public ProbabilityBar

open System

// A column filled an eighth at a time, from the left
let private eighths = [| ""; "▏"; "▎"; "▍"; "▌"; "▋"; "▊"; "▉" |]

/// A probability as a horizontal bar some columns long, filled from the left
/// to the nearest eighth of a column and padded with spaces to its full
/// length, so bars of the same length line up. A probability past either end
/// fills the bar to that end, and one that is not a number leaves it empty
let public View (columns: int) (probability: float) : string =
    let probability =
        if Double.IsNaN probability then
            0.0
        else
            max 0.0 (min 1.0 probability)

    let filled = int (round (probability * float (columns * 8)))
    padRight columns (String.replicate (filled / 8) "█" + eighths[filled % 8])
