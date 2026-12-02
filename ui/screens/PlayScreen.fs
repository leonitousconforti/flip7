[<AutoOpen>]
module public PlayScreen

open Flip7

let public RenderPlay
    (round: int)
    (instant: Instant)
    (prompting: string option)
    (aiming: string option)
    (footer: string)
    : string =
    let status = statusLine "play: first to 200pts wins" $"round {round}"
    let captionStyle = captionStyle instant.Event
    let caption = string instant.Event |> centered width |> styled captionStyle
    Frame status caption (playerRows prompting aiming instant) [] footer
