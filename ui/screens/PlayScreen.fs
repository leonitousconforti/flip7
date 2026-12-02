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
    let caption = eventCaption instant.Event
    Frame status caption (Players.View prompting aiming instant) [] footer
