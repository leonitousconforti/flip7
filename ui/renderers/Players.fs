[<AutoOpen>]
module public Players

open Flip7

/// How scared a player should be of busting.
let private bustEmoji (probabilityToBust: float) : string =
    if probabilityToBust >= 50.0 then "😵"
    elif probabilityToBust >= 45.0 then "😵‍💫"
    elif probabilityToBust >= 40.0 then "🫪"
    elif probabilityToBust >= 35.0 then "🫣"
    elif probabilityToBust >= 30.0 then "😱"
    elif probabilityToBust >= 25.0 then "😰"
    elif probabilityToBust >= 20.0 then "😬"
    elif probabilityToBust >= 15.0 then "😐"
    elif probabilityToBust >= 10.0 then "🤔"
    elif probabilityToBust >= 5.0 then "🙂"
    else "😎"

/// Compact alternative to Card.ToString for the fixed-width card boxes: the
/// full action card names are too wide and would break the box layout.
let private cardLabel (card: Card) : string =
    match card with
    | ActionCard Card.Deal3 -> "D3"
    | ActionCard Card.Freeze -> "FZ"
    | ActionCard Card.SecondChance -> "SC"
    | _ -> card.ToString()

/// Style for an Event.
let internal captionStyle (event: Event) : string list =
    match event with
    | Busted _ -> [ Ansi.BrightRed ]
    | Flip7Achieved _ -> [ Ansi.BrightMagenta ]
    | RoundEnded _ -> [ Ansi.BrightYellow ]
    | Froze _ -> [ Ansi.BrightCyan ]
    | _ -> []

let public playerRow
    (probabilityToBust: float)
    (highlighted: bool)
    (dimmed: bool)
    (annotation: string)
    (player: Player)
    : string =
    let isBusted = Hand.IsBust player.Hand
    let tentativeScore = if isBusted then 0u else Hand.Score player.Hand

    let preamble =
        sprintf
            "%s%s %s (%dpts + %dpts?, %.2f%%): "
            player.Name
            annotation
            (bustEmoji probabilityToBust)
            player.FirmScore
            tentativeScore
            probabilityToBust

    ((String.replicate 40 " ", padRight 40 preamble, String.replicate 40 " "), player.Hand)
    ||> List.fold (fun (topRow, midRow, botRow) card ->
        let c = (cardLabel card).PadRight(2).PadLeft(3)
        topRow + "┌───┐", midRow + $"│{c}│", botRow + "└───┘"
    )
    |> fun (top, mid, bot) ->
        let styles = if highlighted then [ Ansi.Inverse ] else []
        styled styles top, styled styles mid, styled styles bot
    |> fun (top, mid, bot) ->
        let styles = if dimmed then [ Ansi.Dim; Ansi.Italic ] else []
        styled styles top, styled styles mid, styled styles bot
    |> fun (top, mid, bot) -> String.concat "\n" [ top; mid; bot ]

let public playerRows (prompting: string option) (aiming: string option) (instant: Instant) : string list =
    let actor = instant.Event.Actor()

    instant.Players
    |> List.map (fun player ->
        let onlyPlayerNotBusted =
            instant.Players
            |> List.forall (fun p -> Hand.IsBust p.Hand || p.Name = player.Name)

        let probabilityToBust =
            Simulation.probabilityToBust instant.Deck instant.Discards player.Hand onlyPlayerNotBusted
            * 100.0

        let aimed = aiming = Some player.Name
        let annotation =
            if aimed then " (▸)"
            elif prompting = Some player.Name then " (▸)"
            else ""

        let highlighted =
            if aimed then true
            elif prompting = Some player.Name then true
            else prompting.IsNone && actor = Some player.Name

        let dimmed = Hand.IsBust player.Hand
        playerRow probabilityToBust highlighted dimmed annotation player
    )
