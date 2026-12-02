[<AutoOpen>]
module public EditorScreen

open Flip7

/// The editor's help: the keys that move its cursor, change the deck and deal
/// into the hands, and apply the edits
let public RenderEditorHelp () : string =
    let entry (keysText: string) (description: string) =
        sprintf "   %s%s" (keysText.PadRight 18) description

    let section (title: string) (annotation: string) =
        styled [ Ansi.Bright ] $" {title}" + styled [ Ansi.Dim ] $"  - {annotation}"

    [
        rule
        "edit help" |> centered width
        rule
        styled [ Ansi.Bright ] " cursor"
        entry "↑/↓" "rotate between the distributions and each player"
        entry "←/→" "move along the distributions (wraps around)"
        ""
        section "deck" "with the cursor on the distributions"
        entry "+" "move a copy of the highlighted card from discards to deck"
        entry "-" "move a copy of the highlighted card from deck to discards"
        ""
        section "hands" "with the cursor on a player"
        entry "0-9" "value card 0-9, dealt from the deck"
        entry "x  e  t" "value card 10, 11, 12"
        entry "shift+2/4/6/8" "modifier card +2, +4, +6, +8"
        entry "shift+1  shift+x" "modifier card x2, +10"
        entry "s  d  f" "action card SecondChance, Deal3, Freeze"
        entry "backspace" "return the player's most recent card to the deck"
        ""
        styled [ Ansi.Bright ] " program"
        entry "enter or esc" "apply the edits and return to the game"
        ""
        ""
        keys "[any key] back to the editor"
    ]
    |> String.concat "\n"

/// The editor: the deck's stats and distributions over every player's row, in
/// the order they sit, with the row or the card the cursor is on highlighted,
/// then the keys, or who cannot stay busted while still in the round
let public RenderEditor (editor: Editor.Model) : string =
    let cursorCard =
        match editor.Cursor with
        | Choice1Of2 card -> Some card
        | Choice2Of2 _ -> None

    let pdf = editor.Deck |> Deck.pdf
    let cdf = editor.Deck |> Deck.cdf
    let gap = String.replicate 4 " "

    let pdf3 = pdf |> Map.toList |> Sparkline.View 3 cursorCard
    let cdf3 = cdf |> Map.toList |> Sparkline.View 3 cursorCard

    let ec = (sprintf "ec:     %s" (Deck.ec editor.Deck |> string)).PadRight 20
    let ev = (sprintf "ev:     %.2f" (Deck.ev editor.Deck)).PadRight 20
    let var = (sprintf "var:    %.2f" (Deck.var editor.Deck)).PadRight 20
    let std = (sprintf "std:    %.2f" (Deck.std editor.Deck)).PadRight 20

    let pdfTitle =
        match editor.Cursor with
        | Choice1Of2 card -> sprintf "p(%s)=%.2f%%" (string card) (Map.find card pdf * 100.0)
        | _ -> "pdf"
        |> centered (pdf |> Map.keys |> Seq.length)

    let cdfTitle =
        match editor.Cursor with
        | Choice1Of2 card -> sprintf "P(%s)=%.2f%%" (string card) (Map.find card cdf * 100.0)
        | _ -> "cdf"
        |> centered (cdf |> Map.keys |> Seq.length)

    // The deck's stats and distributions take four lines above the players,
    // which leaves one line below them before the keys
    let stats = [
        ec + pdf3[0] + gap + cdf3[0]
        ev + pdf3[1] + gap + cdf3[1]
        var + pdf3[2] + gap + cdf3[2]
        std + pdfTitle + gap + cdfTitle
    ]

    let renderPlayer (isFinished: bool) (player: Player) =
        let probabilityToBust =
            Simulation.probabilityToBust editor.Deck editor.Discards player.Hand false
            * 100.0

        Players.Row
            probabilityToBust
            (editor.Cursor = Choice2Of2 player.Name)
            (isFinished || Hand.IsBust player.Hand)
            (if isFinished then " (done)" else "")
            player

    let finishedNames = editor.Finished |> List.map (fun player -> player.Name)
    let content =
        editor.Active @ editor.Finished
        |> Editor.Seated editor.Seating
        |> List.collect (fun player -> renderPlayer (finishedNames |> List.contains player.Name) player)

    let footer =
        match
            editor.Active
            |> List.filter (fun player -> Hand.IsBust player.Hand)
            |> List.map (fun player -> player.Name)
        with
        | busted when not (List.isEmpty busted) ->
            $"""{busted |> String.concat ", "} cannot stay busted while still in the round"""
            |> centered width
            |> styled [ Ansi.BrightRed ]
        | _ -> keys "[↕↔] cursor  [+/-] deck  [cards] deal  [bksp] undo  [?] help  [enter] resume"

    [ rule ] @ stats @ [ rule ] @ filled contentRows content @ [ rule; ""; footer ]
    |> String.concat "\n"
