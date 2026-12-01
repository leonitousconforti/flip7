[<AutoOpen>]
module public Ansi

// The styles the screens are drawn in
let public Reset = "\x1b[0m"
let public Bright = "\x1b[1m"
let public Dim = "\x1b[2m"
let public Italic = "\x1b[3m"
let public Inverse = "\x1b[7m"
let public Yellow = "\x1b[33m"
let public Cyan = "\x1b[36m"
let public BrightRed = "\x1b[91m"
let public BrightGreen = "\x1b[92m"
let public BrightYellow = "\x1b[93m"
let public BrightMagenta = "\x1b[95m"
let public BrightCyan = "\x1b[96m"

let public styled (styles: string list) (text: string) : string =
    let styleSeq = String.concat "" styles
    $"{styleSeq}{text}{Reset}"

let private ansiRegex =
    System.Text.RegularExpressions.Regex("\u001B\[[0-9;]*m", System.Text.RegularExpressions.RegexOptions.Compiled)

let private stripAnsi (text: string) : string = ansiRegex.Replace(text, "")

// Every character in the Symbols and Pictographs Extended-A block is an emoji
// two columns wide, the newest included, which Wcwidth's tables may not know
// yet
let private isPictographExtendedA (codePoint: int) =
    codePoint >= 0x1FA70 && codePoint <= 0x1FAFF

// The columns a user-perceived character takes in a terminal: an emoji joined
// from several, a letter and its accents, or a wide character each count once
let private columns (character: string) : int =
    if isPictographExtendedA (character.EnumerateRunes() |> Seq.head).Value then
        2
    else
        max 0 (Wcwidth.UnicodeCalculator.GetWidth character)

/// The columns text takes in a terminal once its ANSI codes are stripped
let public visualLength (text: string) : int =
    let characters =
        System.Globalization.StringInfo.GetTextElementEnumerator(stripAnsi text)

    let mutable width = 0
    while characters.MoveNext() do
        width <- width + columns (characters.GetTextElement())

    width

/// Pads text with spaces to a number of columns
let public padRight (width: int) (text: string) : string =
    text + String.replicate (max 0 (width - visualLength text)) " "

/// Cuts text to a number of columns, marking the cut with an ellipsis
let public fit (columns: int) (text: string) : string =
    if visualLength text <= columns then
        text
    else
        let elements = System.Globalization.StringInfo.GetTextElementEnumerator text
        let mutable kept = ""

        while elements.MoveNext() && visualLength (kept + elements.GetTextElement()) < columns do
            kept <- kept + elements.GetTextElement()

        kept + "…"

let public centered (width: int) (s: string) : string =
    let visLength = visualLength s
    if visLength >= width then
        s
    else

    let left = max 0 ((width - visLength) / 2)
    let right = max 0 (width - visLength - left)
    let paddingLeft = String.replicate left " "
    let paddingRight = String.replicate right " "
    paddingLeft + s + paddingRight
