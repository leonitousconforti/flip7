/// The clipboard the terminal copies to: the terminal's own, by OSC 52, and the
/// system's, by its clipboard tool
module public ConsoleClipboard

open System

/// Asks the terminal to put text on the clipboard with OSC 52, which most
/// terminals honor, over ssh too, and hands it to the system's own clipboard
/// tool where there is one, for the terminals that ignore OSC 52, such as
/// macOS's. Says whether a clipboard tool took it, since a terminal never says
/// whether it honored OSC 52
let public Copy (text: string) : Async<bool> = async {
    Console.Write $"\x1b]52;c;{Convert.ToBase64String(Text.Encoding.UTF8.GetBytes text)}\x07"

    let tools =
        if OperatingSystem.IsMacOS() then
            [ "pbcopy", "" ]
        elif OperatingSystem.IsWindows() then
            [ "clip", "" ]
        else
            [
                "wl-copy", ""
                "xclip", "-selection clipboard"
                "xsel", "--clipboard --input"
            ]

    let tryTool (tool: string, arguments: string) : Async<bool> = async {
        try
            use proc =
                Diagnostics.Process.Start(
                    Diagnostics.ProcessStartInfo(
                        tool,
                        arguments,
                        RedirectStandardInput = true,
                        RedirectStandardOutput = true,
                        RedirectStandardError = true,
                        UseShellExecute = false
                    )
                )

            do! proc.StandardInput.WriteAsync text |> Async.Await
            proc.StandardInput.Close()
            do! proc.WaitForExitAsync() |> Async.Await
            return proc.ExitCode = 0
        with _ ->
            return false
    }

    let rec firstThatTakes (tools: (string * string) list) : Async<bool> = async {
        match tools with
        | [] -> return false
        | tool :: rest ->
            match! tryTool tool with
            | true -> return true
            | false -> return! firstThatTakes rest
    }

    return! firstThatTakes tools
}
