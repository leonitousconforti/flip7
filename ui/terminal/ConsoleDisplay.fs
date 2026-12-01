/// The terminal as a host's screen: the frames drawn on it, the keys pressed at
/// it and the clipboard it copies to
module public ConsoleDisplay

open System

/// Draws a frame over the last from the top left corner, with every one of the
/// 24 rows padded to the 80 columns so nothing of the last frame remains, in a
/// single write
let public Show (frame: string) : unit =
    let lines = frame.Split '\n'
    Console.SetCursorPosition(0, 0)

    List.init 24 (fun row -> if row < lines.Length then lines[row] else "")
    |> List.map (padRight 80)
    |> String.concat "\n"
    |> Console.Write

/// Sends every key pressed at the terminal to the callback until the returned
/// handle is disposed. Console.ReadKey cannot be cancelled, so one thread reads
/// every key the process gets, for every host the process opens
let public Listen: (Mvu.Key -> unit) -> IDisposable =
    Mvu.listenTo (fun post ->
        let thread =
            Threading.Thread(fun () ->
                while true do
                    let key = Console.ReadKey true

                    post {
                        Key = key.Key
                        KeyChar = key.KeyChar
                        Modifiers = key.Modifiers
                    }
            )

        thread.IsBackground <- true
        thread.Start()
    )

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
