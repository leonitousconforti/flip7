/// The terminal as a host's screen: the frames drawn on it and the keys
/// pressed at it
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
