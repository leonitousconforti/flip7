module public ConsoleHost

open System

// Console.ReadKey cannot be cancelled, so one thread reads every key the
// process gets, for every host the process opens
let private listen =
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

/// The terminal, with its games kept on disk under a directory as
/// ConsolePersistence keeps them: frames are drawn over the last from the top
/// left corner, with every one of the 24 rows padded to the 80 columns so
/// nothing of the last frame remains, in a single write
let public at (root: string) : Mvu.Host = {
    Show =
        fun frame ->
            let lines = frame.Split '\n'
            Console.SetCursorPosition(0, 0)

            List.init 24 (fun row -> if row < lines.Length then lines[row] else "")
            |> List.map (padRight 80)
            |> String.concat "\n"
            |> Console.Write
    Listen = listen
    Games = ConsolePersistence.Games root
    Read = ConsolePersistence.Read root
    Write = ConsolePersistence.Write root
    Delete = ConsolePersistence.Delete root
}

/// The terminal, with its games kept under timelines in the current directory
let public host: Mvu.Host = at "timelines"
