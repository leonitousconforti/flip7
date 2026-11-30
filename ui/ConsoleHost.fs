module public ConsoleHost

open System

let mutable private listener: Mvu.Key -> unit = ignore

// Console.ReadKey cannot be cancelled, so one thread reads every key the
// process gets and hands each to whichever program is listening
let private pump =
    lazy
        let thread =
            Threading.Thread(fun () ->
                while true do
                    let key = Console.ReadKey true

                    listener {
                        Key = key.Key
                        KeyChar = key.KeyChar
                        Modifiers = key.Modifiers
                    }
            )

        thread.IsBackground <- true
        thread.Start()

/// The terminal: frames are drawn over the last from the top left corner, with
/// every one of the 24 rows padded to the 80 columns so nothing of the last
/// frame remains, in a single write
let public host: Mvu.Host = {
    Show =
        fun frame ->
            let lines = frame.Split '\n'
            Console.SetCursorPosition(0, 0)

            List.init 24 (fun row -> if row < lines.Length then lines[row] else "")
            |> List.map (fun line -> line + String.replicate (max 0 (80 - visualLength line)) " ")
            |> String.concat "\n"
            |> Console.Write
    Listen =
        fun post ->
            listener <- post
            pump.Force()

            {
                new IDisposable with
                    member _.Dispose() = listener <- ignore
            }
}
