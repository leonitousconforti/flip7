module public ConsoleHost

open System
open System.IO

open Flip7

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

/// The terminal, with its games kept on disk under a directory, each in a
/// directory of its own named for the game: frames are drawn over the last from
/// the top left corner, with every one of the 24 rows padded to the 80 columns
/// so nothing of the last frame remains, in a single write
let public at (root: string) : Mvu.Host = {
    Show =
        fun frame ->
            let lines = frame.Split '\n'
            Console.SetCursorPosition(0, 0)

            List.init 24 (fun row -> if row < lines.Length then lines[row] else "")
            |> List.map (padRight 80)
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
    // A game's directory is named for when it started, so in order of their
    // names the games are in the order they were played, which the directory
    // listing need not be. A directory whose name starts with a dot is not a
    // game's, as a game's being deleted is not
    Games = async {
        if Directory.Exists root then
            return
                Directory.GetDirectories root
                |> Array.map Path.GetFileName
                |> Array.filter (fun name -> not (name.StartsWith '.'))
                |> Array.sort
                |> List.ofArray
        else
            return []
    }
    Exists = fun game index -> async { return Directory.Exists(Path.Join(root, game, string index)) }
    Read = fun game index -> Persistence.ReadInstantAsync(Path.Join(root, game, string index))
    Keep = fun game index timeline -> Persistence.WriteTimelineLazyFrom (Path.Join(root, game)) index timeline
    // A game is moved out of the listing in one step and then deleted, so it is
    // never listed half deleted
    Delete =
        fun game -> async {
            let directory = Path.Join(root, game)

            if Directory.Exists directory then
                let deleting = Path.Join(root, $".deleting-{Guid.NewGuid():N}")
                Directory.Move(directory, deleting)
                Directory.Delete(deleting, true)
        }
}

/// The terminal, with its games kept under timelines in the current directory
let public host: Mvu.Host = at "timelines"
