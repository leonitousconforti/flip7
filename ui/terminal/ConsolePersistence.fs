/// Games kept on disk under a root directory: each game in a directory of its
/// own named for the game, each of its instants in a directory named for its
/// index, and each file of an instant named as Persistence.File names it
module public ConsolePersistence

open System
open System.IO

open Flip7

/// The names of the games kept under a root, in the order they were played
let public Games (root: string) : Async<string list> = async {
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

/// Reads a file of the instant at an index of a game kept under a root, or
/// None when there is none
let public Read (root: string) (game: string) (index: int) (file: Persistence.File) : Async<string option> = async {
    // The read is a task, whose await raises the file's absence as it is
    // rather than wrapped in an AggregateException
    return!
        task {
            try
                let! text = File.ReadAllTextAsync(Path.Join(root, game, string index, file.Name))
                return Some text
            with
            | :? FileNotFoundException
            | :? DirectoryNotFoundException -> return None
        }
        |> Async.AwaitTask
}

/// Writes a file of the instant at an index of a game kept under a root, in
/// place of what it held. The text is staged beside the file and renamed into
/// place, so a read finds all of it or none of it
let public Write (root: string) (game: string) (index: int) (file: Persistence.File) (text: string) : Async<unit> =
    async {
        let instant = Directory.CreateDirectory(Path.Join(root, game, string index))
        let path = Path.Join(instant.FullName, file.Name)
        let staged = path + ".staging"

        do! File.WriteAllTextAsync(staged, text) |> Async.AwaitTask
        File.Move(staged, path, true)
    }

/// Deletes a game kept under a root. Its directory is renamed out of the
/// listing before it is deleted, so a failed delete never lists half a game
let public Delete (root: string) (game: string) : Async<unit> = async {
    let directory = Path.Join(root, game)

    if Directory.Exists directory then
        let deleting = Path.Join(root, $".deleting-{Guid.NewGuid():N}")
        Directory.Move(directory, deleting)
        Directory.Delete(deleting, true)
}
