/// Files at hand to take in as uploads: the files in the downloads folder,
/// where ConsoleDownloads saves the files handed over
module public ConsoleUploads

open System
open System.IO

/// The files in the downloads folder with any of the extensions, whatever
/// their case, newest first, by path
let public Uploads (extensions: string list) : Async<string list> = async {
    let downloads = DirectoryInfo(ConsoleDownloads.Folder())

    let listed (file: FileInfo) =
        extensions
        |> List.exists (fun extension -> String.Equals(file.Extension, extension, StringComparison.OrdinalIgnoreCase))

    if downloads.Exists then
        return
            downloads.GetFiles()
            |> Array.filter listed
            |> Array.sortByDescending _.LastWriteTimeUtc
            |> Array.map _.FullName
            |> List.ofArray
    else
        return []
}

/// Takes in a file, by its path, wherever it is and whatever its extension:
/// its name and bytes
let public Upload (_: string list) (path: string) : Async<(string * byte array) option> = async {
    let! bytes = File.ReadAllBytesAsync path |> Async.Await
    return Some(Path.GetFileName path, bytes)
}
