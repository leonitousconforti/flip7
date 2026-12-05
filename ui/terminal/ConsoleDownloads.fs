/// Files handed over as downloads, saved as a browser saves them: into the
/// downloads folder, which on Linux is the one XDG_DOWNLOAD_DIR names
module public ConsoleDownloads

open System
open System.IO
open System.Text.RegularExpressions

let private home () =
    Environment.GetFolderPath Environment.SpecialFolder.UserProfile

// The path an environment variable holds, when it is absolute, as XDG has a
// relative one ignored
let private absolute (variable: string) : string option =
    Environment.GetEnvironmentVariable variable
    |> Option.ofObj
    |> Option.filter Path.IsPathFullyQualified

// A path as a shell reads it between double quotes, where a backslash escapes
// $, `, " and \
let private unquoted (path: string) : string =
    Regex.Replace(path, """\\([$`"\\])""", "$1")

// The folder a line of user-dirs.dirs names for downloads, as
// xdg-user-dirs-update writes it: XDG_DOWNLOAD_DIR="$HOME/Downloads", or an
// absolute path, quoted for a shell
let private assigned (home: string) (line: string) : string option =
    let assignment = Regex.Match(line, """^\s*XDG_DOWNLOAD_DIR\s*=\s*"(.*)"\s*$""")
    let quoted = assignment.Groups[1].Value

    if not assignment.Success then
        None
    elif quoted = "$HOME" || quoted.StartsWith("$HOME/", StringComparison.Ordinal) then
        Some(Path.Join(home, unquoted quoted[5..]))
    else
        Some(unquoted quoted) |> Option.filter Path.IsPathFullyQualified

// The folder XDG_DOWNLOAD_DIR names: in the environment, or else in
// user-dirs.dirs, where the last line naming it counts, as when a shell sources
// the file
let private xdgDownloadDir (home: string) : string option =
    let config =
        absolute "XDG_CONFIG_HOME" |> Option.defaultValue (Path.Join(home, ".config"))
    let userDirs = Path.Join(config, "user-dirs.dirs")

    match absolute "XDG_DOWNLOAD_DIR" with
    | Some folder -> Some folder
    | None when File.Exists userDirs -> File.ReadLines userDirs |> Seq.choose (assigned home) |> Seq.tryLast
    | None -> None

/// The downloads folder: on Linux, the one XDG_DOWNLOAD_DIR names, and
/// otherwise the Downloads folder in the home directory
let public Folder () : string =
    let home = home ()
    let downloads = Path.Join(home, "Downloads")

    if OperatingSystem.IsLinux() then
        xdgDownloadDir home |> Option.defaultValue downloads
    else
        downloads

/// Saves a file into the downloads folder, making the folder when there is
/// none, under its name, or once that is taken, under it with a number added as
/// a browser adds one: name (1).zip, then name (2).zip. Answers the path it was
/// saved to, from the home directory when it is in it
let public Download (name: string) (bytes: byte array) : Async<string> = async {
    let stem = Path.GetFileNameWithoutExtension name
    let extension = Path.GetExtension name

    let downloads = Directory.CreateDirectory(Folder())

    let saved =
        Seq.initInfinite (fun copy -> if copy = 0 then name else $"{stem} ({copy}){extension}")
        |> Seq.find (fun name -> not (File.Exists(Path.Join(downloads.FullName, name))))

    let path = Path.Join(downloads.FullName, saved)

    // Made new, so that a file saved under the name meanwhile is never written
    // over
    use file = new FileStream(path, FileMode.CreateNew)
    do! file.WriteAsync(bytes, 0, bytes.Length) |> Async.Await

    return
        match Path.GetRelativePath(home (), path) with
        | outside when outside.StartsWith($"..{Path.DirectorySeparatorChar}", StringComparison.Ordinal) -> path
        | inside -> Path.Join("~", inside)
}
