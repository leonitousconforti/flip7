module public ConsoleHost

open System

/// Where invitations made in the terminal link to: the web app as GitHub Pages
/// serves it, or the address in FLIP7_WEB, such as a web app run locally
let private address =
    match Environment.GetEnvironmentVariable "FLIP7_WEB" with
    | null
    | "" -> "https://leonitousconforti.github.io/flip7/web/"
    | address -> address

/// The terminal, drawn on and read from as ConsoleDisplay does, with its games
/// kept on disk under a directory as ConsolePersistence keeps them, the files
/// it hands over saved among the downloads as ConsoleDownloads saves them, the
/// files it takes in found there as ConsoleUploads finds them, its connections
/// to apps on other devices made as ConsolePeers makes them, and text copied as
/// ConsoleClipboard copies it
let public at (root: string) : Mvu.Host = {
    Display = {
        Show = ConsoleDisplay.Show
        Listen = ConsoleDisplay.Listen
    }
    Persistence = {
        Games = ConsolePersistence.Games root
        Read = ConsolePersistence.Read root
        Write = ConsolePersistence.Write root
        Delete = ConsolePersistence.Delete root
    }
    Files = {
        Download = ConsoleDownloads.Download
        Uploads = ConsoleUploads.Uploads
        Upload = ConsoleUploads.Upload
    }
    Multiplayer = {
        Offer = ConsolePeers.Offer
        Answer = ConsolePeers.Answer
        Address = address
    }
    Clipboard = { Copy = ConsoleClipboard.Copy }
}

/// The terminal, with its games kept under timelines in the current directory
let public host: Mvu.Host = at "timelines"
