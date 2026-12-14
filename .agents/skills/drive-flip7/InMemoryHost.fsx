// A host in memory to run flip7's views on in dotnet fsi, with nothing between
// them and the script: it keeps every frame drawn, takes the keys the script
// presses, and keeps games, downloads and uploads in dictionaries. It suits
// checks that need the library beside the views, and diffs of the exact frames,
// styles and all, that two builds draw.
//
// It references the terminal app's Debug build in its own checkout, so build
// that first (dotnet build ui/terminal), then load it from a script:
//
//     #load "<checkout>/.agents/skills/drive-flip7/InMemoryHost.fsx"
//     open InMemoryHost
//
// When this stops compiling, Mvu.Host has changed shape: update Memory.Host to
// match ui/shared/Mvu.fs, in the same change. When the #r paths below find no
// build, the framework ui/terminal targets has changed: update them to match

#r "../../../ui/terminal/bin/Debug/net11.0/FSharp.Control.AsyncSeq.dll"
#r "../../../ui/terminal/bin/Debug/net11.0/Wcwidth.dll"
#r "../../../ui/terminal/bin/Debug/net11.0/Flip7.dll"
#r "../../../ui/terminal/bin/Debug/net11.0/Flip7.UI.dll"

open System
open System.Collections.Concurrent
open System.IO
open System.Text.RegularExpressions
open System.Threading

open Flip7

// The keys pressed by name, as the terminal and the page report them
let private named =
    Map [
        "Enter", (ConsoleKey.Enter, '\r')
        "Escape", (ConsoleKey.Escape, '\027')
        "Backspace", (ConsoleKey.Backspace, '\b')
        "Space", (ConsoleKey.Spacebar, ' ')
        "ArrowUp", (ConsoleKey.UpArrow, '\000')
        "ArrowDown", (ConsoleKey.DownArrow, '\000')
        "ArrowRight", (ConsoleKey.RightArrow, '\000')
        "ArrowLeft", (ConsoleKey.LeftArrow, '\000')
        "Home", (ConsoleKey.Home, '\000')
        "End", (ConsoleKey.End, '\000')
        "PageUp", (ConsoleKey.PageUp, '\000')
        "PageDown", (ConsoleKey.PageDown, '\000')
    ]

/// A key pressed by name, as drive.ts names keys, or a character, as the
/// terminal reports it (see ui/web/terminal.ts, which reports keys the same way)
let keyOf (key: string) : Mvu.Key =
    match Map.tryFind key named with
    | Some(consoleKey, character) -> {
        Key = consoleKey
        KeyChar = character
        Modifiers = ConsoleModifiers.None
      }
    | None when key.Length = 1 ->
        let character = key[0]

        let consoleKey, modifiers =
            if Char.IsAsciiLetterLower character then
                enum<ConsoleKey>(int character - 32), ConsoleModifiers.None
            elif Char.IsAsciiLetterUpper character then
                enum<ConsoleKey>(int character), ConsoleModifiers.Shift
            elif Char.IsAsciiDigit character then
                enum<ConsoleKey>(int character), ConsoleModifiers.None
            else
                match character with
                | ' ' -> ConsoleKey.Spacebar, ConsoleModifiers.None
                | '+' -> ConsoleKey.Add, ConsoleModifiers.None
                | '-' -> ConsoleKey.Subtract, ConsoleModifiers.None
                | '*' -> ConsoleKey.Multiply, ConsoleModifiers.None
                | '/' -> ConsoleKey.Divide, ConsoleModifiers.None
                | ',' -> ConsoleKey.OemComma, ConsoleModifiers.None
                | '.' -> ConsoleKey.OemPeriod, ConsoleModifiers.None
                | _ -> enum 0, ConsoleModifiers.None

        {
            Key = consoleKey
            KeyChar = character
            Modifiers = modifiers
        }
    | None ->
        let names = named |> Map.keys |> String.concat ", "
        invalidArg (nameof key) $"No key named {key}: press one of {names}, or a character"

/// A frame as plain text, as drive.ts prints screens: no styles, and no
/// trailing spaces or blank rows
let plain (frame: string) : string =
    let rows =
        Regex.Replace(frame, "\x1b\\[[0-9;?]*[ -/]*[@-~]", "").Split '\n'
        |> Array.truncate 24
        |> Array.map _.TrimEnd()

    let last = rows |> Array.tryFindIndexBack (fun row -> row <> "")
    rows[.. defaultArg last -1] |> String.concat "\n"

// Whether a frame shows a spinner, by every glyph a spinner turns through
let private spinning =
    let glyphs = List.init 64 (int64 >> Spinner.View) |> List.distinct
    fun (frame: string) -> glyphs |> List.exists frame.Contains

/// A host in memory: its Host draws into Frames, takes the keys Press and Type
/// press, keeps games in Games, hands downloads over into Downloads and lists
/// and takes in the files put in Uploads
type Memory() =
    let frames = ResizeArray<string>()
    let mutable listener: Mvu.Key -> unit = ignore

    let games =
        ConcurrentDictionary<string, ConcurrentDictionary<struct (int * string), string>>()

    let downloads = ConcurrentDictionary<string, byte array>()
    let uploads = ConcurrentDictionary<string, byte array>()

    let host: Mvu.Host = {
        Display = {
            Show = fun frame -> lock frames (fun () -> frames.Add frame)
            Listen =
                fun post ->
                    listener <- post

                    {
                        new IDisposable with
                            member _.Dispose() = listener <- ignore
                    }
        }
        Persistence = {
            Games = async { return games.Keys |> Seq.sort |> List.ofSeq }
            Read =
                fun game index file -> async {
                    match games.TryGetValue game with
                    | true, files ->
                        match files.TryGetValue(struct (index, file.Name)) with
                        | true, text -> return Some text
                        | _ -> return None
                    | _ -> return raise (DirectoryNotFoundException $"No game named {game} is kept")
                }
            Write =
                fun game index file text -> async {
                    games.GetOrAdd(game, fun _ -> ConcurrentDictionary())[struct (index, file.Name)] <- text
                }
            Delete = fun game -> async { games.TryRemove game |> ignore }
        }
        Files = {
            Download =
                fun name bytes -> async {
                    downloads[name] <- bytes
                    return name
                }
            Uploads =
                fun extensions -> async {
                    return
                        uploads.Keys
                        |> Seq.filter (fun name -> extensions |> List.exists name.EndsWith)
                        |> Seq.sort
                        |> List.ofSeq
                }
            Upload =
                fun _ name -> async {
                    match uploads.TryGetValue name with
                    | true, bytes -> return Some(name, bytes)
                    | _ -> return None
                }
        }
    }

    /// The host to run views on
    member _.Host: Mvu.Host = host

    /// Every frame drawn so far, in order
    member _.Frames: string list = lock frames (fun () -> List.ofSeq frames)

    /// The frame drawn last, or nothing before the first
    member _.Frame: string =
        lock frames (fun () -> if frames.Count = 0 then "" else frames[frames.Count - 1])

    /// Every file of every game kept, by game, then by its instant's index and
    /// its name
    member _.Games = games

    /// The files handed over as downloads, by name
    member _.Downloads = downloads

    /// The files at hand to take in as uploads, by name
    member _.Uploads = uploads

    /// Keeps the games kept under a timelines directory, as the terminal app
    /// keeps them: a directory per game, holding one per instant's index
    member _.Load(timelines: string) : unit =
        for file in Directory.GetFiles(timelines, "*", SearchOption.AllDirectories) do
            match Path.GetRelativePath(timelines, file).Split Path.DirectorySeparatorChar with
            | [| game; index; name |] when not (game.StartsWith '.' || name.EndsWith ".staging") ->
                games.GetOrAdd(game, fun _ -> ConcurrentDictionary())[struct (int index, name)] <- File.ReadAllText file
            | _ -> ()

    /// Presses a key, by name or as a character (see keyOf)
    member _.Press(key: string) : unit = listener (keyOf key)

    /// Presses each character of some text
    member this.Type(text: string) : unit =
        for character in text do
            this.Press(string character)

    /// The frame drawn last once one has been drawn, nothing has been drawn
    /// for 400 milliseconds and no spinner shows: what a view shows once it is
    /// done with the keys pressed so far
    member this.Settle(?seconds: float) : string =
        let seconds = defaultArg seconds 60.0
        let deadline = DateTime.Now.AddSeconds seconds
        let count () = lock frames (fun () -> frames.Count)
        let mutable drawn = count ()
        let mutable since = DateTime.Now
        let mutable settled = None

        while settled.IsNone do
            Thread.Sleep 50

            if count () <> drawn then
                drawn <- count ()
                since <- DateTime.Now
            elif
                (DateTime.Now - since).TotalMilliseconds >= 400
                && drawn > 0
                && not (spinning this.Frame)
            then
                settled <- Some this.Frame

            if settled.IsNone && DateTime.Now > deadline then
                if drawn = 0 then
                    failwith $"Nothing drawn within {seconds} s"
                else
                    failwith $"Still drawing after {seconds} s. The frame:\n{plain this.Frame}"

        settled.Value

    /// The frame drawn last once it shows some text
    member this.Until(text: string, ?seconds: float) : string =
        let deadline = DateTime.Now.AddSeconds(defaultArg seconds 60.0)

        while not ((plain this.Frame).Contains text) do
            if DateTime.Now > deadline then
                failwith $"No \"{text}\" within {defaultArg seconds 60.0} s. The frame:\n{plain this.Frame}"

            Thread.Sleep 50

        this.Frame
