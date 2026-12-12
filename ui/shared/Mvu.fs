module public Mvu

open System
open System.Threading.Tasks

open Flip7

/// How often the heartbeat fires: the render cadence, and the tempo every
/// polling behavior is measured in.
let public pollMilliseconds = 30

/// A key press, as the console reports one
[<Struct>]
type public Key = {
    Key: ConsoleKey
    KeyChar: char
    Modifiers: ConsoleModifiers
}

/// The screen a host draws on and the keys it reads
type public HostDisplay = {
    /// Draws a frame: up to 24 lines of ANSI styled text, 80 columns each
    Show: string -> unit
    /// Sends every key press to the callback until the returned handle is
    /// disposed
    Listen: (Key -> unit) -> IDisposable
}

/// Where a host keeps the games played, each under a name of its own
type public HostPersistence = {
    /// The names of the games kept, in the order they were played
    Games: Async<string list>
    /// Reads a file of the instant at an index of a game, or None when it is
    /// not kept. A read finds all of what was written last or none of it, and
    /// a game that is not kept at all is an error
    Read: string -> int -> Persistence.InstantFileReader
    /// Keeps a file of the instant at an index of a game, in place of what it
    /// held
    Write: string -> int -> Persistence.InstantFileWriter
    /// Forgets a game: every instant of it kept so far
    Delete: string -> Async<unit>
}

/// The files a host hands over as downloads and takes in as uploads
type public HostFiles = {
    /// Hands over a file of bytes under a name, as a download, and answers
    /// where to find it
    Download: string -> byte array -> Async<string>
    /// The files at hand to take in as uploads with any of the extensions, such
    /// as ".zip", by name, newest first
    Uploads: string list -> Async<string list>
    /// Takes in a file at hand, by the extensions it was listed for and its
    /// name, as an upload: the name it goes by and its bytes, or None when none
    /// was handed over after all
    Upload: string list -> string -> Async<(string * byte array) option>
} with

    /// The text of a file taken in, as File.ReadAllText reads a file: UTF-8,
    /// or the encoding its byte order mark names, without the mark
    static member Text(bytes: byte array) : string =
        use reader = new IO.StreamReader(new IO.MemoryStream(bytes))
        reader.ReadToEnd()

/// How a host compiles strategy files
type public HostCompiler = {
    /// Compiles a strategy file, by the name it goes by and its source: the
    /// bytes of the assembly it makes, or what the compiler said is wrong
    Compile: string -> string -> Async<Result<byte array, string list>>
}

/// Where a program runs, with each thing it can do there grouped as a record of
/// its own: the screen it draws on and the keys it reads, where it keeps the
/// games played, the files it hands over and takes in, and how it compiles
/// strategy files
type public Host = {
    /// The screen it draws on and the keys it reads
    Display: HostDisplay
    /// Where it keeps the games played
    Persistence: HostPersistence
    /// The files it hands over as downloads and takes in as uploads
    Files: HostFiles
    /// How it compiles strategy files
    Compiler: HostCompiler
} with

    /// How a game's name writes when it started, to the second, so that games
    /// in order of their names are in the order they were played
    static member NameFormat: string = "yyyy-MM-ddTHH-mm-ss"

    /// The name of a game started now
    static member NameNow() : string = DateTime.Now.ToString Host.NameFormat

/// A display's Listen over a pump that reads keys for the life of the process,
/// since a read of the next key cannot be cancelled: the pump starts once a
/// program first listens, and hands each key to whichever program listens then
let public listenTo (pump: (Key -> unit) -> unit) : (Key -> unit) -> IDisposable =
    let listener: (Key -> unit) ref = ref ignore
    let pumping = lazy (pump (fun key -> listener.Value key))

    fun post ->
        listener.Value <- post
        pumping.Force()

        {
            new IDisposable with
                member _.Dispose() = listener.Value <- ignore
        }

/// A model-view-update program: every occurrence arrives as a message, Update
/// folds it into the model, and the effects each transition calls for are
/// derived from how the model changed - so a request and the bookkeeping that
/// tracks it are one fact that cannot drift apart. The screen is a function of
/// the model, rendered only on the heartbeat, so a burst of keys coalesces into
/// one redraw and work that lands within a beat never flashes an intermediate
/// state.
type public Program<'model, 'msg, 'effect, 'key, 'sub when 'msg: equality and 'key: equality> = {
    /// The starting model, with nothing in flight: the first heartbeat lands
    /// immediately, so startup work flows through the same declared-in-the-
    /// model path as everything later
    Init: 'model
    /// Folds one message into the model; pure
    Update: 'msg -> 'model -> 'model
    /// Derives the work a model transition calls for; pure
    Effects: 'model -> 'model -> 'effect list
    /// Starts one effect, posting whatever it produces back as a message
    Execute: ('msg -> unit) -> 'effect -> unit
    /// Connects external message sources: called once with dispatch before the
    /// first message, so a background process born outside the loop can post
    /// into it for the program's whole life. Whatever it returns - a handle to
    /// that process, or unit when there is none - is what run returns beside
    /// the final model once the program finishes
    Subscribe: ('msg -> unit) -> 'sub
    /// What the screen is a function of: rendered only when this changes
    ViewKey: 'model -> 'key
    View: 'model -> string
    /// True once the program is finished
    Quit: 'model -> bool
    /// Turns a key press into a message
    Key: Key -> 'msg
    /// The heartbeat message
    Tick: 'msg
}

/// Runs a program on a host to completion, returning the model it finished on,
/// which says how it finished, and the subscription's handle: a mailbox
/// serializes every message into Update, the message sources are the host's key
/// presses and a ticker that posts before sleeping so the first beat lands
/// immediately, and both stop once the program quits. An exception that ends
/// the loop ends the run with it, rather than leaving the screen frozen on its
/// last frame.
let public run (host: Host) (program: Program<'model, 'msg, 'effect, 'key, 'sub>) : Async<'model * 'sub> = async {
    let finished = TaskCompletionSource<'model>()
    let subscription = TaskCompletionSource<'sub>()

    MailboxProcessor.Start(fun inbox ->
        let execute = program.Execute inbox.Post
        subscription.SetResult(program.Subscribe inbox.Post)
        let listening = host.Display.Listen(program.Key >> inbox.Post)

        let rec loop (model: 'model) (viewed: 'key option) = async {
            let! msg = inbox.Receive()
            let model' = program.Update msg model

            if program.Quit model' then
                listening.Dispose()
                finished.SetResult model'
            else
                program.Effects model model' |> List.iter execute

                let viewKey = model' |> program.ViewKey |> Some
                if msg = program.Tick && viewKey <> viewed then
                    model' |> program.View |> host.Display.Show
                    return! loop model' viewKey
                else
                    return! loop model' viewed
        }

        Async.Start(
            async {
                while not finished.Task.IsCompleted do
                    inbox.Post program.Tick
                    do! Async.Sleep pollMilliseconds
            }
        )

        loop program.Init None
    )
    |> fun loop -> loop.Error.Add(fun error -> finished.TrySetException error |> ignore)

    let! model = finished.Task |> Async.Await

    // Set before the first message was processed, so certainly set by now
    let! subscription = subscription.Task |> Async.Await
    return model, subscription
}
