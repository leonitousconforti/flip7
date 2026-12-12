namespace Flip7

module public Persistence =
    open System
    open System.Collections.Generic
    open System.Diagnostics
    open System.IO
    open System.Threading
    open System.Threading.Tasks

    open FSharp.Control

    /// <summary>
    /// A file an instant is kept in: its event, its deck, its discards, or one
    /// of its players, by their index in turn order.
    /// </summary>
    [<RequireQualifiedAccess>]
    type public InstantFile =
        | Event
        | Deck
        | Discards
        | Player of index: uint

        /// <summary>
        /// The file's name: event.txt, deck.txt, discards.txt or
        /// player{index}.txt.
        /// </summary>
        member public file.Name: string =
            match file with
            | InstantFile.Event -> "event.txt"
            | InstantFile.Deck -> "deck.txt"
            | InstantFile.Discards -> "discards.txt"
            | InstantFile.Player index -> $"player{index}.txt"

    /// <summary>
    /// Reads a file of an instant: its text, or None when it is not kept.
    /// </summary>
    type public InstantFileReader = InstantFile -> Async<string option>

    /// <summary>
    /// Keeps a file of an instant: its text, in place of what it held.
    /// </summary>
    type public InstantFileWriter = InstantFile -> string -> Async<unit>

    // A file's text: each line ended by a line break, as File.WriteAllLines
    // writes them
    let private textOf (lines: string seq) : string =
        lines |> Seq.map (fun line -> line + "\n") |> String.concat String.Empty

    // The lines of a file's text, as File.ReadAllLines reads them
    let private linesOf (text: string) : string array =
        use reader = new StringReader(text)
        Array.unfold (fun () -> reader.ReadLine() |> Option.ofObj |> Option.map (fun line -> line, ())) ()

    /// <summary>
    /// Writes an instant through writeFile, a file at a time, each file's text
    /// its lines ended by line breaks. Its event is written once the rest of it
    /// is, so that once the event can be read, all of the instant can.
    /// </summary>
    let public WriteInstantAsync (writeFile: InstantFileWriter) (instant: Instant) : Async<Instant> = async {
        let write (file: InstantFile) (lines: string seq) : Async<unit> =
            async.Delay(fun () -> writeFile file (textOf lines))

        let writeEvent = instant.Event |> Event.Serialize |> write InstantFile.Event
        let! writeDeckTask =
            instant.Deck |> Deck.Serialize |> write InstantFile.Deck |> Async.StartChild
        let! writeDiscardsTask =
            instant.Discards
            |> Deck.Serialize
            |> write InstantFile.Discards
            |> Async.StartChild

        let! writePlayerTasks =
            instant.Players
            |> List.indexed
            |> List.map (fun (index, player) ->
                write (InstantFile.Player(uint index)) [|
                    string player.Name
                    string player.Strategy
                    string player.Targeting
                    string player.FirmScore
                    String.Empty
                    yield! Hand.Serialize player.Hand
                |]
            )
            |> Async.Parallel
            |> Async.Ignore
            |> Async.StartChild

        do! writeDeckTask
        do! writeDiscardsTask
        do! writePlayerTasks
        do! writeEvent

        return instant
    }

    /// <summary>
    /// Reads an instant back from the files WriteInstantAsync writes, through
    /// readFile, which answers None for a file that is not kept. Its players
    /// are those from player 0 up to the first that is not kept, and an event,
    /// deck or discards that is not kept is a FileNotFoundException.
    /// </summary>
    let public ReadInstantAsync (readFile: InstantFileReader) : Async<Result<Instant, exn>> = async {
        try
            let read =
                fun (file: InstantFile) -> async {
                    match! readFile file with
                    | Some text -> return linesOf text
                    | None -> return raise (FileNotFoundException($"The instant keeps no {file.Name}", file.Name))
                }

            let rec readPlayers (index: uint) : Async<Player list> = async {
                match! readFile (InstantFile.Player index) with
                | None -> return []
                | Some text ->
                    let lines = linesOf text

                    let player = {
                        Name = lines[0]
                        Strategy = lines[1] |> Strategy.Parse
                        Targeting = lines[2] |> Targeting.Parse
                        FirmScore = lines[3] |> uint
                        Hand = lines |> Seq.skip 5 |> Hand.Deserialize
                    }

                    let! others = readPlayers (index + 1u)
                    return player :: others
            }

            let! readDeckTask = read InstantFile.Deck |> Async.StartChild
            let! readDiscardsTask = read InstantFile.Discards |> Async.StartChild
            let! readEventTask = read InstantFile.Event |> Async.StartChild
            let! readPlayerTasks = readPlayers 0u |> Async.StartChild

            let! deck = readDeckTask
            let! discards = readDiscardsTask
            let! event = readEventTask
            let! players = readPlayerTasks

            return
                Ok {
                    Event = event |> Event.Deserialize
                    Deck = deck |> Deck.Deserialize
                    Discards = discards |> Deck.Deserialize
                    Players = players
                }
        with exn ->
            return Error exn
    }

    /// <summary>
    /// Whether an instant is kept, read through readFile, which answers None
    /// for a file that is not kept: WriteInstantAsync writes an instant's event
    /// last, so once its event is kept, all of it is.
    /// </summary>
    let public ExistsAsync (readFile: InstantFileReader) : Async<bool> = async {
        let! event = readFile InstantFile.Event
        return event.IsSome
    }

    /// <summary>
    /// Writes each instant of a timeline through write as it passes through,
    /// the first at startIndex and each after it at the next index.
    /// </summary>
    let public WriteTimelineLazyFrom
        (write: int -> InstantFileWriter)
        (startIndex: int)
        (timeline: Timeline)
        : Timeline =
        AsyncSeq.mapiAsync
            (fun offset instant ->
                let writeFile = write (startIndex + int offset)
                WriteInstantAsync writeFile instant
            )
            timeline

    let public WriteTimelineLazy (write: int -> InstantFileWriter) (timeline: Timeline) : Timeline =
        WriteTimelineLazyFrom write 0 timeline

    let public WriteTimelineEager (write: int -> InstantFileWriter) (timeline: Timeline) : Timeline =
        // The cache lives outside the sequence so re-enumeration replays it
        // rather than re-pulling the source and re-writing the files
        let written = timeline |> WriteTimelineLazy write |> AsyncSeq.cache

        asyncSeq {
            do! written |> AsyncSeq.iter ignore
            yield! written
        }

    /// <summary>
    /// Reads a timeline through read, which answers None for a file that is not
    /// kept: every instant from 0 up to the first that is not kept. An instant
    /// that cannot be read raises its error.
    /// </summary>
    let public ReadTimeline (read: int -> InstantFileReader) : Timeline =
        0
        |> AsyncSeq.unfoldAsync (fun index -> async {
            match! ExistsAsync(read index) with
            | false -> return None
            | true ->
                let! instant = ReadInstantAsync(read index)
                return Some(Result.defaultWith raise instant, index + 1)
        })

    /// <summary>
    /// Counts the instants of a timeline kept through read, as ReadTimeline
    /// reads them: every instant from 0 up to the first that is not kept. None
    /// of them is read, and only some say whether they are kept: an index past
    /// the last is found by doubling, then the count between it and the last
    /// index known kept by halving, so a timeline of n instants asks about
    /// some 2 log2 n of them.
    /// </summary>
    let public CountAsync (read: int -> InstantFileReader) : Async<int> =
        let kept (index: int) = ExistsAsync(read index)

        // Every index below low is kept, and high is not
        let rec narrow (low: int) (high: int) : Async<int> = async {
            if low >= high then
                return low
            else
                let middle = (low + high) / 2

                match! kept middle with
                | true -> return! narrow (middle + 1) high
                | false -> return! narrow low middle
        }

        let rec widen (low: int) (probe: int) : Async<int> = async {
            match! kept probe with
            | true -> return! widen (probe + 1) (2 * probe + 1)
            | false -> return! narrow low probe
        }

        widen 0 0

    /// <summary>
    /// A zip of games opened: the text of each file of each instant of each
    /// game in it.
    /// </summary>
    type public Zip = {
        /// <summary>
        /// The games in it, in order of their names.
        /// </summary>
        Games: string list
        /// <summary>
        /// The text of each file of each instant of each game in it, by the
        /// game's name, the instant's index and the file's name.
        /// </summary>
        Files: Map<string * int * string, string>
    }

    /// <summary>
    /// Games kept in a zip: each file of each instant of a game at
    /// game/index/file, under the game's name and the instant's index, so
    /// that the zip unzips into a directory of games.
    /// </summary>
    module public Zip =
        open System.Collections.Concurrent
        open System.Globalization
        open System.IO.Compression

        // Each file of each instant of a game, read whole, by its path in a
        // zip: under the game's name and the instant's index, in order of the
        // index and then the file's name. Each instant is read through
        // readFile and written back out as WriteInstantAsync writes it, so an
        // instant that cannot be read raises its error
        let private filesOf
            (readFile: string -> int -> InstantFileReader)
            (game: string)
            : Async<(string * string) list> = async {
            let files = ConcurrentBag<int * string * string>()

            do!
                ReadTimeline(readFile game)
                |> WriteTimelineLazy(fun index file text -> async { files.Add((index, file.Name, text)) })
                |> AsyncSeq.iter ignore

            return
                files
                |> Seq.sortBy (fun (index, name, _) -> index, name)
                |> Seq.map (fun (index, name, text) -> $"{game}/{index}/{name}", text)
                |> List.ofSeq
        }

        /// <summary>
        /// A zip of games, read whole a few at a time through readFile, which
        /// reads a file of the instant at an index of a game. Answers the zip
        /// and the games left out of it: those with an instant that cannot be
        /// read, or with none kept.
        /// </summary>
        let public Make
            (readFile: string -> int -> InstantFileReader)
            (games: string list)
            : Async<byte array * string list> = async {
            let! read =
                Async.Parallel(
                    games
                    |> List.map (fun game -> async {
                        try
                            let! files = filesOf readFile game
                            return game, files
                        with _ ->
                            return game, []
                    }),
                    maxDegreeOfParallelism = Environment.ProcessorCount
                )

            use stream = new MemoryStream()

            do
                use zip = new ZipArchive(stream, ZipArchiveMode.Create, true)

                for _, files in read do
                    for path, text in files do
                        use entry = new StreamWriter(zip.CreateEntry(path).Open())
                        entry.Write text

            let unread =
                read |> Array.filter (snd >> List.isEmpty) |> Array.map fst |> List.ofArray

            return stream.ToArray(), unread
        }

        // The largest file of a game read, far larger than any is
        let private largest = 64 * 1024

        // The most read out of a zip in all
        let private most = 256L * 1024L * 1024L

        // The names InstantFile gives the files an instant is kept in, for
        // more players than any table seats
        let private files: Set<string> =
            [
                InstantFile.Event
                InstantFile.Deck
                InstantFile.Discards
                yield! List.init 100 (uint >> InstantFile.Player)
            ]
            |> List.map _.Name
            |> Set.ofList

        // The index an instant's folder is named for, if it is named for one
        let private indexOf (name: string) : int option =
            match Int32.TryParse(name, NumberStyles.None, CultureInfo.InvariantCulture) with
            | true, index when string index = name -> Some index
            | _ -> None

        /// <summary>
        /// Opens a zip, reading the files of the games in it: the folders
        /// isGame takes for a game's name, under whatever folders hold them.
        /// A zip is anyone's to make, so only the files named as InstantFile
        /// names them, in a folder named for an instant's index, are read, and
        /// anything else is passed over. A zip with a file too big to be a
        /// game's, with more in all than games could hold, or with no game is
        /// an InvalidDataException. An entry never inflates past the size it
        /// declares, which is what is checked.
        /// </summary>
        let public Open (isGame: string -> bool) (bytes: byte array) : Zip =
            use zip = new ZipArchive(new MemoryStream(bytes), ZipArchiveMode.Read)
            let mutable total = 0L
            let mutable kept = Map.empty

            for entry in zip.Entries do
                let path =
                    entry.FullName.Split([| '/'; '\\' |], StringSplitOptions.RemoveEmptyEntries)
                    |> List.ofArray
                    |> List.rev

                match path with
                | file :: index :: game :: _ when files.Contains file && isGame game ->
                    match indexOf index with
                    | Some index ->
                        total <- total + entry.Length

                        if entry.Length > int64 largest then
                            InvalidDataException $"{entry.FullName} is too big to be a file of a game"
                            |> raise
                        elif total > most then
                            InvalidDataException "it holds more than games could" |> raise

                        use reader = new StreamReader(entry.Open())
                        kept <- Map.add (game, index, file) (reader.ReadToEnd()) kept
                    | None -> ()
                | _ -> ()

            let games =
                kept
                |> Map.keys
                |> Seq.map (fun (game, _, _) -> game)
                |> Seq.distinct
                |> List.ofSeq

            if games.IsEmpty then
                InvalidDataException "it holds no games" |> raise

            { Games = games; Files = kept }

        /// <summary>
        /// Reads a file of the instant at an index of a game in a zip, or None
        /// when the zip holds none.
        /// </summary>
        let public Read (zip: Zip) (game: string) (index: int) : InstantFileReader =
            fun file -> async { return Map.tryFind (game, index, file.Name) zip.Files }

        /// <summary>
        /// Each game in a zip, read whole, a few at a time, or why it could
        /// not be.
        /// </summary>
        let public Timelines (zip: Zip) : Async<Map<string, Result<Instant list, string>>> = async {
            let! read =
                Async.Parallel(
                    zip.Games
                    |> List.map (fun game -> async {
                        try
                            match! ReadTimeline(Read zip game) |> AsyncSeq.toListAsync with
                            | [] -> return game, Error "no instant of it is kept"
                            | instants -> return game, Ok instants
                        with error ->
                            return game, Error(error.GetBaseException().Message)
                    }),
                    maxDegreeOfParallelism = Environment.ProcessorCount
                )

            return Map.ofArray read
        }

    /// <summary>
    /// What a TimelineStore knows of its timeline at a moment: how many
    /// instants it has ingested, whether the game is over, and the ascending
    /// indices of the RoundEnded instants among them.
    /// </summary>
    type public Snapshot = {
        Count: int
        IsComplete: bool
        RoundEnds: int list
    } with

        /// <summary>
        /// What a store knows before it has ingested anything.
        /// </summary>
        static member public Empty: Snapshot = { Count = 0; IsComplete = false; RoundEnds = List.empty }

        /// <summary>
        /// The round number, starting at 1, of the instant at the cursor. A
        /// RoundEnded instant belongs to the round it closes.
        /// </summary>
        member public snapshot.RoundOf(cursor: int) : int =
            (snapshot.RoundEnds |> List.filter (fun index -> index < cursor) |> List.length)
            + 1

        /// <summary>
        /// The index of the nearest RoundEnded instant strictly after the
        /// cursor, or the newest instant when that round has not ended yet.
        /// </summary>
        member public snapshot.NextRoundEnded(cursor: int) : int =
            snapshot.RoundEnds
            |> List.tryFind (fun index -> index > cursor)
            |> Option.defaultValue (snapshot.Count - 1)

        /// <summary>
        /// The index of the nearest RoundEnded instant strictly before the
        /// cursor, or the start of the timeline when there is none.
        /// </summary>
        member public snapshot.PrevRoundEnded(cursor: int) : int =
            snapshot.RoundEnds
            |> List.tryFindBack (fun index -> index < cursor)
            |> Option.defaultValue 0

    type private TimelineStoreMessage =
        | Read of index: int * reply: AsyncReplyChannel<Result<Instant, exn>>
        | Peek of reply: AsyncReplyChannel<Snapshot>
        | CatchUp of until: int

    /// <summary>
    /// A view of a timeline as it fills, read through readFile, which reads a
    /// file of the instant at an index, or None when it is not kept. The
    /// timeline writers write each instant's event last, so once its event can
    /// be read the instant is complete and the store can tail the timeline for
    /// growth. Built on a MailboxProcessor: a single agent owns all of the
    /// mutable state - the frontier, the seating, the round ends, and the LRU
    /// cache - and every operation arrives as a message, so nothing is locked
    /// because nothing is shared. Ingestion is folded into the same message
    /// loop, but the frontier read runs as its own task that the loop polls: a
    /// slow instant at the frontier never camps on the mailbox, so viewer reads
    /// take precedence over background tailing. Whether the next instant exists
    /// is asked from the loop itself, so readFile should answer quickly. Once
    /// the game is complete the agent stops looking, and only the viewer wakes
    /// it. Only lightweight metadata is held in memory plus a small cache of
    /// recently viewed instants: memory stays flat no matter how long the
    /// timeline grows, and there is no channel to the producer at all - the
    /// storage behind readFile is the only source. With
    /// emitPlayersInSeatedOrder (off by default), every emitted instant lists
    /// its players in the seating order stored by the TableSeated instant that
    /// opens the timeline, rather than the stored rotation order. CatchUp lifts
    /// the pace for a backlog. Dispose stops the agent.
    /// </summary>
    type public TimelineStore
        (
            readFile: int -> InstantFileReader,
            ?ingestDelayMilliseconds: int64,
            ?cacheCapacity: int,
            ?emitPlayersInSeatedOrder: bool
        )
        =
        let ingestDelayMilliseconds = defaultArg ingestDelayMilliseconds 100L
        let cacheCapacity = defaultArg cacheCapacity 64
        let emitPlayersInSeatedOrder = defaultArg emitPlayersInSeatedOrder false

        // The token is only taken once as the agent may still start a read with
        // it after Dispose has disposed of the source
        let cts = new CancellationTokenSource()
        let token = cts.Token

        let agent =
            MailboxProcessor.Start(
                (fun (inbox: MailboxProcessor<TimelineStoreMessage>) -> async {
                    // Confined to the agent: only the loop below ever touches
                    // any of this, so no lock guards it
                    let recency = LinkedList<int * Instant>()
                    let cache = Dictionary<int, LinkedListNode<int * Instant>>(cacheCapacity)
                    let pacer = Stopwatch.StartNew()

                    // The frontier read runs as its own task so a slow instant
                    // never camps on the mailbox: scrubbing reads are served
                    // the moment they arrive, and the loop folds the frontier
                    // in when its read lands. The viewer can never request the
                    // frontier itself (a cursor stays below Count), so nothing
                    // ever waits on this task but the loop.
                    let mutable frontier: Task<Result<Instant, exn>> option = None

                    let mutable count = 0
                    let mutable isComplete = false
                    let mutable roundEnds: int list = []
                    let mutable seating: string list option = None

                    // How many instants to take in as soon as each is
                    // published, rather than one each pace. A look is due every
                    // millisecond until then, which lets the timer wait rather
                    // than spinning
                    let mutable backlog = 0

                    let pace () : int64 =
                        if count < backlog then 1L else ingestDelayMilliseconds

                    let seatPlayers (instant: Instant) : Instant =
                        match seating with
                        | None -> instant
                        | Some seating -> {
                            instant with
                                Players =
                                    seating
                                    |> List.choose (fun name ->
                                        instant.Players |> List.tryFind (fun player -> player.Name = name)
                                    )
                          }

                    // readFile may throw, and the agent must outlive it: an
                    // instant whose event throws is asked about again at the
                    // next look, and one that throws as it is read is an
                    // instant that cannot be read
                    let exists (index: int) : Async<bool> = async {
                        try
                            return! ExistsAsync(readFile index)
                        with _ ->
                            return false
                    }

                    let read (index: int) : Async<Result<Instant, exn>> = async {
                        try
                            return! ReadInstantAsync(readFile index)
                        with exn ->
                            return Error exn
                    }

                    // An index read before it was ingested is remembered again
                    // when it is, so its old node goes first: left in the list,
                    // it would hold the cache past its capacity and, once
                    // evicted, take the index's live entry with it
                    let remember (index: int) (instant: Instant) : unit =
                        match cache.TryGetValue index with
                        | true, node -> recency.Remove node
                        | _ -> ()

                        cache[index] <- recency.AddFirst((index, instant))
                        if cache.Count > cacheCapacity then
                            cache.Remove(fst recency.Last.Value) |> ignore
                            recency.RemoveLast()

                    let lookup (index: int) : Async<Result<Instant, exn>> = async {
                        match cache.TryGetValue index with
                        | true, node ->
                            recency.Remove node
                            recency.AddFirst node
                            return node.Value |> snd |> Ok
                        | _ ->
                            let! maybeInstant = read index
                            match maybeInstant with
                            | Error _ -> ()
                            | Ok instant -> remember index instant

                            return maybeInstant
                    }

                    while true do
                        // Once the game is complete nothing is left to look
                        // for, so only the viewer wakes the agent. Until then
                        // it wakes when the next look is due, at most
                        // Int32.MaxValue milliseconds away
                        let timeout =
                            if isComplete then
                                Timeout.Infinite
                            else
                                pace () - pacer.ElapsedMilliseconds
                                |> max 0L
                                |> min (int64 Int32.MaxValue)
                                |> int

                        match! inbox.TryReceive timeout with
                        | Some(Peek channel) ->
                            channel.Reply {
                                Count = count
                                IsComplete = isComplete
                                RoundEnds = roundEnds
                            }
                        | Some(Read(index, channel)) ->
                            let! instant = lookup index
                            instant |> Result.map seatPlayers |> channel.Reply
                        | Some(CatchUp until) -> backlog <- max backlog until
                        | None -> ()

                        match frontier with
                        | Some frontierTask when frontierTask.IsCompletedSuccessfully ->
                            frontier <- None

                            match frontierTask.Result with
                            | Error _ -> count <- count + 1
                            | Ok instant ->
                                remember count instant

                                if count = 0 && emitPlayersInSeatedOrder then
                                    seating <- Some(instant.Players |> List.map (fun player -> player.Name))

                                if instant.Event.IsRoundEnded then
                                    roundEnds <- roundEnds @ [ count ]
                                    if instant.Players |> List.exists (fun player -> player.FirmScore >= 200u) then
                                        isComplete <- true

                                count <- count + 1
                        | _ -> ()

                        if pacer.ElapsedMilliseconds >= pace () then
                            if frontier.IsNone && not isComplete then
                                let! isPublished = exists count

                                if isPublished then
                                    frontier <- Some(Async.StartAsTask(read count, cancellationToken = token))

                            pacer.Restart()
                }),
                token
            )

        /// <summary>
        /// What the store knows of its timeline now.
        /// </summary>
        member _.Snapshot: Async<Snapshot> = agent.PostAndAsyncReply Peek

        /// <summary>
        /// Reads the instant at an index, from the cache when it holds it.
        /// </summary>
        member _.Read(index: int) : Async<Result<Instant, exn>> =
            agent.PostAndAsyncReply(fun channel -> Read(index, channel))

        /// <summary>
        /// Takes in the instants before an index as soon as each is published,
        /// rather than one each ingest delay, such as the game so far that a
        /// player joining partway through is sent all at once. The pace resumes
        /// past them.
        /// </summary>
        member _.CatchUp(count: int) : unit = agent.Post(CatchUp count)

        interface IDisposable with
            member _.Dispose() =
                cts.Cancel()
                cts.Dispose()
