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
    type public File =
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
            | File.Event -> "event.txt"
            | File.Deck -> "deck.txt"
            | File.Discards -> "discards.txt"
            | File.Player index -> $"player{index}.txt"

    // A file's text: each line ended by a line break, as File.WriteAllLines
    // writes them
    let private textOf (lines: string seq) : string =
        lines |> Seq.map (fun line -> line + "\n") |> String.concat String.Empty

    // The lines of a file's text, as File.ReadAllLines reads them
    let private linesOf (text: string) : string list =
        use reader = new StringReader(text)
        List.unfold (fun () -> reader.ReadLine() |> Option.ofObj |> Option.map (fun line -> line, ())) ()

    /// <summary>
    /// Reads a file of the instant at an index of a timeline kept in a
    /// directory, from {directory}/{index}/{file name}, or None when there is
    /// none.
    /// </summary>
    let public ReadFileAsync (directory: string) (index: int) (file: File) : Async<string option> =
        // A task rather than an async, whose await of the read would raise the
        // file's absence wrapped in an AggregateException
        task {
            try
                let! text = IO.File.ReadAllTextAsync(Path.Join(directory, string index, file.Name))
                return Some text
            with
            | :? FileNotFoundException
            | :? DirectoryNotFoundException -> return None
        }
        |> Async.AwaitTask

    /// <summary>
    /// Writes a file of the instant at an index of a timeline kept in a
    /// directory, to {directory}/{index}/{file name}, in place of what it held.
    /// The text is staged beside the file and renamed into place, so a read
    /// finds all of it or none of it.
    /// </summary>
    let public WriteFileAsync (directory: string) (index: int) (file: File) (text: string) : Async<unit> = async {
        let instant = Directory.CreateDirectory(Path.Join(directory, string index))
        let path = Path.Join(instant.FullName, file.Name)
        let staged = path + ".staging"

        do! IO.File.WriteAllTextAsync(staged, text) |> Async.AwaitTask
        IO.File.Move(staged, path, true)
    }

    /// <summary>
    /// Writes an instant through write, a file at a time: its deck, its
    /// discards and its players first, and its event once they are written, so
    /// that every file of an instant whose event can be read can be read too.
    /// A file's text is its lines, each ended by a line break: deck.txt,
    /// discards.txt and event.txt hold the lines the deck's, the discards' and
    /// the event's own Serialize functions write, and each player's file holds
    /// their name, strategy, targeting and firm score, an empty line, and their
    /// hand's lines.
    /// </summary>
    let public WriteInstantAsync (write: File -> string -> Async<unit>) (instant: Instant) : Async<Instant> = async {
        let write (file: File) (lines: string seq) : Async<unit> = write file (textOf lines)

        do!
            [
                write File.Deck (Deck.Serialize instant.Deck)
                write File.Discards (Deck.Serialize instant.Discards)
                for index, player in List.indexed instant.Players do
                    write (File.Player(uint index)) [|
                        player.Name
                        string player.Strategy
                        string player.Targeting
                        string player.FirmScore
                        String.Empty
                        yield! Hand.Serialize player.Hand
                    |]
            ]
            |> Async.Parallel
            |> Async.Ignore

        do! write File.Event (Event.Serialize instant.Event)
        return instant
    }

    /// <summary>
    /// Whether an instant is kept, read through read, which answers None for a
    /// file that is not kept: WriteInstantAsync writes an instant's event last,
    /// so once its event is kept, all of it is.
    /// </summary>
    let public ExistsAsync (read: File -> Async<string option>) : Async<bool> = async {
        let! event = read File.Event
        return event.IsSome
    }

    /// <summary>
    /// Reads an instant back from the files WriteInstantAsync writes, through
    /// read, which answers None for a file that is not kept. Its players are
    /// those from player 0 up to the first that is not kept, and an event, deck
    /// or discards that is not kept is a FileNotFoundException.
    /// </summary>
    let public ReadInstantAsync (read: File -> Async<string option>) : Async<Result<Instant, exn>> = async {
        try
            let lines (file: File) : Async<string list> = async {
                match! read file with
                | Some text -> return linesOf text
                | None -> return raise (FileNotFoundException($"The instant keeps no {file.Name}", file.Name))
            }

            let rec players (index: uint) (seated: Player list) : Async<Player list> = async {
                match! read (File.Player index) with
                | None -> return List.rev seated
                | Some text ->
                    let held = linesOf text

                    let player: Player = {
                        Name = held[0]
                        Strategy = Strategy.Parse held[1]
                        Targeting = Targeting.Parse held[2]
                        FirmScore = uint held[3]
                        Hand = held |> List.skip 5 |> Hand.Deserialize
                    }

                    return! players (index + 1u) (player :: seated)
            }

            let! readEventTask = lines File.Event |> Async.StartChild
            let! readDeckTask = lines File.Deck |> Async.StartChild
            let! readDiscardsTask = lines File.Discards |> Async.StartChild
            let! readPlayersTask = players 0u [] |> Async.StartChild

            let! event = readEventTask
            let! deck = readDeckTask
            let! discards = readDiscardsTask
            let! players = readPlayersTask

            return
                Ok {
                    Event = event |> Event.Deserialize
                    Players = players
                    Deck = deck |> Deck.Deserialize
                    Discards = discards |> Deck.Deserialize
                }
        with exn ->
            return Error exn
    }

    /// <summary>
    /// Writes each instant of a timeline through write as it passes through,
    /// the first at startIndex and each after it at the next index.
    /// </summary>
    let public WriteTimelineLazyFrom
        (write: int -> File -> string -> Async<unit>)
        (startIndex: int)
        (timeline: Timeline)
        : Timeline =
        timeline
        |> AsyncSeq.mapiAsync (fun offset instant -> WriteInstantAsync (write (startIndex + int offset)) instant)

    let public WriteTimelineLazy (write: int -> File -> string -> Async<unit>) (timeline: Timeline) : Timeline =
        WriteTimelineLazyFrom write 0 timeline

    let public WriteTimelineEager (write: int -> File -> string -> Async<unit>) (timeline: Timeline) : Timeline =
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
    let public ReadTimeline (read: int -> File -> Async<string option>) : Timeline =
        0
        |> AsyncSeq.unfoldAsync (fun index -> async {
            match! ExistsAsync(read index) with
            | false -> return None
            | true ->
                let! instant = ReadInstantAsync(read index)
                return Some(Result.defaultWith raise instant, index + 1)
        })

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

    /// <summary>
    /// A view of a timeline as it fills, read through two functions: exists
    /// says whether the instant at an index has been published yet, and read
    /// reads it. Instants must be published atomically, so once exists finds an
    /// index its instant is complete and the store can tail the timeline for
    /// growth. Built on a MailboxProcessor: a single agent owns all of the
    /// mutable state - the frontier, the seating, the round ends, and the LRU
    /// cache - and every operation arrives as a message, so nothing is locked
    /// because nothing is shared. Ingestion is folded into the same message
    /// loop, but the frontier read runs as its own task that the loop polls: a
    /// slow instant at the frontier never camps on the mailbox, so viewer reads
    /// take precedence over background tailing. Exists is asked from the loop
    /// itself, so it should answer quickly. Once the game is complete the agent
    /// stops looking, and only the viewer wakes it. Only lightweight metadata
    /// is held in memory plus a small cache of recently viewed instants: memory
    /// stays flat no matter how long the timeline grows, and there is no
    /// channel to the producer at all - the storage behind exists and read is
    /// the only source. With emitPlayersInSeatedOrder (off by default), every
    /// emitted instant lists its players in the seating order stored by the
    /// TableSeated instant that opens the timeline, rather than the stored
    /// rotation order. Dispose stops the agent.
    /// </summary>
    type public TimelineStore
        (
            exists: int -> Async<bool>,
            read: int -> Async<Result<Instant, exn>>,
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

                    // The functions may throw, and the agent must outlive them:
                    // an exists that throws is asked again at the next look,
                    // and a read that throws is an instant that cannot be read
                    let exists (index: int) : Async<bool> = async {
                        try
                            return! exists index
                        with _ ->
                            return false
                    }

                    let read (index: int) : Async<Result<Instant, exn>> = async {
                        try
                            return! read index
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
                                ingestDelayMilliseconds - pacer.ElapsedMilliseconds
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

                        if pacer.ElapsedMilliseconds >= ingestDelayMilliseconds then
                            if frontier.IsNone && not isComplete then
                                let! isPublished = exists count

                                if isPublished then
                                    frontier <- Some(Async.StartAsTask(read count, cancellationToken = token))

                            pacer.Restart()
                }),
                token
            )

        /// <summary>
        /// A store over a timeline as the timeline writers fill it, read through
        /// read, which answers None for a file that is not kept: they write each
        /// instant's event last, so once its event can be read, all of it can.
        /// </summary>
        new
            (
                read: int -> File -> Async<string option>,
                ?ingestDelayMilliseconds: int64,
                ?cacheCapacity: int,
                ?emitPlayersInSeatedOrder: bool
            )
            =
            new TimelineStore(
                (fun index -> ExistsAsync(read index)),
                (fun index -> ReadInstantAsync(read index)),
                ?ingestDelayMilliseconds = ingestDelayMilliseconds,
                ?cacheCapacity = cacheCapacity,
                ?emitPlayersInSeatedOrder = emitPlayersInSeatedOrder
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

        interface IDisposable with
            member _.Dispose() =
                cts.Cancel()
                cts.Dispose()
