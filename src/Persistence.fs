namespace Flip7

module public Persistence =
    open System
    open System.Collections.Generic
    open System.Diagnostics
    open System.IO
    open System.Threading
    open System.Threading.Tasks

    open FSharp.Control

    let public WriteInstantAsync (directory: string) (instant: Instant) : Async<Instant> = async {
        let path = Directory.CreateDirectory directory
        let toDirectory = fun file -> Path.Join(path.FullName, file)
        let write (file: string) (lines: string seq) : Async<unit> =
            File.WriteAllLinesAsync(toDirectory file, lines) |> Async.AwaitTask

        let! writeDeckTask =
            instant.Deck |> Deck.Serialize |> write "deck.txt" |> Async.StartChild
        let! writeDiscardsTask =
            instant.Discards |> Deck.Serialize |> write "discards.txt" |> Async.StartChild
        let! writeEventTask =
            instant.Event |> Event.Serialize |> write "event.txt" |> Async.StartChild

        let! writePlayerTasks =
            instant.Players
            |> List.indexed
            |> List.map (fun (index, player) ->
                write $"player{index}.txt" [|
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
        do! writeEventTask
        do! writePlayerTasks

        return instant
    }

    let public ReadInstantAsync (directory: string) : Async<Result<Instant, exn>> = async {
        try
            let toDirectory = fun file -> Path.Join(directory, file)
            let read = fun file -> File.ReadAllLinesAsync(toDirectory file) |> Async.AwaitTask

            let playerFiles =
                Directory.GetFiles(directory, "player*.txt")
                |> Array.sortBy (fun file -> int (Path.GetFileNameWithoutExtension file).[6..])

            let! readDeckTask = read "deck.txt" |> Async.StartChild
            let! readDiscardsTask = read "discards.txt" |> Async.StartChild
            let! readEventTask = read "event.txt" |> Async.StartChild

            let! readPlayerTasks =
                playerFiles
                |> Array.map (fun file -> async {
                    let! lines = File.ReadAllLinesAsync file |> Async.AwaitTask
                    return {
                        Name = lines[0]
                        Strategy = lines[1] |> Strategy.Parse
                        Targeting = lines[2] |> Targeting.Parse
                        FirmScore = lines[3] |> uint
                        Hand = lines |> Seq.skip 5 |> Hand.Deserialize
                    }
                })
                |> Async.Parallel
                |> Async.StartChild

            let! deck = readDeckTask
            let! discards = readDiscardsTask
            let! event = readEventTask
            let! players = readPlayerTasks

            return
                Ok {
                    Event = event |> Event.Deserialize
                    Players = players |> List.ofArray
                    Deck = deck |> Deck.Deserialize
                    Discards = discards |> Deck.Deserialize
                }
        with exn ->
            return Error exn
    }

    let public WriteTimelineLazyFrom (directory: string) (startIndex: int) (timeline: Timeline) : Timeline = asyncSeq {
        let stagingDirectory = Path.Join(directory, ".staging")
        let mutable index = startIndex

        if Directory.Exists stagingDirectory then
            Directory.Delete(stagingDirectory, true)

        for instant in timeline do
            let instantDirectory = Path.Join(directory, string index)
            let! written = WriteInstantAsync stagingDirectory instant
            Directory.Move(stagingDirectory, instantDirectory)
            index <- index + 1
            yield written
    }

    let public WriteTimelineLazy (directory: string) (timeline: Timeline) : Timeline =
        WriteTimelineLazyFrom directory 0 timeline

    let public WriteTimelineEager (directory: string) (timeline: Timeline) : Timeline =
        // The cache lives outside the sequence so re-enumeration replays it
        // rather than re-pulling the source and re-writing the files
        let written = timeline |> WriteTimelineLazy directory |> AsyncSeq.cache

        asyncSeq {
            do! written |> AsyncSeq.iter ignore
            yield! written
        }

    let public ReadTimeline (directory: string) : Timeline = asyncSeq {
        let instantDirectories =
            Directory.GetDirectories directory
            |> Array.choose (fun dir ->
                match Int32.TryParse(Path.GetFileName dir) with
                | true, index -> Some(index, dir)
                | false, _ -> None
            )
            |> Array.sortBy fst

        for _, instantDirectory in instantDirectories do
            let! maybeInstant = ReadInstantAsync instantDirectory
            yield maybeInstant |> Result.defaultWith (fun exn -> raise exn)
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
        /// A store over a timeline directory as the timeline writers fill it:
        /// each instant is staged and then renamed into place, so once
        /// {directory}/{index} exists its contents are complete.
        /// </summary>
        new(directory: string, ?ingestDelayMilliseconds: int64, ?cacheCapacity: int, ?emitPlayersInSeatedOrder: bool)
            =
            let exists (index: int) : Async<bool> = async {
                return Directory.Exists(Path.Join(directory, string index))
            }

            let read (index: int) : Async<Result<Instant, exn>> = async {
                return! ReadInstantAsync(Path.Join(directory, string index))
            }

            new TimelineStore(
                exists,
                read,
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

    /// <summary>
    /// Instants as JSON: an object with the instant's event, players, deck and
    /// discards. The event, decks and hands are arrays of the lines their own
    /// Serialize functions write, and each player is an object with its name,
    /// strategy, targeting, firm score and hand.
    /// </summary>
    module public Json =
        open System.Text

        // Takes strings, so JsonValue.Create is its string overload, which
        // trimming keeps, rather than its generic one, which needs reflection
        let private lines (values: string seq) : Json.Nodes.JsonArray =
            Json.Nodes.JsonArray [|
                for value in values -> Json.Nodes.JsonValue.Create value :> Json.Nodes.JsonNode
            |]

        let private linesOf (json: Json.JsonElement) : string list = [
            for line in json.EnumerateArray() -> line.GetString()
        ]

        let private playerNode (player: Player) : Json.Nodes.JsonNode =
            let json = Json.Nodes.JsonObject()
            json["name"] <- player.Name
            json["strategy"] <- player.Strategy |> string
            json["targeting"] <- player.Targeting |> string
            json["firmScore"] <- player.FirmScore
            json["hand"] <- player.Hand |> Hand.Serialize |> lines
            json

        let private playerOf (json: Json.JsonElement) : Player = {
            Name = json.GetProperty("name").GetString()
            Strategy = Strategy.Parse(json.GetProperty("strategy").GetString())
            Targeting = Targeting.Parse(json.GetProperty("targeting").GetString())
            FirmScore = json.GetProperty("firmScore").GetUInt32()
            Hand = Hand.Deserialize(linesOf (json.GetProperty "hand"))
        }

        /// <summary>
        /// Converts an instant to JSON that Deserialize reads back.
        /// </summary>
        let public Serialize (instant: Instant) : string =
            let json = Json.Nodes.JsonObject()
            json["event"] <- instant.Event |> Event.Serialize |> lines
            json["deck"] <- instant.Deck |> Deck.Serialize |> lines
            json["discards"] <- instant.Discards |> Deck.Serialize |> lines
            json["players"] <- instant.Players |> List.toArray |> Array.map playerNode |> Json.Nodes.JsonArray
            json.ToJsonString()

        /// <summary>
        /// Reads an instant back from the JSON Serialize writes.
        /// </summary>
        let public Deserialize (json: string) : Instant =
            use document = Json.JsonDocument.Parse json
            let instant = document.RootElement

            {
                Event = instant.GetProperty "event" |> linesOf |> Event.Deserialize
                Deck = instant.GetProperty "deck" |> linesOf |> Deck.Deserialize
                Discards = instant.GetProperty "discards" |> linesOf |> Deck.Deserialize
                Players =
                    instant.GetProperty("players").EnumerateArray()
                    |> Seq.map playerOf
                    |> List.ofSeq
            }
