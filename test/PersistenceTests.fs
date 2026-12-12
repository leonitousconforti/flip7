module PersistenceTests

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.IO.Compression
open System.Threading
open FSharp.Control
open Xunit
open Flip7
open Support

// A game kept in memory, as a host keeps one: the text of each file of each
// instant, under the instant's index and the file. An instant's files are
// written at once, so they are kept in a concurrent dictionary
type private Kept() =
    let files = ConcurrentDictionary<int * Persistence.InstantFile, string>()

    member _.Read (index: int) (file: Persistence.InstantFile) : Async<string option> = async {
        match files.TryGetValue((index, file)) with
        | true, text -> return Some text
        | false, _ -> return None
    }

    member _.Write (index: int) (file: Persistence.InstantFile) (text: string) : Async<unit> = async {
        files[(index, file)] <- text
    }

    // The indices of the instants kept whole so far, ascending: an instant's
    // event is written last
    member _.Instants: int list =
        files.Keys
        |> Seq.choose (fun (index, file) ->
            if file = Persistence.InstantFile.Event then
                Some index
            else
                None
        )
        |> Seq.sort
        |> List.ofSeq

    // Forgets every file of the instant at an index
    member _.Forget(index: int) : unit =
        for key in files.Keys do
            if fst key = index then
                (files :> IDictionary<_, _>).Remove key |> ignore

// Drains a writer over the instants, as the apps drain a game into their host,
// so that every instant is kept once it returns
let private writeAll (writer: Timeline -> Timeline) (instants: Instant list) : unit =
    instants
    |> AsyncSeq.ofSeq
    |> writer
    |> AsyncSeq.iter ignore
    |> Async.RunSynchronously

// Everything a reader finds kept, in order
let private readBack (kept: Kept) : Instant list =
    Persistence.ReadTimeline kept.Read |> played

// Two seats play a game short enough to keep in a moment, but long
// enough to rotate the seats and span several rounds
let private twoSeats: Lineup = [
    "Alice", Strategy.Random, Targeting.ChoosesRandomly
    "Bob", Strategy.HitUntilScore 25u, Targeting.ChoosesRandomly
]

let private gameOf (seed: int) : Timeline =
    Timeline.SimulateWith (Random seed) twoSeats

// ---- instants ----

[<Fact>]
let ``an instant written reads back identically`` () =
    let kept = Kept()

    // Each field the files hold, with strategies and targetings that take
    // arguments and that do not, a targeting that takes sides twice over
    // names written with escapes, a hand of each kind of card, an empty
    // hand, a firm score of zero and two partly filled decks
    let instant = {
        Event = Drew("Alice", ValueCard Card.Seven)
        Players = [
            Player.Make("Alice", Strategy.HitUntilScore 45u, 100u, [ ValueCard Card.Seven; ModifierCard Card.Double ])
            Player.Make(
                "Bob",
                Strategy.RandomWithProbability 0.25,
                55u,
                [],
                Targeting.TakesSides(
                    Some "Ann \"Bob\" \\ for",
                    Some "",
                    Targeting.TakesSides(None, Some "Carol", Targeting.PlaysSpitefully)
                )
            )
            Player.Make(
                "Carol",
                Strategy.AlwaysStands,
                0u,
                [ ActionCard Card.SecondChance ],
                Targeting.ChoosesExternally "Sage"
            )
        ]
        Deck = Deck.Full |> Map.add (ValueCard Card.Seven) 3u
        Discards = deckOf [ ValueCard Card.Twelve; ValueCard Card.Twelve ]
    }

    let written =
        Persistence.WriteInstantAsync (kept.Write 0) instant |> Async.RunSynchronously

    Assert.Equal(instant, written)
    Assert.Equal(Ok instant, Persistence.ReadInstantAsync(kept.Read 0) |> Async.RunSynchronously)

[<Fact>]
let ``an instant's event is written once the rest of it is`` () =
    let instant = gameOf 42 |> played |> List.item 3

    // Each write starts the moment it is asked for, as the page's do, and
    // notes when it starts and, a moment later, when it ends
    let log = ConcurrentQueue<string>()

    let write (file: Persistence.InstantFile) (_: string) : Async<unit> =
        log.Enqueue $"start {file.Name}"

        async {
            do! Async.Sleep 5
            log.Enqueue $"end {file.Name}"
        }

    Persistence.WriteInstantAsync write instant |> Async.RunSynchronously |> ignore

    // Its deck, discards and players have all started and ended by the time
    // its event starts, so a reader that finds the event finds the rest
    let writes = List.ofSeq log
    Assert.Equal(2 * (3 + instant.Players.Length), writes.Length)
    Assert.Equal<string list>([ "start event.txt"; "end event.txt" ], List.skip (writes.Length - 2) writes)

// ---- timelines ----

[<Fact>]
let ``an eager write has every instant kept before it yields the first, and enumerating it again writes nothing more``
    ()
    =
    let kept = Kept()

    // The whole game rather than a few instants, because this read-back is
    // where the hands of a real game are shown to survive the files
    let game = gameOf 42 |> played

    // How many instants the writer has taken from the game
    let pulls = ref 0

    let source = asyncSeq {
        for instant in game do
            pulls.Value <- pulls.Value + 1
            yield instant
    }

    let eager = Persistence.WriteTimelineEager kept.Write source

    let yielded, keptAtEachYield =
        eager
        |> AsyncSeq.map (fun instant -> instant, kept.Instants.Length)
        |> played
        |> List.unzip

    let yieldedAgain = played eager

    Assert.Equal<int list>(List.replicate game.Length game.Length, keptAtEachYield)
    Assert.Equal<Instant list>(game, yielded)
    Assert.Equal<Instant list>(game, yieldedAgain)
    // Each instant is written as it is pulled, so a second pass that
    // pulled the game again would write it all again
    Assert.Equal(game.Length, pulls.Value)
    Assert.Equal<Instant list>(game, readBack kept)

[<Fact>]
let ``a continuation appends to a persisted timeline, and a write that crashed is not read back`` () =
    let kept = Kept()
    let first = gameOf 7 |> AsyncSeq.truncate 10 |> played
    writeAll (Persistence.WriteTimelineLazy kept.Write) first

    // An edit fork appends behind the instants already kept
    let edited = { List.last first with Event = Edited "Alice" }
    writeAll (Persistence.WriteTimelineLazyFrom kept.Write first.Length) [ edited ]

    // A writer writes an instant's event once the rest of it is written, so a
    // crash part way through leaves an instant with no event
    kept.Write 11 (Persistence.InstantFile.Player 0u) "Alice"
    |> Async.RunSynchronously

    Assert.Equal<int list>([ 0..10 ], kept.Instants)
    Assert.Equal<Instant list>(first @ [ edited ], readBack kept)

// Every count from none to a whole game, each as a reader that keeps only the
// instants before it: the count is how many instants ReadTimeline reads, found
// by asking whether some 2 log2 n of them are kept rather than every one
[<Fact>]
let ``a count of the instants kept is how many ReadTimeline reads, asking about only some of them`` () =
    let kept = Kept()
    let game = gameOf 42 |> played
    writeAll (Persistence.WriteTimelineLazy kept.Write) game

    for count in 0 .. game.Length do
        let asked = ref 0

        let read (index: int) (file: Persistence.InstantFile) : Async<string option> =
            if file = Persistence.InstantFile.Event then
                asked.Value <- asked.Value + 1

            if index < count then
                kept.Read index file
            else
                async { return None }

        let counted = Persistence.CountAsync read |> Async.RunSynchronously
        let bound = 2 * int (Math.Ceiling(Math.Log2(float count + 1.0))) + 1

        Assert.Equal(count, counted)
        Assert.True(asked.Value <= bound, $"counting {count} instants asked about {asked.Value}, more than {bound}")
        Assert.Equal(count, Persistence.ReadTimeline read |> played |> List.length)

    // A write that crashed leaves an instant with no event, which is not kept
    kept.Write game.Length (Persistence.InstantFile.Player 0u) "Alice"
    |> Async.RunSynchronously

    Assert.Equal(game.Length, Persistence.CountAsync kept.Read |> Async.RunSynchronously)

// ---- zips ----

// The files an instant of two seats is kept in, in order of their names
let private twoSeatFiles: Persistence.InstantFile list = [
    Persistence.InstantFile.Deck
    Persistence.InstantFile.Discards
    Persistence.InstantFile.Event
    Persistence.InstantFile.Player 0u
    Persistence.InstantFile.Player 1u
]

// The text of a file of an instant kept
let private textOf (kept: Kept) (index: int) (file: Persistence.InstantFile) : string =
    kept.Read index file |> Async.RunSynchronously |> Option.get

[<Fact>]
let ``games zipped keep each file as it was kept, at game/index/file, and a game that cannot be read is left out`` () =
    // A whole game, the start of another, the start of one whose second
    // instant has its deck garbled, and one with nothing kept
    let whole, start, garbled, empty = Kept(), Kept(), Kept(), Kept()
    writeAll (Persistence.WriteTimelineLazy whole.Write) (gameOf 1 |> played)
    writeAll (Persistence.WriteTimelineLazy start.Write) (gameOf 2 |> AsyncSeq.truncate 10 |> played)
    writeAll (Persistence.WriteTimelineLazy garbled.Write) (gameOf 3 |> AsyncSeq.truncate 10 |> played)

    garbled.Write 1 Persistence.InstantFile.Deck "garbled\n"
    |> Async.RunSynchronously

    let games =
        Map [ "whole", whole; "start", start; "garbled", garbled; "empty", empty ]

    let bytes, unread =
        Persistence.Zip.Make (fun game -> games[game].Read) [ "whole"; "start"; "garbled"; "empty" ]
        |> Async.RunSynchronously

    let entries =
        use zip = new ZipArchive(new MemoryStream(bytes), ZipArchiveMode.Read)

        [
            for entry in zip.Entries do
                use reader = new StreamReader(entry.Open())
                entry.FullName, reader.ReadToEnd()
        ]

    // Each file of each instant of the games read, in the order the games
    // were given and then of the index and the file
    let files = [
        for game, kept in [ "whole", whole; "start", start ] do
            for index in kept.Instants do
                for file in twoSeatFiles -> $"{game}/{index}/{file.Name}", textOf kept index file
    ]

    Assert.Equal<(string * string) list>(files, entries)
    Assert.Equal<string list>([ "garbled"; "empty" ], unread)

// A zip of files, each by its path in it
let private zipOf (files: (string * string) list) : byte array =
    use stream = new MemoryStream()

    do
        use zip = new ZipArchive(stream, ZipArchiveMode.Create, true)

        for path, text in files do
            use entry = new StreamWriter(zip.CreateEntry(path).Open())
            entry.Write text

    stream.ToArray()

[<Fact>]
let ``games zipped open again as they were kept, in order of their names`` () =
    let whole, start = Kept(), Kept()
    writeAll (Persistence.WriteTimelineLazy whole.Write) (gameOf 1 |> played)
    writeAll (Persistence.WriteTimelineLazy start.Write) (gameOf 2 |> AsyncSeq.truncate 10 |> played)
    let games = Map [ "whole", whole; "start", start ]

    let zip =
        Persistence.Zip.Make (fun game -> games[game].Read) [ "whole"; "start" ]
        |> Async.RunSynchronously
        |> fst
        |> Persistence.Zip.Open(fun _ -> true)

    Assert.Equal<string list>([ "start"; "whole" ], zip.Games)

    for game, kept in [ "whole", whole; "start", start ] do
        for index in kept.Instants do
            for file in twoSeatFiles do
                Assert.Equal<string option>(
                    Some(textOf kept index file),
                    Persistence.Zip.Read zip game index file |> Async.RunSynchronously
                )

    Assert.Equal<Map<string, Result<Instant list, string>>>(
        Map [ "start", Ok(readBack start); "whole", Ok(readBack whole) ],
        Persistence.Zip.Timelines zip |> Async.RunSynchronously
    )

[<Fact>]
let ``a zip opens to the files of the games in it under any folders, passing over anything else`` () =
    let kept = Kept()
    writeAll (Persistence.WriteTimelineLazy kept.Write) (gameOf 4 |> AsyncSeq.truncate 1 |> played)

    // The files of the instant kept, each at the path given its name
    let instantAt (path: string -> string) = [ for file in twoSeatFiles -> path file.Name, textOf kept 0 file ]

    let zip =
        zipOf [
            // A game under a folder, and one written with backslashes
            yield! instantAt (fun file -> $"games/one/0/{file}")
            yield! instantAt (fun file -> $"two\\0\\{file}")
            // A folder not taken for a game's, and folders not named for an
            // instant's index as one is written
            yield! instantAt (fun file -> $"other/0/{file}")
            yield! instantAt (fun file -> $"games/one/00/{file}")
            yield! instantAt (fun file -> $"games/one/first/{file}")
            // A file not named as an instant's files are, and one not in an
            // instant's folder
            "games/one/0/notes.txt", "notes"
            "games/one/event.txt", "event"
        ]
        |> Persistence.Zip.Open(fun name -> name <> "other")

    Assert.Equal<string list>([ "one"; "two" ], zip.Games)
    Assert.Equal(2 * twoSeatFiles.Length, zip.Files.Count)

    Assert.Equal<Map<string, Result<Instant list, string>>>(
        Map [ "one", Ok(readBack kept); "two", Ok(readBack kept) ],
        Persistence.Zip.Timelines zip |> Async.RunSynchronously
    )

[<Fact>]
let ``a zip with no game in it, or a file too big to be a game's, does not open`` () =
    let refused (files: (string * string) list) =
        Assert.Throws<InvalidDataException>(fun () -> zipOf files |> Persistence.Zip.Open(fun _ -> true) |> ignore)
        |> ignore

    refused []
    refused [ "notes.txt", "notes" ]
    refused [ "one/0/event.txt", String('x', 64 * 1024 + 1) ]

[<Fact>]
let ``a game of a zip that cannot be read says why`` () =
    let kept = Kept()
    writeAll (Persistence.WriteTimelineLazy kept.Write) (gameOf 5 |> AsyncSeq.truncate 2 |> played)

    // A game whose first instant keeps no deck, and one kept from its second
    // instant on
    let zip =
        zipOf [
            for file in twoSeatFiles do
                if file <> Persistence.InstantFile.Deck then
                    $"nodeck/0/{file.Name}", textOf kept 0 file

                $"late/1/{file.Name}", textOf kept 1 file
        ]
        |> Persistence.Zip.Open(fun _ -> true)

    let timelines = Persistence.Zip.Timelines zip |> Async.RunSynchronously
    Assert.Equal<Result<Instant list, string>>(Error "The instant keeps no deck.txt", timelines["nodeck"])
    Assert.Equal<Result<Instant list, string>>(Error "no instant of it is kept", timelines["late"])

// ---- TimelineStore ----

// How long a store may take to answer, or to catch up with what is kept, before
// the test gives up on it: an agent that died or stopped ingesting would
// otherwise hang the test rather than fail it. Catching up takes a store a
// tenth of a second on its own, but seconds while the rest of the suite keeps
// every core busy, so the patience is generous
let private patience = TimeSpan.FromSeconds 30.0

let private answered (question: Async<'T>) : 'T =
    Async.RunSynchronously(question, int patience.TotalMilliseconds)

// Asks the store for its count, completion and round ends every millisecond
// until they satisfy isReady
let private awaitSnapshot
    (store: Persistence.TimelineStore)
    (isReady: Persistence.Snapshot -> bool)
    : Persistence.Snapshot =
    let clock = Stopwatch.StartNew()

    let rec poll () =
        let snapshot = answered store.Snapshot

        if isReady snapshot then
            snapshot
        elif clock.Elapsed > patience then
            failwith $"the store stopped at %A{snapshot}"
        else
            Thread.Sleep 1
            poll ()

    poll ()

[<Fact>]
let ``a store over a written game knows every instant, where each round ends, and that the game is over`` () =
    let kept = Kept()
    let game = gameOf 42 |> played
    writeAll (Persistence.WriteTimelineLazy kept.Write) game

    // A cache of two instants is small enough that the reads below miss
    // it, evict from it and hit it in turn
    use store =
        new Persistence.TimelineStore(
            kept.Read,
            ingestDelayMilliseconds = 0L,
            cacheCapacity = 2,
            emitPlayersInSeatedOrder = true
        )

    let snapshot = awaitSnapshot store _.IsComplete

    let roundEndedAt =
        game
        |> List.indexed
        |> List.filter (fun (_, instant) -> instant.Event.IsRoundEnded)
        |> List.map fst

    Assert.Equal(game.Length, snapshot.Count)
    Assert.Equal<int list>(roundEndedAt, snapshot.RoundEnds)

    // An instant is stored with the next player to act first, and the
    // store hands it out with everyone in the order the TableSeated
    // instant seated them instead
    let seating = game.Head.Players |> List.map _.Name

    let seated (instant: Instant) : Instant = {
        instant with
            Players =
                instant.Players
                |> List.sortBy (fun player -> List.findIndex ((=) player.Name) seating)
    }

    // Ingestion leaves the last two instants in the cache. With room for
    // two, the second read of 5 comes straight after 1 and is served from
    // the cache, while 0, 30 and the newest instant have been evicted by
    // the time each is read, so they are read again
    let reads = [ 0; 5; 1; 5; 30; 0; game.Length - 1 ]

    Assert.True(
        reads |> List.exists (fun index -> game[index] <> seated game[index]),
        "every instant read was stored in seated order, so the seating is never applied: pick other indices"
    )

    Assert.Equal<Result<Instant, exn> list>(
        reads |> List.map (fun index -> Ok(seated game[index])),
        reads |> List.map (store.Read >> answered)
    )

    // The newest instant is at Length - 1, so nothing is kept at Length
    match answered (store.Read game.Length) with
    | Ok instant -> failwith $"read {instant.Event} past the end of the game"
    | Error error -> Assert.IsType<FileNotFoundException>(error) |> ignore

    // A read that fails must not take the agent down with it, or every
    // later question would go unanswered
    Assert.Equal(snapshot, answered store.Snapshot)

[<Fact>]
let ``a store tails a timeline that is still being written`` () =
    let kept = Kept()
    let game = gameOf 42 |> played

    // As in the apps, the store opens before anything of the game is
    // kept, and the writer goes one instant at a time
    use store = new Persistence.TimelineStore(kept.Read, ingestDelayMilliseconds = 0L)

    let afterEachWrite =
        Persistence.WriteTimelineLazy kept.Write (AsyncSeq.ofSeq game)
        |> AsyncSeq.mapi (fun index _ ->
            let snapshot = awaitSnapshot store (fun snapshot -> int64 snapshot.Count > index)
            snapshot.Count, snapshot.IsComplete
        )
        |> played

    // The game is over only at its last instant, the RoundEnded that ends
    // it, and every RoundEnded before that one leaves the game open
    let expected = [ for count in 1 .. game.Length -> count, (count = game.Length) ]

    Assert.Equal<(int * bool) list>(expected, afterEachWrite)

// At a pace of a minute, the store would not look for even the first instant
// before the test gives up on it, so all it takes in is the backlog it is told
// to catch up on, and nothing past it
[<Fact>]
let ``a store takes in a backlog it is told to catch up on at once, and keeps its pace past it`` () =
    let kept = Kept()
    let game = gameOf 42 |> played
    writeAll (Persistence.WriteTimelineLazy kept.Write) game

    use store =
        new Persistence.TimelineStore(kept.Read, ingestDelayMilliseconds = 60_000L)

    store.CatchUp 10
    Assert.Equal(10, (awaitSnapshot store (fun snapshot -> snapshot.Count >= 10)).Count)

    Thread.Sleep 200
    Assert.Equal(10, (answered store.Snapshot).Count)

[<Fact>]
let ``a store that reads an instant before ingesting it still caches the instants it used most recently`` () =
    let kept = Kept()
    let game = gameOf 42 |> AsyncSeq.truncate 3 |> played

    // Instant 0 is written last, so the store cannot ingest anything until
    // it has read instant 1, and ingesting then remembers instant 1 a
    // second time
    writeAll (Persistence.WriteTimelineLazyFrom kept.Write 1) game.Tail

    use store =
        new Persistence.TimelineStore(kept.Read, ingestDelayMilliseconds = 0L, cacheCapacity = 2)

    Assert.Equal(Ok game[1], answered (store.Read 1))

    writeAll (Persistence.WriteTimelineLazyFrom kept.Write 0) [ game.Head ]
    awaitSnapshot store (fun snapshot -> snapshot.Count = game.Length) |> ignore

    // With the instants forgotten, only the cache can answer. Ingesting 1
    // again made it more recently used than 0, so ingesting 2 evicted 0
    // rather than 1
    for index in 0..2 do
        kept.Forget index

    Assert.Equal<Result<Instant, exn> list>(
        [ Ok game[1]; Ok game[2] ],
        [ answered (store.Read 1); answered (store.Read 2) ]
    )

    match answered (store.Read 0) with
    | Ok instant -> failwith $"read {instant.Event} from a cache that should have evicted it"
    | Error error -> Assert.IsType<FileNotFoundException>(error) |> ignore

[<Fact>]
let ``a store over storage that throws asks again whether an instant exists and reports one it cannot read`` () =
    let game = gameOf 42 |> played

    let roundEndedAt =
        game
        |> List.indexed
        |> List.filter (fun (_, instant) -> instant.Event.IsRoundEnded)
        |> List.map fst

    let kept = Kept()
    writeAll (Persistence.WriteTimelineLazy kept.Write) game

    // Asked whether the first round's end exists, the storage throws once,
    // and reading the instant after the opening one always throws
    let hasThrown = ref false

    let readFile (index: int) (file: Persistence.InstantFile) : Async<string option> = async {
        if
            index = roundEndedAt.Head
            && file = Persistence.InstantFile.Event
            && not hasThrown.Value
        then
            hasThrown.Value <- true
            failwith "the storage went away"

        if index = 1 && file <> Persistence.InstantFile.Event then
            failwith "a torn instant"

        return! kept.Read index file
    }

    use store = new Persistence.TimelineStore(readFile, ingestDelayMilliseconds = 0L)

    // Had the store skipped the first round's end as unreadable rather than
    // asking again, it would be missing from the round ends
    let snapshot = awaitSnapshot store _.IsComplete

    Assert.True(hasThrown.Value)
    Assert.Equal(game.Length, snapshot.Count)
    Assert.Equal<int list>(roundEndedAt, snapshot.RoundEnds)

    match answered (store.Read 1) with
    | Ok instant -> failwith $"read {instant.Event} through a read that throws"
    | Error error -> Assert.Equal("a torn instant", error.Message)

    Assert.Equal(Ok game[2], answered (store.Read 2))

[<Fact>]
let ``round navigation counts a RoundEnded in the round it closes and moves strictly past the cursor`` () =
    // Rounds end at instants 4 and 9, and 12 is the newest instant known
    let snapshot: Persistence.Snapshot = { Count = 13; IsComplete = false; RoundEnds = [ 4; 9 ] }

    // A RoundEnded is the last instant of its round, and the next round starts
    // on the instant after it
    Assert.Equal<int list>([ 1; 1; 2; 2; 3 ], [ 0; 4; 5; 9; 10 ] |> List.map snapshot.RoundOf)

    // Forward from a RoundEnded goes on to the next one rather than staying
    // put, and past the last one it stops at the newest instant
    Assert.Equal<int list>([ 4; 9; 12; 12 ], [ 0; 4; 9; 11 ] |> List.map snapshot.NextRoundEnded)

    // Back from a RoundEnded goes on to the one before it, and before the
    // first one it stops at the start of the timeline
    Assert.Equal<int list>([ 9; 4; 0; 0 ], [ 10; 9; 4; 2 ] |> List.map snapshot.PrevRoundEnded)
