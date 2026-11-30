module public BrowserHost

open System
open System.Runtime.InteropServices.JavaScript
open System.Threading.Tasks

open FSharp.Control

open Flip7

// The page's terminal (wwwroot/terminal.js) and storage (wwwroot/storage.js),
// bound the way the code that C#'s [<JSImport>] generator writes does, since
// F# cannot run the generator. A binding's types are its result's and then its
// arguments'
let private bind (name: string) (types: JSMarshalerType list) =
    lazy (JSFunctionBinding.BindJSFunction($"globalThis.flip7.{name}", null, ReadOnlySpan(Array.ofList types)))

let private show = bind "show" [ JSMarshalerType.Discard; JSMarshalerType.String ]

let private nextKey = bind "nextKey" [ JSMarshalerType.Task JSMarshalerType.String ]

let private games = bind "games" [ JSMarshalerType.Task JSMarshalerType.String ]

let private exists =
    bind "exists" [
        JSMarshalerType.Task JSMarshalerType.Boolean
        JSMarshalerType.String
        JSMarshalerType.Int32
    ]

let private read =
    bind "read" [
        JSMarshalerType.Task JSMarshalerType.String
        JSMarshalerType.String
        JSMarshalerType.Int32
    ]

let private keep =
    bind "keep" [
        JSMarshalerType.Task()
        JSMarshalerType.String
        JSMarshalerType.Int32
        JSMarshalerType.String
    ]

let private boolean =
    JSMarshalerArgument.ArgumentToManagedCallback<bool>
        (fun (argument: byref<JSMarshalerArgument>) (value: byref<bool>) -> argument.ToManaged(&value))

let private text =
    JSMarshalerArgument.ArgumentToManagedCallback<string>
        (fun (argument: byref<JSMarshalerArgument>) (value: byref<string>) -> argument.ToManaged(&value))

// Calls a binding with the strings and ints given, in order, and hands back
// what it returned
let private call (binding: Lazy<JSFunctionBinding>) (values: Choice<string, int> list) : JSMarshalerArgument =
    let arguments = Span(Array.zeroCreate<JSMarshalerArgument>(2 + values.Length))
    arguments[0].Initialize()
    arguments[1].Initialize()

    for index, value in List.indexed values do
        match value with
        | Choice1Of2 text -> arguments[2 + index].ToJS text
        | Choice2Of2 number -> arguments[2 + index].ToJS number

    JSFunctionBinding.InvokeJS(binding.Value, arguments)
    arguments[1]

// The task a promise a binding returned settles, with what it resolves to
let private settled (marshaler: JSMarshalerArgument.ArgumentToManagedCallback<'T>) (promise: JSMarshalerArgument) =
    let mutable promise = promise
    let mutable task: Task<'T> = null
    promise.ToManaged(&task, marshaler)
    task

let private settledEmpty (promise: JSMarshalerArgument) : Task =
    let mutable promise = promise
    let mutable task: Task = null
    promise.ToManaged(&task)
    task

// An instant as one text: each of the files Persistence keeps it as, a line
// with its name and number of lines, then its lines
let private textOf (instant: Instant) : string =
    Persistence.InstantFiles instant
    |> List.collect (fun (name, lines) -> $"{name} {lines.Length}" :: List.ofArray lines)
    |> String.concat "\n"

let private instantOf (text: string) : Instant =
    let lines = text.Split '\n'

    let rec files (at: int) (found: Map<string, string array>) =
        if at >= lines.Length then
            found
        else
            let space = lines[at].LastIndexOf ' '
            let name = lines[at].Substring(0, space)
            let count = int (lines[at].Substring(space + 1))
            files (at + 1 + count) (Map.add name lines[at + 1 .. at + count] found)

    Persistence.InstantOfFiles(files 0 Map.empty)

let mutable private listener: Mvu.Key -> unit = ignore

// Asks the page for every key press, one after another for as long as it is
// open, and hands each to whichever program is listening. The page keeps them
// until asked rather than calling in (see terminal.js)
let private keys =
    lazy
        async {
            while true do
                let! pressed = call nextKey [] |> settled text |> Async.AwaitTask
                let values = pressed.Split ' ' |> Array.map int

                listener {
                    Key = enum values[0]
                    KeyChar = char values[1]
                    Modifiers = enum values[2]
                }
        }
        |> Async.Start

/// The page: frames are drawn on its canvas, keys are read from it, and games
/// are kept in IndexedDB, where every tab of the site reads them
let public host: Mvu.Host = {
    Show = fun frame -> call show [ Choice1Of2 frame ] |> ignore
    Listen =
        fun post ->
            listener <- post
            keys.Force()

            {
                new IDisposable with
                    member _.Dispose() = listener <- ignore
            }
    Games = async {
        let! names = call games [] |> settled text |> Async.AwaitTask
        return names.Split('\n', StringSplitOptions.RemoveEmptyEntries) |> List.ofArray
    }
    Exists =
        fun game index ->
            call exists [ Choice1Of2 game; Choice2Of2 index ]
            |> settled boolean
            |> Async.AwaitTask
    Read =
        fun game index -> async {
            try
                let! instant =
                    call read [ Choice1Of2 game; Choice2Of2 index ]
                    |> settled text
                    |> Async.AwaitTask
                return Ok(instantOf instant)
            with error ->
                return Error error
        }
    Keep =
        fun game index timeline ->
            timeline
            |> AsyncSeq.mapiAsync (fun offset instant -> async {
                do!
                    call keep [ Choice1Of2 game; Choice2Of2(index + int offset); Choice1Of2(textOf instant) ]
                    |> settledEmpty
                    |> Async.AwaitTask

                return instant
            })
}
