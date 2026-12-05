/// What calling the functions main.ts puts on globalThis.flip7 takes. F# cannot
/// run the generator that writes how a C# [<JSImport>] call reaches JavaScript,
/// so BrowserDisplay, BrowserPersistence, BrowserDownloads and BrowserUploads
/// call them as the code it writes does: each function is bound once, by its
/// name and the types of its result and then its arguments, and called with a
/// slot for what it throws, one for what it returns, and one for each of its
/// arguments, in that order
module public BrowserBindings

open System
open System.Collections.Concurrent
open System.Runtime.CompilerServices
open System.Runtime.InteropServices.JavaScript
open System.Threading.Tasks

// The JavaScript type an argument of a .NET type crosses as: text, a whole
// number, true or false, or bytes, which cross as a Uint8Array copied out of
// the runtime's memory
let private argumentType (type': Type) : JSMarshalerType =
    if type' = typeof<string> then
        JSMarshalerType.String
    elif type' = typeof<int> then
        JSMarshalerType.Int32
    elif type' = typeof<bool> then
        JSMarshalerType.Boolean
    elif type' = typeof<byte array> then
        JSMarshalerType.Array JSMarshalerType.Byte
    else
        invalidArg
            (nameof type')
            $"A function is called with text, whole numbers, true or false, or bytes, not {type'.Name}"

// The JavaScript type a result of a .NET type crosses as: nothing, text, a
// whole number, true or false, or a promise of nothing, text, a whole number or
// true or false
let private resultType (type': Type) : JSMarshalerType =
    if type' = typeof<unit> then
        JSMarshalerType.Discard
    elif type' = typeof<string> then
        JSMarshalerType.String
    elif type' = typeof<int> then
        JSMarshalerType.Int32
    elif type' = typeof<bool> then
        JSMarshalerType.Boolean
    elif type' = typeof<Task> then
        JSMarshalerType.Task()
    elif type' = typeof<Task<string>> then
        JSMarshalerType.Task JSMarshalerType.String
    elif type' = typeof<Task<int>> then
        JSMarshalerType.Task JSMarshalerType.Int32
    elif type' = typeof<Task<bool>> then
        JSMarshalerType.Task JSMarshalerType.Boolean
    else
        invalidArg
            (nameof type')
            $"A function returns nothing, string, int, bool, Task, Task<string>, Task<int>, or Task<bool>, not {type'.Name}"

// Every function called so far, bound, by its name. Functions are called from
// every thread, so the map is a concurrent one
let private bound = ConcurrentDictionary<string, JSFunctionBinding>()

// Reads what a promise resolved to as text, which is null when it resolved to
// null
let private asText =
    JSMarshalerArgument.ArgumentToManagedCallback<string>(fun slot text -> slot.ToManaged(&text))

let private asNumber =
    JSMarshalerArgument.ArgumentToManagedCallback<int>(fun slot number -> slot.ToManaged(&number))

let private asTruth =
    JSMarshalerArgument.ArgumentToManagedCallback<bool>(fun slot truth -> slot.ToManaged(&truth))

/// A function on globalThis.flip7, by its name, as an F# function of the types
/// it is given: its arguments are none (unit), one, or a tuple of them, each
/// text (string), a whole number (int), true or false (bool), or bytes (byte
/// array), which arrive as a Uint8Array of their own, and its result is nothing
/// (unit), text (string), a whole number (int), true or false (bool), a promise
/// of nothing (Task), a promise of text (Task<string>), which is null when it
/// resolves to null, or a promise of a whole number (Task<int>) or of true or
/// false (Task<bool>). It is bound the first time it is called
let public Bind<'Arguments, 'Result> (name: string) : 'Arguments -> 'Result =
    let isTuple = typeof<ITuple>.IsAssignableFrom typeof<'Arguments>

    let arguments =
        if typeof<'Arguments> = typeof<unit> then [||]
        elif isTuple then typeof<'Arguments>.GetGenericArguments()
        else [| typeof<'Arguments> |]

    let types =
        Array.append [| resultType typeof<'Result> |] (Array.map argumentType arguments)

    fun (values: 'Arguments) ->
        let function' =
            bound.GetOrAdd(
                name,
                fun name -> JSFunctionBinding.BindJSFunction($"globalThis.flip7.{name}", null, ReadOnlySpan types)
            )

        let slots = Span(Array.zeroCreate<JSMarshalerArgument>(2 + arguments.Length))
        slots[0].Initialize()
        slots[1].Initialize()

        for index in 0 .. arguments.Length - 1 do
            let value =
                if isTuple then
                    (box values :?> ITuple)[index]
                else
                    box values

            if arguments[index] = typeof<string> then
                slots[2 + index].ToJS(unbox<string> value)
            elif arguments[index] = typeof<bool> then
                slots[2 + index].ToJS(unbox<bool> value)
            elif arguments[index] = typeof<byte array> then
                slots[2 + index].ToJS(unbox<byte array> value)
            else
                slots[2 + index].ToJS(unbox<int> value)

        JSFunctionBinding.InvokeJS(function', slots)

        if typeof<'Result> = typeof<string> then
            let mutable text: string = null
            slots[1].ToManaged(&text)
            unbox<'Result>(box text)
        elif typeof<'Result> = typeof<int> then
            let mutable number: int = 0
            slots[1].ToManaged(&number)
            unbox<'Result>(box number)
        elif typeof<'Result> = typeof<bool> then
            let mutable truth: bool = false
            slots[1].ToManaged(&truth)
            unbox<'Result>(box truth)
        elif typeof<'Result> = typeof<Task> then
            let mutable settled: Task = null
            slots[1].ToManaged(&settled)
            unbox<'Result>(box settled)
        elif typeof<'Result> = typeof<Task<string>> then
            let mutable text: Task<string> = null
            slots[1].ToManaged(&text, asText)
            unbox<'Result>(box text)
        elif typeof<'Result> = typeof<Task<int>> then
            let mutable number: Task<int> = null
            slots[1].ToManaged(&number, asNumber)
            unbox<'Result>(box number)
        elif typeof<'Result> = typeof<Task<bool>> then
            let mutable truth: Task<bool> = null
            slots[1].ToManaged(&truth, asTruth)
            unbox<'Result>(box truth)
        else
            Unchecked.defaultof<'Result>
