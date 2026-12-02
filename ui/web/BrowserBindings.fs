/// What calling the functions main.ts puts on globalThis.flip7 takes. F# cannot
/// run the generator that writes how a C# [<JSImport>] call reaches JavaScript,
/// so BrowserDisplay and BrowserPersistence call them as the code it writes
/// does: each function is bound once, by its name and the types of its result
/// and then its arguments, and called with a slot for what it throws, one for
/// what it returns, and one for each of its arguments, in that order
module public BrowserBindings

open System
open System.Collections.Concurrent
open System.Runtime.CompilerServices
open System.Runtime.InteropServices.JavaScript
open System.Threading.Tasks

// The JavaScript type an argument of a .NET type crosses as: text or a whole
// number
let private argumentType (type': Type) : JSMarshalerType =
    if type' = typeof<string> then
        JSMarshalerType.String
    elif type' = typeof<int> then
        JSMarshalerType.Int32
    else
        invalidArg (nameof type') $"A function is called with text or whole numbers, not {type'.Name}"

// The JavaScript type a result of a .NET type crosses as: nothing, a promise of
// nothing, or a promise of text
let private resultType (type': Type) : JSMarshalerType =
    if type' = typeof<unit> then
        JSMarshalerType.Discard
    elif type' = typeof<Task> then
        JSMarshalerType.Task()
    elif type' = typeof<Task<string>> then
        JSMarshalerType.Task JSMarshalerType.String
    elif type' = typeof<Task<int>> then
        JSMarshalerType.Task JSMarshalerType.Int32
    else
        invalidArg (nameof type') $"A function returns nothing, Task,  Task<string>, or Task<int>, not {type'.Name}"

// Every function called so far, bound, by its name. Functions are called from
// every thread, so the map is a concurrent one
let private bound = ConcurrentDictionary<string, JSFunctionBinding>()

// Reads what a promise resolved to as text, which is null when it resolved to
// null
let private asText =
    JSMarshalerArgument.ArgumentToManagedCallback<string>(fun slot text -> slot.ToManaged(&text))

let private asNumber =
    JSMarshalerArgument.ArgumentToManagedCallback<int>(fun slot number -> slot.ToManaged(&number))

/// A function on globalThis.flip7, by its name, as an F# function of the types
/// it is given: its arguments are none (unit), one, or a tuple of them, each
/// text or a whole number, and its result is nothing (unit), a promise of
/// nothing (Task), or a promise of text (Task<string>), which is null when it
/// resolves to null. It is bound the first time it is called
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
            else
                slots[2 + index].ToJS(unbox<int> value)

        JSFunctionBinding.InvokeJS(function', slots)

        if typeof<'Result> = typeof<Task<string>> then
            let mutable text: Task<string> = null
            slots[1].ToManaged(&text, asText)
            unbox<'Result>(box text)
        elif typeof<'Result> = typeof<Task<int>> then
            let mutable number: Task<int> = null
            slots[1].ToManaged(&number, asNumber)
            unbox<'Result>(box number)
        elif typeof<'Result> = typeof<Task> then
            let mutable settled: Task = null
            slots[1].ToManaged(&settled)
            unbox<'Result>(box settled)
        else
            Unchecked.defaultof<'Result>
