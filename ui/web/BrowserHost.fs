module public BrowserHost

open System
open System.Collections.Generic
open System.Runtime.InteropServices.JavaScript

open FSharp.Control

open Flip7

// The page's terminal (wwwroot/terminal.js), bound the way the code that C#'s
// [<JSImport>] generator writes does, since F# cannot run the generator
let private show =
    lazy
        JSFunctionBinding.BindJSFunction(
            "globalThis.flip7.show",
            null,
            ReadOnlySpan [| JSMarshalerType.Discard; JSMarshalerType.String |]
        )

let private listen =
    lazy
        JSFunctionBinding.BindJSFunction(
            "globalThis.flip7.listen",
            null,
            ReadOnlySpan [|
                JSMarshalerType.Discard
                JSMarshalerType.Action(JSMarshalerType.Int32, JSMarshalerType.Int32, JSMarshalerType.Int32)
            |]
        )

let private int32 =
    JSMarshalerArgument.ArgumentToManagedCallback<int>(fun (argument: byref<JSMarshalerArgument>) (value: byref<int>) ->
        argument.ToManaged(&value)
    )

let mutable private listener: Mvu.Key -> unit = ignore

// The page reports every key press for as long as it is open, to whichever
// program is listening
let private keys =
    lazy
        let onKey (key: int) (keyChar: int) (modifiers: int) =
            listener {
                Key = enum key
                KeyChar = char keyChar
                Modifiers = enum modifiers
            }

        let arguments = Span(Array.zeroCreate<JSMarshalerArgument> 3)
        arguments[0].Initialize()
        arguments[1].Initialize()
        arguments[2].ToJS<int, int, int>(Action<int, int, int> onKey, int32, int32, int32)
        JSFunctionBinding.InvokeJS(listen.Value, arguments)

// Games are kept for as long as the page is open
let private games = Dictionary<string, ResizeArray<Instant>>()

/// The page: frames are drawn on its canvas, keys are read from it, and games
/// are kept in memory
let public host: Mvu.Host = {
    Show =
        fun frame ->
            let arguments = Span(Array.zeroCreate<JSMarshalerArgument> 3)
            arguments[0].Initialize()
            arguments[1].Initialize()
            arguments[2].ToJS frame
            JSFunctionBinding.InvokeJS(show.Value, arguments)
    Listen =
        fun post ->
            listener <- post
            keys.Force()

            {
                new IDisposable with
                    member _.Dispose() = listener <- ignore
            }
    Games = async { return lock games (fun () -> games.Keys |> Seq.sort |> List.ofSeq) }
    Exists =
        fun game index -> async {
            return
                lock
                    games
                    (fun () ->
                        match games.TryGetValue game with
                        | true, instants -> index < instants.Count
                        | false, _ -> false
                    )
        }
    Read =
        fun game index -> async {
            return
                lock
                    games
                    (fun () ->
                        match games.TryGetValue game with
                        | true, instants when index < instants.Count -> Ok instants[index]
                        | _ ->
                            Error(ArgumentOutOfRangeException(nameof index, $"{game} keeps no instant {index}") :> exn)
                    )
        }
    Keep =
        fun game index timeline ->
            timeline
            |> AsyncSeq.mapi (fun offset instant ->
                lock
                    games
                    (fun () ->
                        let instants =
                            match games.TryGetValue game with
                            | true, instants -> instants
                            | false, _ ->
                                let instants = ResizeArray()
                                games[game] <- instants
                                instants

                        let at = index + int offset

                        if at < instants.Count then
                            instants[at] <- instant
                        else
                            instants.Add instant
                    )

                instant
            )
}
