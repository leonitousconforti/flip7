/// Compiles an F# strategy file entirely in memory: the file and everything it
/// compiles against reach the compiler as bytes, and the assembly the compiler
/// writes comes back as bytes, so nothing touches a disk, which a browser does
/// not have. A file defines hitOrStand, a System.Random ->
/// Strategy.HitOrStandDecider, at its top level, and may define target, a
/// System.Random -> Strategy.TargetDecider, there too. A module the compiler
/// takes after the file checks that each is what it should be, so a wrong one
/// is an error at a line rather than a failed cast, and holds them under names
/// the loader looks for.
module public StrategyCompiler

open System
open System.Collections.Concurrent
open System.IO
open System.Reflection
open System.Text
open System.Text.RegularExpressions

open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.Diagnostics
open FSharp.Compiler.IO

/// The module the compiler takes after a strategy file, which holds the file's
/// hitOrStand and, when it aims, its target
[<Literal>]
let public Harness = "Flip7Strategy"

// Where the compiler reads and writes: a path nothing on disk can be at
[<Literal>]
let private Root = "/flip7-strategy/"

// What a strategy file is compiled as, whatever its author called it, so that
// the module the file makes has a name the harness can always write
[<Literal>]
let private Script = "Flip7StrategyFile"

// The references this assembly carries, by their file names, read once
let private references: Lazy<(string * byte array) list> =
    lazy
        (let assembly = Assembly.GetExecutingAssembly()

         [
             for name in assembly.GetManifestResourceNames() do
                 if name.StartsWith("references/", StringComparison.Ordinal) then
                     use stream = assembly.GetManifestResourceStream name
                     use bytes = new MemoryStream()
                     stream.CopyTo bytes
                     name.Substring "references/".Length, bytes.ToArray()
         ])

// A stream that hands over what was written to it once the compiler closes it
type private Captured(written: byte array -> unit) =
    inherit MemoryStream()
    let mutable closed = false

    override this.Dispose(disposing: bool) =
        if disposing && not closed then
            closed <- true
            written (this.ToArray())

        base.Dispose disposing

// The compiler's file system: every file under the root in memory, and
// anything else as the default reaches it
type private MemoryFileSystem(files: ConcurrentDictionary<string, byte array>) =
    inherit DefaultFileSystem()

    let inside (path: string) =
        path.StartsWith(Root, StringComparison.Ordinal)

    override _.FileExistsShim(path: string) =
        if inside path then
            files.ContainsKey path
        else
            base.FileExistsShim path

    override _.OpenFileForReadShim(path: string, ?useMemoryMappedFile: bool, ?shouldShadowCopy: bool) : Stream =
        if inside path then
            match files.TryGetValue path with
            | true, bytes -> new MemoryStream(bytes, false) :> Stream
            | _ -> raise (FileNotFoundException(path))
        else
            base.OpenFileForReadShim(
                path,
                ?useMemoryMappedFile = useMemoryMappedFile,
                ?shouldShadowCopy = shouldShadowCopy
            )

    override _.OpenFileForWriteShim
        (path: string, ?fileMode: FileMode, ?fileAccess: FileAccess, ?fileShare: FileShare)
        : Stream
        =
        if inside path then
            new Captured(fun bytes -> files[path] <- bytes) :> Stream
        else
            base.OpenFileForWriteShim(path, ?fileMode = fileMode, ?fileAccess = fileAccess, ?fileShare = fileShare)

    // Files in memory never change, so the compiler may keep what it read of
    // them
    override _.GetLastWriteTimeShim(path: string) =
        if inside path then
            DateTime.UnixEpoch
        else
            base.GetLastWriteTimeShim path

    override _.GetCreationTimeShim(path: string) =
        if inside path then
            DateTime.UnixEpoch
        else
            base.GetCreationTimeShim path

    override _.DirectoryExistsShim(path: string) =
        inside path || base.DirectoryExistsShim path

    override _.DirectoryCreateShim(path: string) =
        if inside path then path else base.DirectoryCreateShim path

    override _.IsStableFileHeuristic(path: string) =
        inside path || base.IsStableFileHeuristic path

// Whether a file defines target at its top level, where a declaration starts
// its line
let private aims (source: string) : bool =
    Regex.IsMatch(source, @"^let\s+(?:rec\s+)?target\b", RegexOptions.Multiline)

// The harness: hitOrStand on its second line and, when the file aims, target
// on its third, each with the type it has to have
let private harness (aims: bool) : string =
    [
        $"module {Harness}"
        $"let hitOrStand : System.Random -> Flip7.Strategy.HitOrStandDecider = {Script}.hitOrStand"
        if aims then
            $"let target : System.Random -> Flip7.Strategy.TargetDecider = {Script}.target"
    ]
    |> String.concat "\n"

// What the compiler said is wrong, where it is in the file as its author named
// it, or of the value the harness found wrong
let private said (name: string) (diagnostic: FSharpDiagnostic) : string =
    match Path.GetFileName diagnostic.FileName with
    | file when file = Script + ".fsx" ->
        $"{name}({diagnostic.StartLine},{diagnostic.StartColumn + 1}): {diagnostic.Message}"
    | "Harness.fs" ->
        let value = if diagnostic.StartLine = 2 then "hitOrStand" else "target"

        // FS0039: the value is not defined
        if diagnostic.ErrorNumber = 39 then
            $"{name}: defines no {value} at its top level"
        else
            $"{name}: {value} is not what a strategy needs. {diagnostic.Message}"
    | _ -> $"{name}: {diagnostic.Message}"

// The compiler, kept so that later compiles reuse what it has read
let private checker = lazy (FSharpChecker.Create())

// The compiler's file system is global, so compiles take turns
let private compiling = obj ()

/// Compiles a strategy file, by the name it is shown under and its source: the
/// bytes of the assembly it makes, with no errors, or what the compiler said is
/// wrong, each where it is in the file. It takes and gives plain .NET values
/// alone, since the browser calls it from a load context of its own, which has
/// an FSharp.Core of its own
let public Compile (name: string) (source: string) : byte array * string array =
    lock
        compiling
        (fun () ->
            let files = ConcurrentDictionary<string, byte array>()

            for file, bytes in references.Value do
                files[Root + "refs/" + file] <- bytes

            let script = Root + "src/" + Script + ".fsx"
            let check = Root + "src/Harness.fs"
            let output = Root + "out/" + Script + ".dll"
            files[script] <- Encoding.UTF8.GetBytes source
            files[check] <- Encoding.UTF8.GetBytes(harness (aims source))

            let arguments = [|
                "fsc.exe"
                "-o:" + output
                "--target:library"
                "--noframework"
                "--nocopyfsharpcore"
                "--targetprofile:netcore"
                "--simpleresolution"
                "--debug-"
                "--optimize+"
                "--deterministic+"
                yield! references.Value |> List.map (fun (file, _) -> "-r:" + Root + "refs/" + file)
                script
                check
            |]

            let previous = FileSystemAutoOpens.FileSystem
            FileSystemAutoOpens.FileSystem <- MemoryFileSystem files

            try
                let diagnostics, failure = checker.Value.Compile arguments |> Async.RunSynchronously

                let errors =
                    diagnostics
                    |> Array.filter (fun diagnostic -> diagnostic.Severity = FSharpDiagnosticSeverity.Error)
                    |> Array.map (said name)

                match files.TryGetValue output, errors, failure with
                | (true, assembly), [||], None -> assembly, [||]
                | _, [||], Some failure -> [||], [| $"{name}: {failure.Message}" |]
                | _, [||], None -> [||], [| $"{name}: the compiler made no assembly and said nothing" |]
                | _, errors, _ -> [||], errors
            finally
                FileSystemAutoOpens.FileSystem <- previous
        )
