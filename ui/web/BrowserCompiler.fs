/// Compiles strategy files in the page. The compiler is downloaded the first
/// time a file is compiled, and every compile loads it afresh, from the bytes
/// downloaded, with an FSharp.Core of its own, into a load context of its own
/// that goes once the compile is done. The page's interpreter (.NET 11,
/// multithreaded) optimizes a method once it has run often enough, and
/// optimizing the compiler's busiest ones hangs the third compile in a page
/// every time, while a fresh copy of the compiler never runs any of them often
/// enough to be optimized. The FSharp.Core it gets is a copy of the page's
/// own, whose IL the page keeps for it (see WasmStripILAfterAOT in the
/// project), so that nothing the compiler runs carries over from one compile
/// to the next
module public BrowserCompiler

open System
open System.IO
open System.Net.Http
open System.Reflection
open System.Runtime.Loader
open System.Text.Json
open System.Threading.Tasks

// Where the page keeps the assemblies the compiler is loaded from, as a JSON
// object of each one's URL by its name
let private compilerFiles: unit -> Task<string> =
    BrowserBindings.Bind "compilerFiles"

// The assemblies the compiler is loaded from, by name, once downloaded: the
// compiler, the F# compiler service and FSharp.Core, as the page keeps them
let private downloads: Lazy<Task<Map<string, byte array>>> =
    lazy
        (task {
            let! json = compilerFiles ()

            let files =
                use urls = JsonDocument.Parse json
                [
                    for file in urls.RootElement.EnumerateObject() -> file.Name, file.Value.GetString()
                ]

            use http = new HttpClient()

            let! downloaded =
                files
                |> List.map (fun (name, url) -> task {
                    let! bytes = http.GetByteArrayAsync url
                    return name, bytes
                })
                |> Task.WhenAll

            return Map.ofArray downloaded
        })

/// Compiles a strategy file, by the name it goes by and its source, with a copy
/// of the compiler of its own: the bytes of the assembly it makes, or what the
/// compiler said is wrong
let public Compile (name: string) (source: string) : Async<Result<byte array, string list>> = async {
    let! assemblies = downloads.Force() |> Async.Await

    let context = {
        new AssemblyLoadContext($"compiler for {name}", true) with
            override this.Load(assembly: AssemblyName) =
                match assemblies |> Map.tryFind assembly.Name with
                | Some bytes -> this.LoadFromStream(new MemoryStream(bytes))
                | None -> null
    }

    try
        do! Async.SwitchToThreadPool()

        let compile =
            context
                .LoadFromAssemblyName(AssemblyName "Flip7.UI.Compiler")
                .GetType("StrategyCompiler")
                .GetMethod("Compile")

        match compile.Invoke(null, [| box name; box source |]) :?> byte array * string array with
        | assembly, [||] -> return Ok assembly
        | _, said -> return Error(List.ofArray said)
    finally
        context.Unload()
}
