/// Compiles strategy files with the compiler the app carries, in the app itself
module public ConsoleCompiler

/// Compiles a strategy file, by the name it goes by and its source, on a thread
/// of the pool, since a compile takes a while: the bytes of the assembly it
/// makes, or what the compiler said is wrong
let public Compile (name: string) (source: string) : Async<Result<byte array, string list>> = async {
    do! Async.SwitchToThreadPool()

    match StrategyCompiler.Compile name source with
    | assembly, [||] -> return Ok assembly
    | _, said -> return Error(List.ofArray said)
}
