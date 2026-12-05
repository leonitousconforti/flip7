import type { RuntimeAPI } from "dotnet";

// The runtime the page started, whose configuration lists where the page keeps
// each assembly
let runtime: RuntimeAPI | undefined;

// Remembers the runtime once the page has started it
const started = (api: RuntimeAPI): void => {
    runtime = api;
};

// The assemblies a strategy file is compiled with, which BrowserCompiler.fs
// loads afresh for every compile: the compiler and the F# compiler service,
// which the page downloads only when asked, and FSharp.Core
const assemblies = ["Flip7.UI.Compiler", "FSharp.Compiler.Service", "FSharp.Core"];

// Where the page keeps each of them, as a JSON object of each one's URL by its
// name
const compilerFiles = (): Promise<string> => {
    const resources = runtime?.getConfig().resources;
    const listed = [
        ...(resources?.lazyAssembly ?? []),
        ...(resources?.assembly ?? []),
        ...(resources?.coreAssembly ?? []),
    ];

    const urls = assemblies.map((name) => {
        const asset = listed.find(
            (asset) => asset.virtualPath.replace(/\.(wasm|dll)$/, "") === name,
        );

        if (asset === undefined) {
            throw new Error(`The page keeps no assembly named ${name}`);
        }

        const url =
            asset.resolvedUrl ??
            new URL(`_framework/${asset.name}`, document.baseURI).href;

        return [name, url];
    });

    return Promise.resolve(JSON.stringify(Object.fromEntries(urls)));
};

export { started, compilerFiles };
