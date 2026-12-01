import { dotnet } from "dotnet";
import { games, exists, read, keep, forget } from "./storage.js";
import { createTerminal } from "./terminal.js";

// The functions .NET calls, as ui/web-interop/Page.cs declares them
interface Page {
    show(frame: string): void;
    nextKey(): Promise<string>;
    games(): Promise<string>;
    exists(game: string, index: number): Promise<boolean>;
    read(game: string, index: number): Promise<string>;
    keep(game: string, index: number, json: string): Promise<void>;
    forget(game: string): Promise<void>;
}

declare global {
    var flip7: Page;
}

const terminalElement = document.getElementById("terminal")!;
const {show, nextKey} = createTerminal(terminalElement);

globalThis.flip7 = {
    show,
    nextKey,
    games,
    exists,
    read,
    keep,
    forget,
};

// Ask that the games kept survive the browser running short of space
navigator.storage?.persist?.();

// The thread pool may run one thread per core, up to 16. A thread started on a
// worker that is still loading never runs (dotnet/runtime#136492), so the
// runtime starts with a loaded worker for each of those, for the six threads of
// its own (.NET's main thread, IO, the finalizer, the pool's gate, timers and
// waits), and a few to spare
const threads = Math.min(navigator.hardwareConcurrency || 4, 16);

const { runMain } = await dotnet
    .withConfig({
        pthreadPoolInitialSize: threads + 10,
        pthreadPoolUnusedSize: 1,
    })
    .withEnvironmentVariable("FLIP7_THREADS", String(threads))
    // The address's parameters, each name followed by its value
    .withApplicationArguments(...[...new URLSearchParams(location.search)].flat())
    .create();

await runMain();
