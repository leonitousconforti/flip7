import { dotnet } from "dotnet";
import { createTerminal } from "./terminal.js";

import * as downloads from "./downloads.js";
import * as storage from "./storage.js";
import * as uploads from "./uploads.js";

declare global {
    var flip7: {
        show(frame: string): void;
        nextKey(): Promise<string>;
        games(): Promise<string>;
        read(game: string, index: number, file: string): Promise<string | null>;
        write(
            game: string,
            index: number,
            file: string,
            text: string,
        ): Promise<void>;
        delete(game: string): Promise<void>;
        download(name: string, bytes: Uint8Array<ArrayBuffer>): void;
        uploads(accept: string): Promise<string>;
        upload(accept: string, name: string): Promise<string | null>;
    };
}

const terminalElement = document.getElementById("terminal")!;
const terminal = createTerminal(terminalElement);

// What covers the page while .NET downloads and starts, until it draws its
// first frame, and the line of it that says so
const loading = document.getElementById("loading")!;
const status = document.getElementById("status")!;

globalThis.flip7 = {
    show: (frame) => {
        loading.remove();
        terminal.show(frame);
    },
    nextKey: terminal.nextKey,
    games: storage.games,
    read: storage.read,
    write: storage.write,
    delete: storage.delete,
    download: downloads.download,
    uploads: uploads.uploads,
    upload: uploads.upload,
};

// Ask that the games kept survive the browser running short of space
navigator.storage?.persist?.();

// The thread pool may run one thread per core, up to 16. A thread started on a
// worker that is still loading never runs (dotnet/runtime#136492), so the
// runtime starts with a loaded worker for each of those, for the six threads of
// its own (.NET's main thread, IO, the finalizer, the pool's gate, timers and
// waits), and a few to spare
const threads = Math.min(navigator.hardwareConcurrency || 4, 16);

// A runtime that fails to download or start says why where it said it was
// loading
try {
    const { runMain } = await dotnet
        .withConfig({
            pthreadPoolInitialSize: threads + 10,
            pthreadPoolUnusedSize: 1,
        })
        .withEnvironmentVariable("FLIP7_THREADS", String(threads))
        .create();

    await runMain();
} catch (error) {
    status.textContent = String(error);
    throw error;
}
