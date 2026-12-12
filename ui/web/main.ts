import { dotnet } from "dotnet";
import { createTerminal } from "./terminal.js";

import * as clipboard from "./clipboard.js";
import * as downloads from "./downloads.js";
import * as peers from "./peers.js";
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
        offer(): Promise<string>;
        accept(peer: number, sdp: string): Promise<void>;
        answer(sdp: string): Promise<string>;
        opened(peer: number): Promise<void>;
        send(peer: number, message: string): void;
        receive(peer: number): Promise<string | null>;
        close(peer: number): void;
        copy(text: string): Promise<boolean>;
        address(): string;
    };
}

const terminalElement = document.getElementById("terminal")!;
const terminal = createTerminal(terminalElement);

globalThis.flip7 = {
    show: terminal.show,
    nextKey: terminal.nextKey,
    games: storage.games,
    read: storage.read,
    write: storage.write,
    delete: storage.delete,
    download: downloads.download,
    uploads: uploads.uploads,
    upload: uploads.upload,
    offer: peers.offer,
    accept: peers.accept,
    answer: peers.answer,
    opened: peers.opened,
    send: peers.send,
    receive: peers.receive,
    close: peers.close,
    copy: clipboard.copy,
    // Where this page is served, which the invitations made here link to
    address: () => location.origin + location.pathname,
};

// Ask that the games kept survive the browser running short of space
navigator.storage?.persist?.();

// The thread pool may run one thread per core, up to 16. A thread started on a
// worker that is still loading never runs (dotnet/runtime#136492), so the
// runtime starts with a loaded worker for each of those, for the six threads of
// its own (.NET's main thread, IO, the finalizer, the pool's gate, timers and
// waits), and a few to spare
const threads = Math.min(navigator.hardwareConcurrency || 4, 16);

// The parameters in the address's fragment, each name followed by its value,
// where an invitation's link carries the invitation so that it never reaches
// the server. An invitation is answered once, so it leaves the address once
// read, and a reload opens the menu rather than answer it again. This runs only
// once the page is cross-origin isolated, as dotnet.js needs it to load, so the
// service worker has no reload left to make that would lose it first
const parameters = [...new URLSearchParams(location.hash.slice(1))].flat();
history.replaceState(null, "", location.pathname + location.search);

const { runMain } = await dotnet
    .withConfig({
        pthreadPoolInitialSize: threads + 10,
        pthreadPoolUnusedSize: 1,
    })
    .withEnvironmentVariable("FLIP7_THREADS", String(threads))
    .withApplicationArguments(...parameters)
    .create();

await runMain();
