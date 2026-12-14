// Players that drive flip7's two apps the same way, by key presses and the
// frames they draw: the terminal app in a pseudo-terminal of its own (through
// pty_relay.py), and the web app in a headless Chrome of its own (through the
// DevTools protocol). Both apps draw the same frames from the same views, so a
// screen of one compares with a screen of the other as plain text: its rows,
// without styles or trailing spaces.
//
// Each player has a home directory, where its games are kept under timelines
// and its downloads saved under Downloads. The terminal app runs in its home
// with HOME set to it. The web app's IndexedDB is filled from timelines before
// the page opens, and written back there when the player stops.
//
// Whatever is started here is stopped when the script is interrupted too, so
// no app, Chrome or server outlives the script that started it.

import { spawn, type ChildProcess } from "node:child_process";
import fs from "node:fs";
import http from "node:http";
import net from "node:net";
import os from "node:os";
import path from "node:path";

// The repository this skill is part of
const repository = path.resolve(import.meta.dirname, "../../..");

// A player of either app
type Player = {
    // "terminal" or "web"
    label: string;
    // Where its games are kept, under timelines, and its downloads saved,
    // under Downloads
    home: string;
    // The frame drawn last, as plain text
    screen: () => Promise<string>;
    // A count that grows with every frame drawn
    drawn: () => Promise<number>;
    // Presses a key: one of keys, or a character
    press: (key: string) => Promise<void>;
    // The app's exit code once it has exited, or null while it runs. The web
    // app never exits
    exitCode: () => number | null;
    // Ends the app and whatever it runs in
    stop: () => Promise<void>;
};

// What the web app is served from, until it is stopped
type Server = {
    url: string;
    stop: () => Promise<void>;
};

// A step of a script: wait until the screen shows some text, press a key some
// times, type some text, wait some milliseconds, or record the screen once it
// settles, under a label
type Step =
    | { until: string; seconds?: number }
    | { press: string; times?: number }
    | { type: string }
    | { wait: number }
    | { shot: string; seconds?: number };

// A screen a script recorded, under its label
type Shot = {
    label: string;
    screen: string;
};

const sleep = (milliseconds: number): Promise<void> =>
    new Promise((resolve) => setTimeout(resolve, milliseconds));

// False once some milliseconds have passed, without keeping the script running
// meanwhile: to race against what does
const elapsed = (milliseconds: number): Promise<false> =>
    new Promise((resolve) => setTimeout(() => resolve(false), milliseconds).unref());

// How to stop each thing started and not yet stopped
const running = new Set<() => Promise<void>>();

// Keeps how to stop something just started until it has stopped, as a stop
// that stops it once, however often it is called
const track = (act: () => Promise<void>): (() => Promise<void>) => {
    let stopping: Promise<void> | undefined;
    const stop = (): Promise<void> =>
        (stopping ??= act().finally(() => running.delete(stop)));

    running.add(stop);
    return stop;
};

// An interrupted script stops what it started, then ends as the signal would
// have ended it. Interrupted again meanwhile, it ends at once
let interrupted = false;

for (const signal of ["SIGINT", "SIGTERM", "SIGHUP"] as const) {
    process.on(signal, async () => {
        const code = 128 + os.constants.signals[signal];

        if (interrupted) {
            process.exit(code);
        }

        interrupted = true;
        await Promise.allSettled([...running].map((stop) => stop()));
        process.exit(code);
    });
}

// Text from a file of the app's own, where a pattern finds it, so that what
// the players rely on can't drift from the app unnoticed
const sourced = (file: string, pattern: RegExp): string => {
    const found = fs
        .readFileSync(path.join(repository, file), "utf8")
        .match(pattern);

    if (found === null) {
        throw new Error(
            `${file} no longer matches ${pattern}: update players.ts to match it`,
        );
    }

    return found[1];
};

// The glyphs a spinner turns through, as ui/components/Spinner.fs lists them
const spinner = new RegExp(
    `[${sourced("ui/components/Spinner.fs", /frames = \[\|(.*)\|\]/).replace(/[";\s]/g, "")}]`,
);

// The terminal app's Debug build in this checkout, for the framework its
// project targets
const debugBuild = path.join(
    repository,
    "ui/terminal/bin/Debug",
    sourced(
        "ui/terminal/Flip7.UI.Terminal.fsproj",
        /<TargetFramework>(.+)<\/TargetFramework>/,
    ),
);

// Where a program is on the PATH. Outside the dev shell, dotnet isn't
const onPath = (program: string): string => {
    const found = (process.env.PATH ?? "")
        .split(path.delimiter)
        .map((folder) => path.join(folder, program))
        .find((file) => {
            try {
                fs.accessSync(file, fs.constants.X_OK);
                return fs.statSync(file).isFile();
            } catch {
                return false;
            }
        });

    if (found === undefined) {
        throw new Error(
            `No ${program} on the PATH: run this in the dev shell, with nix develop -c`,
        );
    }

    return found;
};

// A frame, or what a terminal shows, as plain text: no styles, cursor moves or
// other escape sequences, at most the 24 rows a screen has, and no trailing
// spaces or blank rows
const plain = (drawn: string): string => {
    const rows = drawn
        .replace(/\x1b\][^\x07\x1b]*(?:\x07|\x1b\\)/g, "")
        .replace(/\x1b\[[0-9;?]*[ -/]*[@-~]/g, "")
        .replace(/\x1b[()][0-9A-Za-z]|\x1b[=>78]/g, "")
        .replaceAll("\r", "")
        .split("\n")
        .slice(0, 24)
        .map((row) => row.trimEnd());

    while (rows.at(-1) === "") {
        rows.pop();
    }

    return rows.join("\n");
};

// The keys a player presses by name, besides characters, as a terminal sends
// them and as the page's keydown events name them
const keys: { readonly [name: string]: string | undefined } = {
    Enter: "\r",
    Escape: "\x1b",
    Backspace: "\x7f",
    Space: " ",
    ArrowUp: "\x1b[A",
    ArrowDown: "\x1b[B",
    ArrowRight: "\x1b[C",
    ArrowLeft: "\x1b[D",
    Home: "\x1b[H",
    End: "\x1b[F",
    PageUp: "\x1b[5~",
    PageDown: "\x1b[6~",
};

// The key codes Chrome gives the keys pressed by name
const codes: { readonly [name: string]: number | undefined } = {
    Enter: 13,
    Escape: 27,
    Backspace: 8,
    Space: 32,
    ArrowUp: 38,
    ArrowDown: 40,
    ArrowRight: 39,
    ArrowLeft: 37,
    Home: 36,
    End: 35,
    PageUp: 33,
    PageDown: 34,
};

// What a terminal sends for a key
const sequenceOf = (key: string): string => {
    const sequence = keys[key] ?? (key.length === 1 ? key : undefined);

    if (sequence === undefined) {
        throw new Error(
            `No key named ${key}: press one of ${Object.keys(keys).join(", ")}, or a character`,
        );
    }

    return sequence;
};

// The fields of each kind of step, its own first, and the type of each
const stepFields: { readonly [kind: string]: { readonly [field: string]: string } } = {
    until: { until: "string", seconds: "number" },
    press: { press: "string", times: "number" },
    type: { type: "string" },
    wait: { wait: "number" },
    shot: { shot: "string", seconds: "number" },
};

// Steps, once each is known to be one, so that a mistake in a script fails it
// before anything starts rather than once a run gets there
const checkSteps = (steps: unknown): Step[] => {
    if (!Array.isArray(steps)) {
        throw new Error("The steps are not a list");
    }

    for (const [index, step] of steps.entries()) {
        const wrong = (problem: string) =>
            new Error(`Step ${index + 1} ${JSON.stringify(step)}: ${problem}`);

        if (typeof step !== "object" || step === null || Array.isArray(step)) {
            throw wrong("a step is an object");
        }

        const kinds = Object.keys(step).filter((field) => Object.hasOwn(stepFields, field));

        if (kinds.length !== 1) {
            throw wrong("a step is one of until, press, type, wait or shot");
        }

        const fields = stepFields[kinds[0]];

        for (const [field, value] of Object.entries(step)) {
            if (!Object.hasOwn(fields, field)) {
                throw wrong(`${kinds[0]} takes no ${field}`);
            }

            if (typeof value !== fields[field]) {
                throw wrong(`${field} is a ${fields[field]}`);
            }
        }

        if (typeof step.press === "string") {
            try {
                sequenceOf(step.press);
            } catch (error) {
                throw wrong((error as Error).message);
            }
        }
    }

    return steps;
};

// The terminal app clears the screen once it starts and draws every frame from
// the top left corner, so what it wrote since it last went there is what the
// screen shows
const home = /\x1b\[(?:1;1)?H|\x1b\[2J/g;

const sinceHome = (output: string): string => {
    let start = 0;

    for (const found of output.matchAll(home)) {
        start = found.index;
    }

    return output.slice(start);
};

// Opens the terminal app of a build in an 80 by 24 pseudo-terminal, run in a
// home with HOME set to it, with the arguments given. The build is the
// terminal app's Debug build in this checkout when no other is given
const openTerminal = async (options: {
    home: string;
    build?: string;
    args?: string[];
}): Promise<Player> => {
    const home = path.resolve(options.home);
    const app = path.join(path.resolve(options.build ?? debugBuild), "Flip7.UI.Terminal.dll");

    if (!fs.existsSync(app)) {
        throw new Error(
            `No terminal app at ${app}: build it with dotnet build ui/terminal`,
        );
    }

    const dotnet = onPath("dotnet");
    fs.mkdirSync(path.join(home, "Downloads"), { recursive: true });

    // Isolated, so nothing beside the relay or in the environment changes
    // what Python imports. macOS's python3 is a stub that asks the developer
    // tools for the real one, which the SDK the dev shell points DEVELOPER_DIR
    // at doesn't have
    const relay = path.join(import.meta.dirname, "pty_relay.py");
    const { DEVELOPER_DIR, ...environment } = process.env;
    const child = spawn(
        process.env.PYTHON ?? "python3",
        ["-I", relay, dotnet, app, ...(options.args ?? [])],
        {
            cwd: home,
            env: { ...environment, HOME: home },
            stdio: ["pipe", "pipe", "inherit"],
        },
    );

    let output = "";
    let drawn = 0;
    let exitCode: number | null = null;

    // Keys pressed once the app has exited go nowhere
    child.stdin.on("error", () => {});
    child.stdout.setEncoding("utf8");
    child.stdout.on("data", (chunk: string) => {
        output = sinceHome(output + chunk);
        drawn++;
    });

    const exited = new Promise<true>((resolve) => {
        child.on("exit", (code) => {
            exitCode = code ?? -1;
            resolve(true);
        });
        child.on("error", (error) => {
            output = `${error.message}: set PYTHON to a python3`;
            exitCode = -1;
            resolve(true);
        });
    });

    const stop = track(async () => {
        child.stdin.end();

        if (!(await Promise.race([exited, elapsed(5000)]))) {
            child.kill("SIGKILL");
            await exited;
        }
    });

    return {
        label: "terminal",
        home,
        screen: async () => plain(output),
        drawn: async () => drawn,
        press: async (key) => {
            child.stdin.write(sequenceOf(key));
        },
        exitCode: () => exitCode,
        stop,
    };
};

// Where Chrome is: CHROME when set, otherwise where macOS installs it, or a
// name to find on the PATH elsewhere
const chromeApp = (): string => {
    const macOS = "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome";
    return process.env.CHROME ?? (fs.existsSync(macOS) ? macOS : "google-chrome");
};

// A connection to Chrome's DevTools: calls by method, made to the browser or
// in a session of one of its targets, and the events it sends. A call fails
// rather than waits once Chrome has closed the connection, or after 30
// seconds unanswered
const connect = async (url: string) => {
    const socket = new WebSocket(url);
    await new Promise((resolve, reject) => {
        socket.onopen = resolve;
        socket.onerror = () => reject(new Error(`Chrome refused a connection at ${url}`));
    });

    type Reply = {
        resolve: (result: any) => void;
        reject: (error: Error) => void;
        timer: ReturnType<typeof setTimeout>;
    };
    const pending = new Map<number, Reply>();
    const listeners: ((event: any) => void)[] = [];
    let next = 0;

    // The reply a call awaits, once it is answered or given up on
    const answered = (id: number): Reply | undefined => {
        const reply = pending.get(id);
        pending.delete(id);
        clearTimeout(reply?.timer);
        return reply;
    };

    socket.onmessage = (message) => {
        const data = JSON.parse(String(message.data));

        if (data.id !== undefined) {
            const reply = answered(data.id);
            if (data.error) reply?.reject(new Error(data.error.message));
            else reply?.resolve(data.result);
        } else if (data.method !== undefined) {
            for (const listener of listeners) listener(data);
        }
    };

    socket.onclose = () => {
        for (const id of [...pending.keys()]) {
            answered(id)?.reject(new Error("Chrome closed its connection"));
        }
    };

    const call = (method: string, params = {}, sessionId?: string): Promise<any> =>
        new Promise((resolve, reject) => {
            if (socket.readyState !== WebSocket.OPEN) {
                reject(new Error("Chrome closed its connection"));
                return;
            }

            const id = ++next;
            const timer = setTimeout(
                () => answered(id)?.reject(new Error(`Chrome did not answer ${method} within 30 s`)),
                30_000,
            );
            pending.set(id, { resolve, reject, timer });
            socket.send(JSON.stringify({ id, method, params, sessionId }));
        });

    return {
        call,
        on: (listener: (event: any) => void) => listeners.push(listener),
        close: () => socket.close(),
    };
};

// Kept in the page before its own scripts run: main.ts hands .NET its show
// function on globalThis.flip7, so the setter wraps it to keep the frame drawn
// last and count them. The canvas holds no text to read back
const capture = `
    Object.defineProperty(globalThis, "flip7", {
        configurable: true,
        set(page) {
            const show = page.show;
            globalThis.__drawn = 0;
            page.show = (frame) => {
                globalThis.__frame = frame;
                globalThis.__drawn++;
                show(frame);
            };
            Object.defineProperty(globalThis, "flip7", {
                value: page,
                writable: true,
                configurable: true,
            });
        },
    });
`;

// Every file of every game kept under a timelines directory, as IndexedDB's
// instants store keys them: game, index and file name, with the file's text
const filesUnder = (timelines: string): [string, number, string, string][] => {
    if (!fs.existsSync(timelines)) return [];

    const visible = (folder: string) =>
        fs.readdirSync(folder).filter((name) => !name.startsWith("."));

    return visible(timelines).flatMap((game) =>
        visible(path.join(timelines, game)).flatMap((index) =>
            visible(path.join(timelines, game, index))
                .filter((file) => !file.endsWith(".staging"))
                .map((file): [string, number, string, string] => [
                    game,
                    Number(index),
                    file,
                    fs.readFileSync(path.join(timelines, game, index, file), "utf8"),
                ]),
        ),
    );
};

// The version of IndexedDB's flip7 database that the web app served at an
// address opens, as its storage.js says (see ui/web/storage.ts): the app drops
// the games in a store of an older version, and fails to open a newer one
const databaseVersionAt = async (url: string): Promise<number> => {
    const script = new URL("storage.js", url).href;
    let text: string;

    try {
        const response = await fetch(script, { signal: AbortSignal.timeout(30_000) });
        text = response.ok ? await response.text() : "";
    } catch (error) {
        throw new Error(`No ${script}, to fill the page's store from: ${(error as Error).message}`);
    }

    const found = text.match(/indexedDB\.open\("flip7", (\d+)\)/);

    if (found === null) {
        throw new Error(
            `${script} opens no flip7 database at a version: update players.ts to match ui/web/storage.ts`,
        );
    }

    return Number(found[1]);
};

// Opens the web app at an address in a headless Chrome of its own, with a
// fresh profile, its downloads saved under Downloads in a home and its
// IndexedDB filled with the games kept under timelines there. Stopping it
// writes the games the page keeps back under timelines. The page's file dialog
// takes the newest file under Downloads it accepts, as the terminal app lists
// the files there newest first. The log holds what the page and its workers,
// where .NET writes, logged and threw, and what Chrome said of them
const openWeb = async (options: {
    home: string;
    url: string;
}): Promise<Player & { log: string[] }> => {
    const home = path.resolve(options.home);
    const timelines = path.join(home, "timelines");
    const downloads = path.join(home, "Downloads");
    const log: string[] = [];
    const profile = fs.mkdtempSync(path.join(os.tmpdir(), "flip7-chrome-"));

    // In a process group of its own, so that an interrupt reaches only this
    // script, which writes the games back before it stops Chrome
    const chrome = spawn(
        chromeApp(),
        [
            "--headless=new",
            "--no-first-run",
            "--no-default-browser-check",
            `--user-data-dir=${profile}`,
            "--remote-debugging-port=0",
            "--window-size=1200,900",
            "about:blank",
        ],
        { stdio: "ignore", detached: true },
    );

    let chromeExited = false;
    chrome.on("exit", () => (chromeExited = true));
    chrome.on("error", () => (chromeExited = true));

    // Set once there is something to close, or games to write back
    let connected: { close: () => void } | undefined;
    let keep: (() => Promise<void>) | undefined;

    const stop = track(async () => {
        try {
            await keep?.();
        } catch (error) {
            console.error(
                `The games the page kept were not written back under ${timelines}: ${(error as Error).message}`,
            );
        }

        connected?.close();
        await stopGroup(chrome);
        fs.rmSync(profile, { recursive: true, force: true, maxRetries: 5 });
    });

    try {
        // Chrome writes the port it listens on, and its own address, once it
        // does
        const portFile = path.join(profile, "DevToolsActivePort");
        const deadline = Date.now() + 30_000;

        while (!fs.existsSync(portFile) || !fs.readFileSync(portFile, "utf8").includes("\n")) {
            if (chromeExited || Date.now() > deadline) {
                throw new Error(`Chrome did not start from ${chromeApp()}: set CHROME to it`);
            }
            await sleep(100);
        }

        const [port, address] = fs.readFileSync(portFile, "utf8").split("\n");
        const browser = await connect(`ws://127.0.0.1:${port}${address}`);
        connected = browser;

        const { targetId } = await browser.call("Target.createTarget", { url: "about:blank" });
        const { sessionId } = await browser.call("Target.attachToTarget", {
            targetId,
            flatten: true,
        });

        const page = (method: string, params = {}) => browser.call(method, params, sessionId);

        // Answers the page's file dialog with the newest file under Downloads
        // that it accepts, or closes it with none chosen when none is there
        const choose = async (backendNodeId: number): Promise<void> => {
            const { node } = await page("DOM.describeNode", { backendNodeId });
            const attributes: string[] = node.attributes ?? [];
            const accept = attributes.find((_, at) => at % 2 === 1 && attributes[at - 1] === "accept");
            const extensions = (accept ?? "").split(",").map((extension) => extension.trim().toLowerCase());
            const [newest] = fs
                .readdirSync(downloads)
                .map((name) => path.join(downloads, name))
                .filter((file) => extensions.some((extension) => file.toLowerCase().endsWith(extension)))
                .filter((file) => fs.statSync(file).isFile())
                .sort((one, other) => fs.statSync(other).mtimeMs - fs.statSync(one).mtimeMs);

            if (newest !== undefined) {
                await page("DOM.setFileInputFiles", { files: [newest], backendNodeId });
            } else {
                const { object } = await page("DOM.resolveNode", { backendNodeId });
                await page("Runtime.callFunctionOn", {
                    objectId: object.objectId,
                    functionDeclaration: "function () { this.dispatchEvent(new Event('cancel')); }",
                });
            }
        };

        // What the page and its workers log and throw, what Chrome says of
        // them, such as a file it could not load, the workers as they start,
        // and the file dialogs the page opens
        browser.on((event) => {
            const params = event.params;

            if (event.method === "Runtime.consoleAPICalled") {
                const args = params.args.map((arg: any) => arg.value ?? arg.description);
                log.push(`console.${params.type} ${args.join(" ")}`);
            } else if (event.method === "Runtime.exceptionThrown") {
                const details = params.exceptionDetails;
                log.push(`thrown ${details.exception?.description ?? details.text}`);
            } else if (event.method === "Log.entryAdded") {
                const { source, level, text, url } = params.entry;
                log.push(`${source} ${level} ${text}${url ? ` (${url})` : ""}`);
            } else if (event.method === "Target.attachedToTarget") {
                for (const domain of ["Runtime", "Log"]) {
                    browser.call(`${domain}.enable`, {}, params.sessionId).catch(() => {});
                }
            } else if (event.method === "Page.fileChooserOpened" && event.sessionId === sessionId) {
                choose(params.backendNodeId).catch((error) =>
                    log.push(`file dialog left open: ${error.message}`),
                );
            }

            log.splice(0, log.length - 500);
        });

        fs.mkdirSync(downloads, { recursive: true });
        await browser.call("Browser.setDownloadBehavior", {
            behavior: "allow",
            downloadPath: downloads,
        });

        await page("Runtime.enable");
        await page("Log.enable");
        await page("Page.enable");
        await page("Page.setInterceptFileChooserDialog", { enabled: true });
        await page("Emulation.setFocusEmulationEnabled", { enabled: true });
        await page("Target.setAutoAttach", {
            autoAttach: true,
            waitForDebuggerOnStart: false,
            flatten: true,
        });
        await page("Page.addScriptToEvaluateOnNewDocument", { source: capture });

        // Evaluates an expression in the page, awaiting the promise it makes
        const evaluate = async (expression: string): Promise<any> => {
            const reply = await page("Runtime.evaluate", {
                expression,
                returnByValue: true,
                awaitPromise: true,
            });

            if (reply.exceptionDetails) {
                throw new Error(reply.exceptionDetails.exception?.description ?? reply.exceptionDetails.text);
            }

            return reply.result.value;
        };

        // Navigates the page to an address, failing when Chrome can't
        const navigate = async (url: string): Promise<void> => {
            const { errorText } = await page("Page.navigate", { url });

            if (errorText) {
                throw new Error(`Chrome could not open ${url}: ${errorText}`);
            }
        };

        // Opens a page of the app and waits until its own document, not the
        // one before it, has loaded
        const open = async (url: string): Promise<void> => {
            await navigate(url);
            const loaded = `location.href === ${JSON.stringify(url)} && document.readyState === "complete"`;

            for (let tries = 0; tries < 300; tries++) {
                if (await evaluate(loaded).catch(() => false)) return;
                await sleep(100);
            }

            throw new Error(`${url} did not load within 30 s`);
        };

        // The store is the address's own, so it is filled from a file the
        // server serves as is: for any address it doesn't know, the dev server
        // serves the app itself, which would open the store first
        const files = filesUnder(timelines);

        if (files.length > 0) {
            const version = await databaseVersionAt(options.url);
            await open(new URL("lib/xterm/css/xterm.css", options.url).href);
            await evaluate(`new Promise((resolve, reject) => {
                const request = indexedDB.open("flip7", ${version});
                request.onupgradeneeded = () => request.result.createObjectStore("instants");
                request.onerror = () => reject(request.error);
                request.onsuccess = () => {
                    const transaction = request.result.transaction("instants", "readwrite");
                    for (const [game, index, file, text] of ${JSON.stringify(files)}) {
                        transaction.objectStore("instants").put(text, [game, index, file]);
                    }
                    transaction.oncomplete = () => { request.result.close(); resolve(); };
                    transaction.onerror = () => reject(transaction.error);
                };
            })`);
        }

        await navigate(options.url);

        // Writes every game the page keeps under timelines, in place of what
        // was there
        keep = async () => {
            const kept: [string, number, string, string][] = JSON.parse(
                await evaluate(`new Promise((resolve, reject) => {
                    const request = indexedDB.open("flip7");
                    request.onerror = () => reject(request.error);
                    request.onsuccess = () => {
                        const files = [];
                        const database = request.result;
                        if (!database.objectStoreNames.contains("instants")) return resolve("[]");
                        const cursor = database.transaction("instants").objectStore("instants").openCursor();
                        cursor.onerror = () => reject(cursor.error);
                        cursor.onsuccess = () => {
                            if (cursor.result === null) {
                                database.close();
                                return resolve(JSON.stringify(files));
                            }
                            files.push([...cursor.result.key, cursor.result.value]);
                            cursor.result.continue();
                        };
                    };
                })`),
            );

            fs.rmSync(timelines, { recursive: true, force: true });
            fs.mkdirSync(timelines, { recursive: true });

            for (const [game, index, file, text] of kept) {
                const folder = path.join(timelines, game, String(index));
                fs.mkdirSync(folder, { recursive: true });
                fs.writeFileSync(path.join(folder, file), text);
            }
        };

        return {
            label: "web",
            home,
            screen: async () => plain((await evaluate("globalThis.__frame")) ?? ""),
            drawn: async () => (await evaluate("globalThis.__drawn")) ?? 0,
            press: async (key) => {
                // As the page's keydown events name it, once it is known to be
                // a key
                const name = sequenceOf(key) === " " ? " " : key;
                const event = {
                    key: name,
                    windowsVirtualKeyCode: codes[key] ?? key.toUpperCase().charCodeAt(0),
                };
                await page("Input.dispatchKeyEvent", { type: "rawKeyDown", ...event });
                await page("Input.dispatchKeyEvent", { type: "keyUp", ...event });
            },
            exitCode: () => null,
            stop,
            log,
        };
    } catch (error) {
        await stop();
        throw error;
    }
};

// A port no one listens on, and never 5280, where the user's own dev server
// listens while it runs
const freePort = async (): Promise<number> => {
    while (true) {
        const port = await new Promise<number>((resolve, reject) => {
            const server = net.createServer();
            server.once("error", reject);
            server.listen(0, "127.0.0.1", () => {
                const { port } = server.address() as net.AddressInfo;
                server.close(() => resolve(port));
            });
        });

        if (port !== 5280) return port;
    }
};

// Stops a process and whatever it started, as the group it leads: asks them to
// end, and makes them after 5 seconds
const stopGroup = async (child: ChildProcess): Promise<void> => {
    const exited =
        child.exitCode !== null || child.signalCode !== null
            ? Promise.resolve(true)
            : new Promise<true>((resolve) => child.once("exit", () => resolve(true)));

    const signal = (name: NodeJS.Signals): boolean => {
        try {
            process.kill(-child.pid!, name);
            return true;
        } catch {
            return false;
        }
    };

    if (child.pid !== undefined && signal("SIGTERM") && !(await Promise.race([exited, elapsed(5000)]))) {
        signal("SIGKILL");
    }
};

// Runs the web app's dev server (dotnet run) on a port of its own, building the
// app first if it needs it, and waits until it serves the page. dotnet must be
// on the PATH; the TypeScript build runs this Node
const serveDev = async (): Promise<Server> => {
    const dotnet = onPath("dotnet");
    const port = await freePort();
    const url = `http://127.0.0.1:${port}/`;
    const server = spawn(
        dotnet,
        ["run", "--project", path.join(repository, "ui/web"), "--no-launch-profile"],
        {
            env: {
                ...process.env,
                ASPNETCORE_URLS: `http://127.0.0.1:${port}`,
                PATH: `${path.dirname(process.execPath)}${path.delimiter}${process.env.PATH}`,
            },
            stdio: ["ignore", "pipe", "pipe"],
            detached: true,
        },
    );

    const stop = track(() => stopGroup(server));
    let said = "";
    let exited = false;
    server.stdout.on("data", (chunk) => (said = (said + chunk).slice(-4000)));
    server.stderr.on("data", (chunk) => (said = (said + chunk).slice(-4000)));
    server.on("exit", () => (exited = true));
    server.on("error", (error) => {
        said += error.message;
        exited = true;
    });

    const deadline = Date.now() + 300_000;

    while (true) {
        try {
            if ((await fetch(url, { signal: AbortSignal.timeout(5000) })).ok) {
                return { url, stop };
            }
        } catch {}

        if (exited || Date.now() > deadline) {
            await stop();
            throw new Error(`The dev server did not serve ${url}:\n${said}`);
        }

        await sleep(500);
    }
};

// Serves a published web app's wwwroot on a port of its own, with the headers
// that isolate the page, which the runtime's threads need
const serveFolder = async (root: string): Promise<Server> => {
    const types: { readonly [extension: string]: string | undefined } = {
        ".html": "text/html",
        ".js": "text/javascript",
        ".mjs": "text/javascript",
        ".css": "text/css",
        ".json": "application/json",
        ".wasm": "application/wasm",
    };

    const base = path.resolve(root);
    const server = http.createServer((request, response) => {
        const address = new URL(request.url ?? "/", "http://localhost");
        let file = path.join(base, decodeURIComponent(address.pathname));

        if (fs.existsSync(file) && fs.statSync(file).isDirectory()) {
            file = path.join(file, "index.html");
        }

        if (!file.startsWith(base) || !fs.existsSync(file)) {
            response.writeHead(404).end();
            return;
        }

        response.writeHead(200, {
            "Content-Type": types[path.extname(file)] ?? "application/octet-stream",
            "Cross-Origin-Opener-Policy": "same-origin",
            "Cross-Origin-Embedder-Policy": "require-corp",
            "Cache-Control": "no-store",
        });
        fs.createReadStream(file).pipe(response);
    });

    const stop = track(
        () =>
            new Promise<void>((resolve) => {
                server.close(() => resolve());
                server.closeAllConnections();
            }),
    );

    try {
        const port = await freePort();
        await new Promise<void>((resolve, reject) => {
            server.once("error", reject);
            server.listen(port, "127.0.0.1", resolve);
        });

        return { url: `http://127.0.0.1:${port}/`, stop };
    } catch (error) {
        await stop();
        throw error;
    }
};

// The screen once it shows some text
const until = async (player: Player, text: string, seconds = 60): Promise<string> => {
    const deadline = Date.now() + seconds * 1000;

    while (true) {
        const exitCode = player.exitCode();
        const screen = await player.screen();
        if (screen.includes(text)) return screen;

        if (exitCode !== null) {
            throw new Error(`The app exited with ${exitCode}. The screen:\n${screen}`);
        }

        if (Date.now() > deadline) {
            throw new Error(`No "${text}" within ${seconds} s. The screen:\n${screen}`);
        }

        await sleep(100);
    }
};

// The screen once something shows, nothing has been drawn for 400 milliseconds
// and no spinner shows: what the app shows once it is done with the keys
// pressed so far. Once the app has exited, what it showed last
const settle = async (player: Player, seconds = 60): Promise<string> => {
    const deadline = Date.now() + seconds * 1000;
    let drawn = await player.drawn();
    let since = Date.now();

    while (true) {
        await sleep(50);
        const now = await player.drawn();

        if (now !== drawn) {
            drawn = now;
            since = Date.now();
        } else if (Date.now() - since >= 400) {
            const exited = player.exitCode() !== null;
            const screen = await player.screen();
            if (exited || (screen !== "" && !spinner.test(screen))) return screen;
        }

        if (Date.now() > deadline) {
            const screen = await player.screen();
            throw new Error(
                screen === ""
                    ? `Nothing shown within ${seconds} s`
                    : `Still drawing after ${seconds} s. The screen:\n${screen}`,
            );
        }
    }
};

// Runs a script's steps on a player, handing each shot to a callback as it is
// recorded, and answers every shot. Keys are pressed 50 milliseconds apart, so
// a terminal app never reads two of them as one
const runSteps = async (
    player: Player,
    steps: Step[],
    recorded: (shot: Shot) => void = () => {},
): Promise<Shot[]> => {
    const shots: Shot[] = [];
    const press = async (key: string) => {
        await player.press(key);
        await sleep(50);
    };

    for (const [index, step] of checkSteps(steps).entries()) {
        try {
            if ("until" in step) {
                await until(player, step.until, step.seconds);
            } else if ("press" in step) {
                for (let time = 0; time < (step.times ?? 1); time++) {
                    await press(step.press);
                }
            } else if ("type" in step) {
                for (const character of step.type) await press(character);
            } else if ("wait" in step) {
                await sleep(step.wait);
            } else {
                const shot = { label: step.shot, screen: await settle(player, step.seconds) };
                shots.push(shot);
                recorded(shot);
            }
        } catch (error) {
            throw new Error(
                `${player.label}, step ${index + 1} ${JSON.stringify(step)}: ${(error as Error).message}`,
            );
        }
    }

    return shots;
};

export {
    type Player,
    type Server,
    type Shot,
    type Step,
    checkSteps,
    keys,
    openTerminal,
    openWeb,
    plain,
    runSteps,
    serveDev,
    serveFolder,
    settle,
    sleep,
    until,
};
