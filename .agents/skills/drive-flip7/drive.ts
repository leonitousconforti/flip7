// Drives flip7's terminal app, its web app, or both, through a script of
// steps, and prints the screen at each shot. With both, it then compares each
// shot of the terminal app with the same shot of the web app, row by row.
// See SKILL.md for the steps and examples.

import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { parseArgs } from "node:util";

import {
    checkSteps,
    openTerminal,
    openWeb,
    runSteps,
    serveDev,
    serveFolder,
    type Player,
    type Server,
    type Shot,
} from "./players.ts";

const usage = `usage: node drive.ts <terminal|web|both> <steps> [options] [-- <terminal app arguments>]

<steps> is a JSON file of steps, or the JSON itself

options:
  --build <dir>    the terminal app's build to run, rather than its Debug build in
                   this checkout
  --url <url>      open the web app at this address rather than start its dev server
  --wwwroot <dir>  serve this published wwwroot rather than start the dev server
  --games <dir>    start with the games kept under this timelines directory
  --home <dir>     where the apps keep games (timelines) and save downloads
                   (Downloads), rather than a new temporary directory; with both,
                   each app gets one of its own under it
  --out <dir>      also write each shot to <dir>/<app>/<NN>-<label>.txt
  --log            print what the web page and its workers logged and threw`;

const fail = (message: string): never => {
    console.error(`${message}\n\n${usage}`);
    process.exit(2);
};

const argv = process.argv.slice(2);
const dashes = argv.indexOf("--");
const appArguments = dashes < 0 ? [] : argv.slice(dashes + 1);

const { values: options, positionals } = (() => {
    try {
        return parseArgs({
            args: dashes < 0 ? argv : argv.slice(0, dashes),
            allowPositionals: true,
            options: {
                build: { type: "string" },
                url: { type: "string" },
                wwwroot: { type: "string" },
                games: { type: "string" },
                home: { type: "string" },
                out: { type: "string" },
                log: { type: "boolean" },
            },
        });
    } catch (error) {
        return fail((error as Error).message);
    }
})();

const [which, script] = positionals;

if (!["terminal", "web", "both"].includes(which) || script === undefined) {
    fail("Name the app to drive and the steps");
}

// Every step is checked before anything starts
const steps = (() => {
    try {
        return checkSteps(
            JSON.parse(/^\s*[[{]/.test(script) ? script : fs.readFileSync(script, "utf8")),
        );
    } catch (error) {
        return fail(`Bad steps: ${(error as Error).message}`);
    }
})();

const apps = which === "both" ? ["terminal", "web"] : [which];
const isDirectory = (folder: string) =>
    fs.statSync(folder, { throwIfNoEntry: false })?.isDirectory() === true;

if (options.games !== undefined && !isDirectory(options.games)) {
    fail(`No timelines directory at ${options.games}`);
}

if (options.build !== undefined && !fs.existsSync(path.join(options.build, "Flip7.UI.Terminal.dll"))) {
    fail(`No terminal app in ${options.build}`);
}

if (options.url !== undefined && options.wwwroot !== undefined) {
    fail("Give --url or --wwwroot, not both");
}

if (options.wwwroot !== undefined && !fs.existsSync(path.join(options.wwwroot, "index.html"))) {
    fail(`No published web app in ${options.wwwroot}`);
}

if (options.url !== undefined && !URL.canParse(options.url)) {
    fail(`${options.url} is not an address`);
}

if (apps.includes("web") && appArguments.length > 0) {
    fail("Only the terminal app takes arguments: the web app starts at the menu");
}

const base = path.resolve(
    options.home ?? fs.mkdtempSync(path.join(os.tmpdir(), "flip7-drive-")),
);

// Prints a shot, and writes it under --out
const record = (app: string) => {
    let count = 0;

    return (shot: Shot) => {
        console.log(`=== ${app}: ${shot.label}\n${shot.screen}\n`);
        count++;

        if (options.out !== undefined) {
            const name = shot.label.toLowerCase().replace(/[^a-z0-9]+/g, "-");
            const folder = path.join(options.out, app);
            fs.mkdirSync(folder, { recursive: true });
            fs.writeFileSync(
                path.join(folder, `${String(count).padStart(2, "0")}-${name}.txt`),
                `${shot.screen}\n`,
            );
        }
    };
};

// Runs the steps on an app, in a home of its own: every shot, or the error
// that stopped the steps. An interrupted run stops what it started, as
// players.ts sees to
const drive = async (app: string): Promise<Shot[] | Error> => {
    const home = apps.length > 1 ? path.join(base, app) : base;
    let server: Server | undefined;
    let player: (Player & { log?: string[] }) | undefined;
    let failed = false;

    try {
        fs.mkdirSync(home, { recursive: true });

        if (options.games !== undefined) {
            fs.cpSync(options.games, path.join(home, "timelines"), { recursive: true });
        }

        if (app === "terminal") {
            player = await openTerminal({ home, build: options.build, args: appArguments });
        } else {
            server =
                options.url !== undefined
                    ? { url: options.url, stop: async () => {} }
                    : options.wwwroot !== undefined
                      ? await serveFolder(options.wwwroot)
                      : await serveDev();
            player = await openWeb({ home, url: server.url });
        }

        return await runSteps(player, steps, record(app));
    } catch (error) {
        failed = true;
        return error as Error;
    } finally {
        const exitCode = player?.exitCode();

        // Stopping the web app writes its games back, so what it logged then
        // is printed after
        await player?.stop();
        await server?.stop();

        if (player?.log !== undefined && (failed || options.log) && player.log.length > 0) {
            console.log(`--- what the web page logged\n${player.log.join("\n")}\n`);
        }

        if (exitCode !== null && exitCode !== undefined) {
            console.log(`--- the ${app} app exited with ${exitCode}\n`);
        }
    }
};

const results = new Map<string, Shot[] | Error>();

for (const app of apps) {
    results.set(app, await drive(app));
}

let status = 0;

for (const [app, result] of results) {
    if (result instanceof Error) {
        console.log(`FAILED ${result.message}\n`);
        status = 1;
    }
}

// Compares each shot of the terminal app with the web app's, row by row
const terminal = results.get("terminal");
const web = results.get("web");

if (Array.isArray(terminal) && Array.isArray(web)) {
    let differing = 0;

    for (const [index, shot] of terminal.entries()) {
        const rows = shot.screen.split("\n");
        const others = (web[index]?.screen ?? "").split("\n");

        if (shot.screen === web[index]?.screen) {
            console.log(`same: ${shot.label}`);
            continue;
        }

        differing++;
        console.log(`differs: ${shot.label}`);

        for (let row = 0; row < Math.max(rows.length, others.length); row++) {
            if (rows[row] !== others[row]) {
                console.log(`  row ${row + 1}`);
                console.log(`    terminal: ${rows[row] ?? ""}`);
                console.log(`    web:      ${others[row] ?? ""}`);
            }
        }
    }

    if (differing > 0) status = 1;
    console.log(`\n${differing} of ${terminal.length} shots differ`);
}

console.log(`games and downloads: ${base}`);
process.exit(status);
