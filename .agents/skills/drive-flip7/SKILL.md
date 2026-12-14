---
name: drive-flip7
description: Drive flip7's terminal app (in a pseudo-terminal) and web app (in headless Chrome) with scripted key presses and read the screens they draw, or run its views in dotnet fsi on an in-memory host. Use it to see a UI change working in either app, to check that both apps draw the same screens, or to diff the screens of two builds.
---

# Driving flip7's apps

Both apps draw the same 80 by 24 frames from the same views in `ui/`, so one
script of steps runs against either, and their screens compare as plain text.

| Tool | What it runs | Use it for |
| --- | --- | --- |
| `drive.ts` | the terminal app, the web app, or both, through a JSON script of steps | seeing a change in the real apps, comparing the two, diffing two builds |
| `players.ts` | the same, as a library | scenarios a script of steps can't express |
| `InMemoryHost.fsx` | the views in `dotnet fsi`, on a host in memory | checks that need the library beside the views, and exact frames, styles included |

Everything here is in this folder; paths below are from the repository root.

## Setup

Run commands in the dev shell, which has dotnet and Node: prefix them with
`nix develop -c`, or use a shell direnv has loaded. Python 3 and Google Chrome
come from the machine; set `PYTHON` or `CHROME` to use others.

```sh
nix develop -c dotnet build ui/terminal   # for the terminal app and the in-memory host
nix develop -c dotnet build ui/web        # for the web app (drive.ts builds it if it has to)
```

## drive.ts

```sh
nix develop -c node .agents/skills/drive-flip7/drive.ts <terminal|web|both> <steps> [options] [-- <terminal app arguments>]
```

`<steps>` is a JSON file, or the JSON itself, holding a list of steps:

| Step | Does |
| --- | --- |
| `{ "until": "text", "seconds": 60 }` | waits until the screen shows the text |
| `{ "press": "ArrowDown", "times": 2 }` | presses a key: `Enter`, `Escape`, `Backspace`, `Space`, `ArrowUp`, `ArrowDown`, `ArrowLeft`, `ArrowRight`, `Home`, `End`, `PageUp`, `PageDown`, or one character |
| `{ "type": "Leo" }` | presses each character |
| `{ "wait": 500 }` | waits some milliseconds |
| `{ "shot": "label", "seconds": 60 }` | waits until something shows, nothing has been drawn for 400 ms and no spinner shows, then prints the screen |

| Option | Means |
| --- | --- |
| `--build <dir>` | the terminal app's build to run, rather than its Debug build in this checkout |
| `--url <url>` | open the web app there, rather than start its dev server on a free port |
| `--wwwroot <dir>` | serve a published wwwroot with the headers its threads need, rather than start the dev server |
| `--games <dir>` | start with the games kept under this timelines directory |
| `--home <dir>` | where the apps keep games (`timelines`) and save downloads (`Downloads`), rather than a new temporary directory; with `both`, each app gets one under it |
| `--out <dir>` | also write each shot to `<dir>/<app>/<NN>-<label>.txt` |
| `--log` | print what the web page and its workers, where .NET writes, logged and threw |

The terminal app runs in its home with `HOME` set to it, so it never touches
your games or downloads. The web app gets a fresh Chrome profile, its downloads
are saved in its home, and its IndexedDB is filled from the home's `timelines`
before the page opens and written back there when the run ends, so the games
either app kept are files to read or diff afterwards. The page's file dialog,
which importing games opens, takes the newest file in its home's `Downloads`
that it accepts, the file the terminal app lists first, so the same keys import
the same file in both apps.

With `both`, each shot of the terminal app is compared with the web app's, row
by row. The exit code is 0 when every step ran and every shot matched, 1 when a
step failed (its error shows the screen) or shots differ, and 2 for a usage
error, such as a step that isn't one or a directory that isn't there, found
before anything starts.

Examples:

```sh
# Both apps through the menu: expect "0 of 4 shots differ"
nix develop -c node .agents/skills/drive-flip7/drive.ts both .agents/skills/drive-flip7/examples/menu.json

# A seeded game to start other runs with: it is kept under /tmp/seed/timelines
nix develop -c node .agents/skills/drive-flip7/drive.ts terminal '[{ "shot": "simulated", "seconds": 120 }, { "press": "q" }]' \
    --home /tmp/seed -- simulate --player Alice --player Bob,MaximizesExpectedValue --seed 3 --pace 1
nix develop -c node .agents/skills/drive-flip7/drive.ts both my-steps.json --games /tmp/seed/timelines

# Two builds: build main in a worktree of its own, then diff the shots
git worktree add --detach /tmp/main main
nix develop -c dotnet build /tmp/main/ui/terminal
nix develop -c node .agents/skills/drive-flip7/drive.ts terminal my-steps.json --build /tmp/main/ui/terminal/bin/Debug/net11.0 --out /tmp/main-shots
nix develop -c node .agents/skills/drive-flip7/drive.ts terminal my-steps.json --out /tmp/branch-shots
diff -r /tmp/main-shots /tmp/branch-shots
git worktree remove --force /tmp/main
```

Seed games for any screen that lists them: games are named for when they
started, so games made during a run list differently every time.

Some screens differ on purpose:

- What is said once the menu or a game is over: the terminal app prints it once
  it has exited, while the page draws it and asks for a reload.
- The zips to import from: the page lists its file dialog first.
- Anything drawn at random, such as the bots the play form seats.

## players.ts

The players behind `drive.ts`, for scripts of your own, in your scratchpad:
`openTerminal`, `openWeb`, `serveDev` and `serveFolder` start things, every one
of them has a `stop`, and an interrupted script stops them all. `until`,
`settle` and `runSteps` work on either player.

```ts
import { openTerminal, settle, until } from "<repository>/.agents/skills/drive-flip7/players.ts";

const terminal = await openTerminal({ home: "/tmp/leo", args: ["play", "Leo", "--seed", "7"] });

try {
    await until(terminal, "[h]it");
    await terminal.press("h");
    console.log(await settle(terminal));
} finally {
    await terminal.stop();
}
```

## InMemoryHost.fsx

Runs views in `dotnet fsi` on a `Memory` host: `Press`, `Type`, `Until` and
`Settle` work as the steps do, `Frames` and `Frame` keep every frame exactly as
drawn (`plain` strips the styles), `Games`, `Downloads` and `Uploads` are
dictionaries, and `Load` keeps the games under a timelines directory. It
references the terminal app's Debug build in its own checkout.

```fsharp
#load "<repository>/.agents/skills/drive-flip7/InMemoryHost.fsx"
open InMemoryHost

let memory = Memory()
let seats = [ Play.Seat.Person "Leo"; Play.Seat.Bot "Alice" ]
let game = Play.Run memory.Host seats (Some 7) (Some 1) |> Async.StartAsTask

memory.Until "[h]it" |> ignore
memory.Press "h"
printfn "%s" (plain (memory.Settle()))
```

`examples/menu.fsx` walks the tour of `examples/menu.json` and prints the same
screens as `drive.ts`.

To run a scenario on another checkout's build, such as main's in a worktree,
leave the `#load` out of it and load that checkout's copy instead:

```sh
nix develop -c dotnet fsi --load:/tmp/main/.agents/skills/drive-flip7/InMemoryHost.fsx my-scenario.fsx
```

When loading it fails with `FS0764: No assignment given for field ... of type
'Mvu.Host'`, or any other error in `Memory`, `Mvu.Host` has changed shape:
update `Memory` to match `ui/shared/Mvu.fs`, in the change that changed it.
When its `#r` paths find no build, the framework `ui/terminal` targets has
changed: update them to match.

## Traps

- dotnet and Node are on the `PATH` only in the dev shell.
- The terminal app moves no cursor unless `TERM` names a terminal .NET knows,
  such as `xterm-256color`, and asserts an 80 by 24 window; `pty_relay.py`
  sets both.
- Keys reach a view only while it listens. After a key that leaves a screen,
  wait with `until` for the next screen before pressing on, or keys are lost.
- Port 5280 is often the user's own dev server. Never use it, and never stop a
  server you didn't start: `drive.ts` starts its own on a free port and stops
  only that one, even when interrupted.
- Build and serve the web app with the dev shell's dotnet. The copy of the SDK
  with the WebAssembly workload (`~/Library/Caches/dotnet-wasm-sdk`) is only
  for AOT publishes: a Debug build made with it never draws a frame.
- An AOT `dotnet publish ui/web -c Release` that follows a non-AOT Release
  build of it reuses `obj/Release` and dies at startup: delete
  `ui/web/obj/Release` and `ui/web/bin/Release` first.
- The page's canvas holds no text: the web player keeps the frames .NET hands
  to `globalThis.flip7.show`. To see the drawing itself, take a screenshot
  (`Page.captureScreenshot`); for a sharper one start Chrome with
  `--force-device-scale-factor=2`, since `Emulation.setDeviceMetricsOverride`
  breaks the WebGL canvas.
- To fill IndexedDB before the app opens it, run the script on a file the
  server serves as is (`players.ts` uses `lib/xterm/css/xterm.css`): the dev
  server answers any address it doesn't know with the app, which opens the
  store first.
- Downloads in headless Chrome go where `Browser.setDownloadBehavior` says, set
  on the browser's connection, not the page's.
- A replay ingests at the store's pace, 100 ms an instant, so a shot of one
  waits until it is all in; the subcommands take `--pace 1`.
