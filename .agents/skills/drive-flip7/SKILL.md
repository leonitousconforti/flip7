---
name: drive-flip7
description: Run flip7's UI views in dotnet fsi on a host in memory, pressing keys and reading the frames they draw. Use it to see a UI change working, or to diff the frames two builds draw. It also says when to test the web app in Chrome, or the terminal app in a pseudo-terminal, and what that takes.
---

# Driving flip7's views

Both apps run the same views from `ui/`, each on a host of its own: the
terminal app on the console (`ui/terminal`), the web app in the browser
(`ui/web`). `InMemoryHost.fsx` runs the views in `dotnet fsi` on a host in
memory instead: it keeps every frame drawn, takes the keys a script presses,
and keeps games, downloads and uploads in dictionaries. For a change to what a
screen shows or how it behaves, checking it there is enough.

Paths below are from the repository root.

## Setup

Run commands in the dev shell, which has dotnet: prefix them with
`nix develop -c`, or use a shell direnv has loaded. The host references the
terminal app's Debug build in its own checkout, so build that first:

```sh
nix develop -c dotnet build ui/terminal
```

## Scenarios

A scenario is an F# script, in your scratchpad, that loads the host, runs a
view on it, presses keys and prints the screens it wants to see:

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

```sh
nix develop -c dotnet fsi my-scenario.fsx
```

| Member | Does |
| --- | --- |
| `Host` | the host to run views on, such as `Main.Run memory.Host` for the menu |
| `Press "ArrowDown"` | presses a key: `Enter`, `Escape`, `Backspace`, `Space`, `ArrowUp`, `ArrowDown`, `ArrowLeft`, `ArrowRight`, `Home`, `End`, `PageUp`, `PageDown`, or one character |
| `Type "Leo"` | presses each character |
| `Until "text"` | waits until the frame drawn last shows the text, and answers it |
| `Settle()` | waits until a frame has been drawn, it has stayed the same for 400 ms and no spinner shows, and answers it: what a view shows once it is done with the keys pressed so far |
| `Frames`, `Frame` | every frame drawn, and the last, styles included: `plain` strips them |
| `Games`, `Downloads`, `Uploads` | the games kept, the files downloaded, and the files at hand to upload, as dictionaries |
| `Load "<timelines>"` | keeps the games kept under a timelines directory |

`Until` and `Settle` give up after 60 seconds, or the seconds given, showing
the frame drawn last.

`examples/menu.fsx` keeps a game to list, then tours the menu and prints each
screen.

## Diffing two builds

Run the same scenario on each build, with each checkout's own copy of the
host, and diff what they print. For that, leave the `#load` out of the scenario,
keeping `open InMemoryHost`, and load the host on the command line:

```sh
git worktree add --detach /tmp/main main
nix develop -c dotnet build /tmp/main/ui/terminal
nix develop -c dotnet fsi --load:/tmp/main/.agents/skills/drive-flip7/InMemoryHost.fsx my-scenario.fsx > /tmp/main.txt
nix develop -c dotnet fsi --load:.agents/skills/drive-flip7/InMemoryHost.fsx my-scenario.fsx > /tmp/branch.txt
diff /tmp/main.txt /tmp/branch.txt
git worktree remove --force /tmp/main
```

Print frames without `plain` to diff their styles too.

When loading the host fails with `FS0764: No assignment given for field ... of
type 'Mvu.Host'`, or any other error in `Memory`, `Mvu.Host` has changed shape:
update `Memory` to match `ui/shared/Mvu.fs`, in the change that changed it.
When its `#r` paths find no build, the framework `ui/terminal` targets has
changed: update them to match.

## Traps

- dotnet is on the `PATH` only in the dev shell.
- Keys reach a view only while it listens. After a key that leaves a screen,
  wait with `Until` for the next screen before pressing on, or keys are lost.
- Seed games for any screen that lists them, under fixed names, as
  `examples/menu.fsx` does: games are named for when they started, so games
  made during a run list differently every time.
- A replay reads its game in at a pace, 100 ms an instant unless it is given
  one, and `Settle` waits until it is all in: seed short games, or pass the
  views that take a pace `Some 1`.

## Testing the apps themselves

The in-memory host runs the views and nothing else. It never runs the web app's
own code in `ui/web` (`BrowserBindings.fs`, `main.ts`, `terminal.ts`,
`storage.ts`, downloads, uploads, and what a trimmed publish keeps), nor the
terminal app's in `ui/terminal` (the console, games on disk, Downloads and the
subcommands). For a visual change, the in-memory host is all it takes. When
you're fixing a bug or building a feature in one of the apps themselves, test
that app too, with a script of your own in your scratchpad:

- Serve the web app with the dev shell's dotnet, on a free port:
  `ASPNETCORE_URLS=http://127.0.0.1:<port> dotnet run --project ui/web --no-launch-profile`.
  Port 5280 is often the user's own dev server: never use it, and never stop a
  server you didn't start. Serve a publish with the headers its threads need:
  `Cross-Origin-Opener-Policy: same-origin` and
  `Cross-Origin-Embedder-Policy: require-corp`.
- The SDK copy with the WebAssembly workload (`~/Library/Caches/dotnet-wasm-sdk`)
  is only for AOT publishes: a Debug build made with it never draws a frame. An
  AOT publish that follows a non-AOT Release build dies at startup: delete
  `ui/web/obj/Release` and `ui/web/bin/Release` first.
- Drive the page in a headless Chrome with a fresh profile, over the DevTools
  protocol, which Node's global `WebSocket` can talk. Press keys with
  `Input.dispatchKeyEvent`, a `rawKeyDown` then a `keyUp`, each with the `key`
  and its `windowsVirtualKeyCode`.
- The canvas holds no text: `main.ts` hands .NET its `show` function on
  `globalThis.flip7`, so wrap it from `Page.addScriptToEvaluateOnNewDocument` to
  keep the frames. To see the drawing itself, take a screenshot; for a sharper
  one, start Chrome with `--force-device-scale-factor=2`, since
  `Emulation.setDeviceMetricsOverride` breaks the WebGL canvas.
- To fill IndexedDB before the app opens it, open a file the server serves as
  is, such as `lib/xterm/css/xterm.css`, then import `storage.js` there and
  call its `write`: the dev server answers any address it doesn't know with the
  app, which opens the store first.
- Downloads go where `Browser.setDownloadBehavior` says, set on the browser's
  connection, not the page's. Answer the file dialog with
  `Page.setInterceptFileChooserDialog` and `DOM.setFileInputFiles`.
- The terminal app reads keys from a terminal: run it in tmux, which the dev
  shell has, on a tmux server of its own. Give it the 80 by 24 window the Debug
  build asserts, a `TERM` .NET knows, or it moves no cursor, and a scratch
  `HOME`, so its games and downloads land there, not in the user's:

  ```sh
  tmux -L flip7 new-session -d -s app -x 80 -y 24 \
      "HOME=<scratch> TERM=xterm-256color dotnet ui/terminal/bin/Debug/net11.0/Flip7.UI.Terminal.dll"
  tmux -L flip7 send-keys -t app Down Enter   # or Escape, BSpace, Space, Home, End, PPage, NPage, h
  tmux -L flip7 capture-pane -t app -p        # prints the screen, with -e its styles too
  tmux -L flip7 kill-server
  ```

  Poll `capture-pane` until the next screen shows before pressing on.
