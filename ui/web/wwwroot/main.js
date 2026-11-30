import { dotnet } from "./_framework/dotnet.js";
import * as storage from "./storage.js";
import { createTerminal } from "./terminal.js";

const canvas = document.getElementById("terminal");
globalThis.flip7 = { ...createTerminal(canvas), ...storage };
canvas.focus();

// Ask that the games kept survive the browser running short of space
navigator.storage?.persist?.();

// The thread pool may run one thread per core, up to 16. A thread started on a
// worker that is still loading never runs (dotnet/runtime#136492), so the
// runtime starts with a loaded worker for each of those, for the six threads
// of its own (.NET's main thread, IO, the finalizer, the pool's gate, timers
// and waits), and a few to spare
const threads = Math.min(navigator.hardwareConcurrency || 4, 16);

const { runMain } = await dotnet
  .withConfig({
    pthreadPoolInitialSize: threads + 10,
    pthreadPoolUnusedSize: 1,
    // Key presses call into .NET from the browser's thread, which the default
    // mode refuses
    jsThreadBlockingMode: "ThrowWhenBlockingWait",
  })
  .withEnvironmentVariable("FLIP7_THREADS", String(threads))
  .withApplicationArguments(location.search)
  .create();

await runMain();
