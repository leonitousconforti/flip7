---
default: major
---

# Stop shipping F# sources for Fable

The package no longer carries its F# sources under `fable/`, so Fable can no
longer compile it. Use the assembly instead, which also runs in a browser on
.NET's WebAssembly runtime.
