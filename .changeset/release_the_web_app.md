---
default: patch
---

# Release the web app

Each GitHub release attaches `flip7-web.zip`, the published `ui/web`: a static
site with the engine and Sage compiled ahead of time to WebAssembly, ready for
any host that sends the `Cross-Origin-Opener-Policy: same-origin` and
`Cross-Origin-Embedder-Policy: require-corp` headers. It leaves out
FSharp.Core's messages in languages other than English.
