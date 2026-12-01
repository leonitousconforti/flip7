---
default: patch
---

# Run the web app from any static host

The web app isolates itself where the server doesn't send the
`Cross-Origin-Opener-Policy` and `Cross-Origin-Embedder-Policy` headers its
threads need: `coi-serviceworker.js` registers a service worker that adds them
and reloads the page. `flip7-web.zip` now runs from any static host over HTTPS,
such as GitHub Pages, which serves it at
<https://leonitousconforti.github.io/flip7/web/>.
