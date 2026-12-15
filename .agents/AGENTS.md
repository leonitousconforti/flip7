This is Flip7, the card game in F#: a library, and a terminal app and a web app that play it. The git base branch is
`main`. dotnet is only in the dev shell: run commands from the repository root, prefixed with `nix develop -c`.

## Layout

- The library, published to NuGet, is in `src`, and its tests are in `test`.
- The views both apps share are in `ui`: `ui/components`, `ui/screens`, and the MVU runtime in `ui/shared/Mvu.fs`.
- Each app is a host for those views: `ui/terminal` on the console, `ui/web` in the browser on .NET WebAssembly.
- Benchmark scripts are in `benchmark`, and the website is in `docs`.
- Change files are in `.changeset`.
- F# compiles files in the order the `.fsproj` lists them. Add new files there, and new `src` files that a benchmark
  needs to its `#load` list too.
- Inspect nearby code before editing.

## Validation

Use the narrowest validation that covers the change:

| Change type             | Validation                                                                                 |
| ----------------------- | ------------------------------------------------------------------------------------------ |
| Any F#                  | `dotnet fantomas src test ui .agents`, `dotnet build`                                      |
| Library or its tests    | Also `dotnet test --project test --filter-class "*HandTests"`, for the tests that cover it |
| Views in `ui`           | Also a scenario on the in-memory host, with the `drive-flip7` skill                        |
| `ui/terminal`, `ui/web` | Also the app itself, as the `drive-flip7` skill describes                                  |
| TypeScript in `ui/web`  | `dotnet build ui/web`, which type-checks it                                                |
| Docs only               | None                                                                                       |

Run `dotnet tool restore` once before `dotnet fantomas`. CI runs every test and publishes the web app.

Benchmarks are slow: run one only when the change affects what it measures, with a small number of games.

For an ad hoc probe, write an `.fsx` script outside the repository and run it with `dotnet fsi`.

Report any commands that could not be run.

## Style

- Work new behavior into the types and functions that exist before adding parallel ones, and keep the shape of a
  function you rework.
- Keep public API marked `[<Obsolete>]` until asked to remove it.
- In TypeScript, write functions as `const` arrows and export them in one `export { ... }` at the end of the file.

## Pull Requests

A pull request that changes the library or an app adds a change file, as `.changeset/README` describes. Keep its
description short.

## Generated Files

Do not edit generated output directly.

Knope writes `CHANGELOG.md` and the version in `Directory.Build.props` from the change files. The scripts in
`ui/web/wwwroot` are compiled from `ui/web/*.ts`, and `ui/web/wwwroot/lib` is restored from `ui/web/libman.json`.
