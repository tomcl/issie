# CLAUDE.md

Guidance for Claude Code (claude.ai/code) working in this repository.

Issie (Interactive Schematic Simulator with Integrated Editor) is a digital circuit design and
simulation application written in F#, transpiled to JavaScript by Fable and run under Electron.

## Building, running, testing

```bash
build.cmd          # Windows: full setup - installs dependencies, builds, starts dev mode
build.sh           # Linux/Mac equivalent

npm run app        # start the app in whichever mode is already compiled - no recompile to switch
npm run dev        # hot reload; Main and Renderer compile in parallel
npm run dev:once   # one-shot compile + app, no watcher; near-instant when nothing changed
npm run debug      # includes assertions - slower
npm run dist       # production binaries
npm run typecheck  # dotnet build of Renderer.fsproj: F# type check without Fable
npm version patch  # release (master only): sync Version.fs, commit, tag, push - CI publishes
                   # (NOT `npm run version`: that runs one hook, raises nothing, and refuses)
```

There is no lint command; the F# compiler is the check.

Fable skips recompiling (or in watch mode, starts the app before the silent background
recompile) only when every `.fs.js` is strictly newer than its `.fs` — see
[docs/BUILD_OPTIMIZATION.md](docs/BUILD_OPTIMIZATION.md). `scripts/refresh-stale-output.js` runs
after every compile to keep that true for a source whose emitted JS did not change. The trap that
remains is that watch mode adds the `DEBUG` define, so alternating `dev`/`dev:once`/`compile`
recompiles on each switch — `npm run app` sidesteps it by going wherever the tree already is.
**When verifying that a change still compiles under Fable, use
`node scripts/dev.js --once --no-app`, not `npm run compile`**: the latter leaves the tree in
`PRODUCTION` and costs whoever runs the app next a full recompile.

**You can see what the running app is drawing.** `npm run dev` opens a DevTools-protocol port, and
`scripts/inspect-canvas.js` reads the canvas through it — the whole draw block model serialised with
the same library that writes `.dgm` files, a readable summary of it, the SVG as rendered, a
screenshot, or arbitrary JavaScript evaluated in the renderer (which can click through the UI). Use
it instead of guessing when the drawing and the model might disagree.
See [docs/dev/inspectingTheCanvas.md](docs/dev/inspectingTheCanvas.md).

**You can drive the running app.** `scripts/drive.js` sends Issie messages, reads its state as
JSON, and waits for the render each message causes - so a sequence of steps needs no sleeps and no
clicking on elements found by their text. `node scripts/drive.js refs` says what is currently
holding a simulation, which neither the DOM nor the heap can reliably answer. Debug build only
(`npm run app -- -d`). Prefer it to synthesising mouse events.
See [docs/dev/drivingTheApp.md](docs/dev/drivingTheApp.md).

**You can make sheets from a program.** A list of components and logical connections, written as
data, becomes a laid-out `.dgm`, project or `.ldgm` library component — from plain .NET, with
nothing running. Use it for test schematics rather than building canvases by hand.
See [docs/dev/sheetDescriptionDsl.md](docs/dev/sheetDescriptionDsl.md).

`npm run test` runs the Expecto suite under `Tests/Issie.Tests` (`dotnet run`, not `dotnet test`).
It reaches the whole of `Renderer.fsproj`, so simulation, parameter resolution, the draw block and
even UI-module helpers can all be tested. Use it: a fix to simulation or parameter behaviour can
be pinned by a test rather than argued about.

**Don't run the whole suite by default — it is 905 tests and ~95s, and one group is seconds.**
Per-group timings and what to run when are in [Tests/README.md](Tests/README.md);
`--filter Issie.<Group>` runs one group:
`dotnet run --project Tests/Issie.Tests -c Release -- --filter Issie.DrawBlock`. The slowest
groups are `Issie.SimpleDesign` (~37s alone) and `Issie.VerilogCompiler` (~23s alone), which
spawns node per parse — run the latter when touching `src/Renderer/VerilogComponent/`, and note it
is skipped automatically when the `CI` environment variable is set (so CI runners never pay for it,
and `CI=true npm run test` is the everything-else run locally: 892 tests, ~80s).

Adding a test file takes two edits, and missing either fails silently: list it in
`Tests/Issie.Tests/Issie.Tests.fsproj` (compile order matters) and add its `tests` value to the
list in `Main.fs`.

## Things the code will not tell you

**Canvas is not the simulation graph.** `CanvasExtractor.fs` bridges them, stripping visual layout
to produce the electrical graph. Treating the two as interchangeable is the most common mistake.

**The fast simulator has three evaluators of the same component semantics** — `EvalReference` (the
specification), `EvalCompiled` (per-component reducers built when the simulation is built) and
`EvalAlgebraic` (the `FData` backend) — over a shared `EvalKernel`. Before changing any of them,
read [docs/dev/simulatorStructure.md](docs/dev/simulatorStructure.md): it has the layering, the two
invariants a compiled reducer depends on, how the three are held to agree, and how to measure
simulation speed without being misled (measure in the app, not under .NET).

**A wire segment has a signed length and no position**, and the wire's shape is decided by two
passes that know nothing of each other: routing (`BusWireRoute.fs`, one wire at a time, pure) and
separation (`BusWireSeparate.fs`, the whole sheet at once, working on a mutable array of `Line`).
[docs/dev/wireRouting.md](docs/dev/wireRouting.md) has both algorithms, the invariant that lets
separation move segments without moving ports, and why the mutation there is deliberate.

**Component creation flows across four files** in this order: `CatalogueView.fs` (user picks a
type) → `Sheet.fs` (mouse placement) → `Symbol.fs` (visual representation and ports) →
`CanvasExtractor.fs` (simulation node).

**A parameterised sheet has no single signature.** It has a family of them, one per set of
bindings, so a custom component instance's port widths are a fact about the INSTANCE, not the
sheet: two instances of one sheet are meant to differ. `CanvasExtractor.signatureOfInstance` is the
only place that works them out, and placement, the properties pane, the simulator's custom
component check and `CustomCompPorts` all go through it — keep it that way. "Instance out of date"
means differs from what its OWN bindings give it; compared against the sheet instead, every
parameterised design reports as changed.

**An array component's ports are not its IO components.** Such a sheet's hardware is several copies
of what is drawn on it (`CommonTypes.ArrayInfo`), so an `Output` gives one port per copy, a
`BusOut` one port as wide as all of them, a `MuxOut` a select input and an output, and a join left
unmatched by any other copy an end of a chain - `ArrayExpand.arrayOutlineOf` derives the lot, and
`CanvasExtractor.parseDiagramSignatureFor` is where the two kinds of sheet meet. **The copy count is
a plain integer and deliberately not a parameter**: it fixes the port LIST, so an array component has
one signature per bindings as every other sheet does, and that is what lets `ArrayElaborate` rewrite
one into two ordinary sheets - a wrapper and a body - before anything else looks at the design. After
that nothing in the simulator has seen an array. **Joins match by label AND channel number**, not by
wire; the number may name only the loop variable and may never be negative. For the UI an array
component is a Verilog component: made from the Catalogue, edited on its own sheet, placed from
there. See [docs/parameterSystem.md](docs/parameterSystem.md).

**Fable emits `.fs.js` and `.fs.js.map` under `build-fable/main` and `build-fable/renderer`, one
tree per project.** When JS behaviour disagrees with the F# you just wrote, read the emitted
`.fs.js`. Each tree mirrors `src/`, so `src/Renderer/UI/Update.fs` becomes
`build-fable/renderer/UI/Update.fs.js`, and each holds its own copy of `src/Shared` and of Fable's
runtime library. That separation is deliberate and load-bearing: both projects compile `src/Shared`,
and when they emitted beside the source instead, the second compiler overwrote the first's output —
which put two copies of Fable's library in one bundle and silently broke every `Map` that crossed
the seam. See [scripts/fable-output.js](scripts/fable-output.js).

**`List.map2` and its relatives are shadowed, everywhere, by `src/Shared/ListPairs.fs`, and they
stop at the shorter list.** F# defines them only for equal lengths and raises otherwise; Fable's
library builds most of them on a `fold2` that truncates, so the same call raised in a test and
quietly returned a truncated answer in the app. The shim settles that in favour of truncating,
because that is what ships and what the code has always relied on — `BusWireRoute` pairs one more
vertex index than there are segments on every wire it routes. The module is `[<AutoOpen>]` and its
inner module is named `List`, so an ordinary `List.zip` resolves there in both projects with no
`open`; nothing at a call site says so, which is why it is here. **A mismatch that means something
must therefore be caught where it means something** — `List.checkedMap3` and its siblings return
`Error` carrying each list's length, which is what the message has to quote;
`WidthInferer`'s `SplitN` case is the worked example. Arrays never needed any of this:
`Array.map2` and friends raise in both runtimes.

**The `Array` sorts are shadowed too, by `src/Shared/ArraySorts.fs`, and they are stable.** F#'s
`Array.sort` family is unstable on .NET and compiles to JavaScript's stable sort under Fable, so
any array sorted on a key that can tie came out differently in the app than in the tests — found
when wire separation laid out the same sheet two different ways from byte-identical input. The
shim settles it in favour of stable, which is what ships. A sort whose tie order carries meaning
should still use a total key rather than lean on stability.

**`src/Shared` is the code both processes compile.** Types and pure logic only: nothing that reaches
the operating system (the renderer may not) and nothing that knows the Elmish model (only the
renderer has one). `ContextMenus.fs` is the shape of it — the menu names and items are shared, while
building an actual Electron menu is `src/Main/ContextMenuBuilder.fs`.

**Paket manages F# dependencies and npm manages JavaScript ones**; the two must stay in sync.

**All file I/O goes through the Electron main process**, not the renderer.

**The Verilog grammar is Nearley**: `VerilogGrammar.ne`, compiled with `npx nearleyc`. The emitter
and the input compiler are separate halves speaking different dialects, and **no external Verilog
tool runs in the test suite** — both are checked only against Issie's own simulator. What is
covered and what is not is in [docs/dev/verilogTesting.md](docs/dev/verilogTesting.md).

## File formats

- `.dgm` — one circuit diagram, JSON. Canvas state is `(Component list * Connection list)`.
- `.ldgm` — one component of a library: an authored header and the text of a `.dgm`. **A sheet
  file is therefore either of two things**, which is why every sheet read and write goes through
  `ComponentLibraries.tryLoadSheetFile` / `writeSheetFile` rather than `FilesIO.saveStateToFile` —
  a directory of them opens as a project and its components are its sheets, saved back in place.
  `ComponentLibraries.isLibraryProject` is how the two are told apart, and it reads the sheets' own
  `FilePath`s. **Which libraries may be edited is a question about where they are**: not the ones
  shipped under `static/libraries`, and not the ones in the user library directory, which is the
  store a saved or imported library ARRIVES in — a copy edited in the form it arrived in agrees
  with nothing. Anywhere else is the user's own work. `ComponentLibraries.isManagedLibrary`.
- `.dprj` — project marker, empty. A library has none and is never offered one: it is told by what
  is in it.
- `.ram` — memory initialisation data.

Sheets are continuously auto-backed-up to a `backup/` subdirectory of the project, as plain `.dgm`
whichever form the sheet itself is in. Closing the project deletes the backups over
`ModelHelpers.Constants.backupLifetimeHours` old.

## Conventions that differ from the defaults

Following the surrounding code is not enough here — the F# defaults would teach the wrong pattern,
and on the first of these the surrounding code is not yet uniform either. Nothing enforces any of
them: there is no linter, and the compiler accepts either style.

- **Write state updates with lens/prism composition** rather than record-copy syntax:
  `model |> Optic.set (sheet_ >-> symbols_ >-> label_) newLabel`. Lenses are defined in
  `ModelType.fs` for every record field. This one is the direction of travel rather than the
  current state: `{ model with … }` still outnumbers `Optic.set` roughly two to one across
  `src/Renderer`. Use optics in new code and when reworking an update you are already changing;
  do not sweep existing ones, which buries the real diff.
- **Strictly immutable.** No `for` loops, no `mutable`, no side effects in model code. Use `map`,
  `fold`, `filter`, pipelines and recursion. Module-level `let mutable` is allowed only for a
  measured performance reason or for state that genuinely is not model state (DOM refs, Electron,
  debug flags) — never as somewhere to park a value until the next message. See
  [docs/mutableState.md](docs/mutableState.md) for the policy, the audit of existing ones, and the
  cleanup list.
- **No nulls** — `Option` and `Result` throughout.
- **A mouse handler records what the pointer is on, and nothing else.** What the schematic then
  shows for it is a pure function of the model, worked out in the view:
  `SheetDisplay.view` takes `overlay` and `highlighted` arguments for exactly this, and
  `WaveSimWaveforms.hoveredHighlight` is the worked example — the waveform hover highlight is
  derived from one field, `HoveredLabel`, on every render. **A pair of do/undo messages for a
  visual effect is the smell**: a paint that must be unpainted has a transition that can be missed,
  arrive out of order, or leave ids of a stale simulation in the sheet's selection where Delete
  will act on them. All three of those were real. `Wire.Color` and `Symbol.Appearance.Colour` are
  stored in the model, and that is legacy — it is what makes the wrong pattern look native. Do not
  add to it.
- **Derive in the view, but hand the renderer back the same object when nothing changed.**
  `renderSymbol` and `renderWire` are memoised with `equalsButFunctions`, which compares props
  field by field and short-circuits on `===`, so an unchanged symbol costs one pointer test. Write
  `if Set.contains sym.Id highlighted then Optic.set … sym else sym`, never an unconditional
  `Optic.set` of a value that is usually the one already there: that is structurally equal but
  reference-different, so every symbol pays a deep record compare every frame, and a real miss
  runs `drawComponent`, which measures text against a browser canvas. Hit rate is the whole game.
  **Allocation is not**: 3000 cons cells measure 15 µs against a ~7 ms render, and Fable fuses
  nothing — `List.map |> List.filter |> List.map` is three passes and three intermediate lists —
  so there is no point trading lists for arrays in a view to save them.

## Common gotchas

- **FastSim masking invariant**: every value stored in a step array is already within its bus
  width. Readers (bus compare, mux selects, memory addressing, waveform extraction) never mask; a
  reducer — in any of the three evaluators, `EvalReference.fs`, `EvalCompiled.fs` and
  `EvalAlgebraic.fs` — must mask its result exactly when the operation can overflow the width
  (add, multiply, not, shift, constants) and not otherwise. Beware width exactly 32 on the uint32
  path: `1u <<< 32` wraps to `1u`, so a `(1u <<< w) - 1u` mask is wrong there — either
  special-case it or rely on uint32 wrap-around.
- **Elmish timing**: some updates need `Cmd.OfAsyncImmediate` with a delay to stay in step with the
  UI.
- **Wire routing** is a complex state machine — exercise edge cases when changing it.
  `DrawBlockTests.fs` builds symbols and routes wires under plain .NET, so an edge case can be a
  test rather than something to click at.
- **Text is measured against a browser canvas**, which is why `DrawHelpers.getTextWidthInPixels`
  creates that canvas on first use and not while the module loads — doing the latter made the whole
  draw block throw `JS only` under .NET, since symbol sizing measures text. Under .NET it instead
  reconstructs the width from a table of per-character advances, which `DrawBlockTests.fs` holds to
  within 1% of widths recorded from a real browser. Measure through that function; do not reach for
  a canvas of your own. Prefer asserting draw block *structure* — ports, edges, overlap,
  orthogonality — since a pixel width is only ever as good as that table.
- **Memory components** need special handling for RAM/ROM initialisation from `.ram` files.
- **Nothing prints unconditionally.** `src/Shared/Log.fs` is the only way to the console:
  `Log.warn` and `Log.error` always show, `Log.dbg Log.Wire $"..."` (and the other categories)
  shows only when that category is on, and `Log.out` is for a Development-menu item whose output
  *is* the point. Categories are switched live, with no rebuild — from the Development > Log menu,
  from `--log=wire,sim` at launch, or from `window.issieLog.on "wire"` in a console. The last few
  hundred lines are kept in a ring buffer readable from outside the app:
  `node scripts/inspect-canvas.js log`. A new `printf` outside a short allowlist fails
  `Tests/Issie.Tests/SourceHygiene.fs`, which is what keeps this true.
- **An exception that reaches the renderer's boundary is a bug, and is kept.** Issie raises
  exceptions everywhere and catches every one of them somewhere specific — the simulator's
  hundreds of `failwithf`s all become an `InternalError` the user can copy. What escapes anyway is
  recorded by the boundary at the top of `Renderer.fs`, which covers the four ways out (`update`,
  `view`, `window`, `promise`), records without recovering, and shows the last ten on
  Info > Bug Reports beside the errors and warnings. Those live in a ring of their own in
  `Log.fs`, separate from the 400-line one, so that turning a debug category on cannot push a
  problem out. **An F# exception carries no stack under Fable** — `Exception` is not a JS `Error` —
  so the `update` entry names the message being handled instead. Fire any of them on purpose with
  `node scripts/drive.js send forceException update|view|promise|callback`, or from
  Development > Play.
- **Timing instrumentation is off by default.** `TimeHelpers.instrumentation` is `Off`; the
  Development > Play menu turns on either per-interval times or the 10-second aggregate table.
  Message and render counts are always kept (five numbers in `Log.fs`) and summarised by the
  `perf` category. Memory monitoring is on the `CheckMemory` message.

## Deliberate choices a tidy-up would break

Each of these looks like something to simplify and is not.

- **A *Fix by …* button applies the fix and restarts the simulation.** Doing only the first turns
  help back into a suggestion.
- **The keyboard shortcut table shown in Info is generated from the dispatch table** the key
  dispatcher reads, for the running platform. It cannot list a key that does not work.
- **Parameter descriptions are compulsory and constraint error text is author-written.** They are
  what someone placing the component reads at the moment they choose a value.
- **Tooltips are written as sentences, not labels.** The net label tooltip teaches the concept; a
  two-word label would not.
- **Library components are materialised into the project, not linked.** A student can open one and
  read it.
- **A drop onto occupied space is refused** rather than silently overlapping two symbols.
- **`EvalReference` is the specification.** Nothing is deleted from it as the other evaluators
  grow; it is what they are checked against.

Known rough edges, kept short and deleted as they are fixed:
[docs/dev/openIssues.md](docs/dev/openIssues.md).
