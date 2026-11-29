# Memory usage analysis (issue #254)

This document collects the findings of a memory investigation for
[issue #254](https://github.com/expln/metamath-lamp/issues/254) ("Potential memory leak").
It is meant to be given as context to agents that will implement the fixes, one fix per session.
Nothing described here has been implemented yet; the working tree was clean when the analysis was done.

## 1. Summary

The issue reports that repeatedly loading set.mm, opening a proof, and reloading
makes Firefox grow by about 3 GB per cycle (3 → 6 → 9 GB, then a plateau) and eventually crash on an 8 GB machine.

There is no unbounded leak, but there are three classes of problems:

1. **Large per-instance data structures** that are duplicated in several places
   (main thread, worker, and every open proof explorer tab).
   The biggest one is `frms` (`MM_substitution.prepareFrmSubsData`), which costs about 250 MB per instance.
2. **Retention of the previous context after a reload.**
   After set.mm is reloaded, the main thread keeps a full second copy of the old AST, contexts and `frms`
   (about 700 MB in Firefox), plus a pinned copy of the first loaded file text.
   This is bounded (one old version), which explains the plateau in the issue.
3. **Inefficient string storage in Firefox.**
   The file is read with `FileReader.readAsBinaryString`, which produces a two-byte (UTF-16) string,
   so every token cut from it is two-byte too, even though set.mm is pure ASCII.

The recommended order of fixes is given in section 6.

## 2. Data flow relevant to memory

- The file text is read on the main thread (`Expln_React_TextFileReader.res`)
  and stored in the context selector state (`mmSingleScope.fileText`).
- The text is sent to the worker (`MM_wrk_ParseMmFile`), which parses it and sends the AST back.
  The main thread keeps the AST in `mmSingleScope.ast` and in `preCtxData.srcs[].ast`.
- On "Apply changes" the AST is sent to the worker again (`MM_wrk_LoadCtx`),
  the worker builds an `mmContext` and sends it back (a full structured clone).
- The main thread builds `preCtxData` in `MM_wrk_pre_ctx_data.preCtxDataUpdate`:
  `ctxOptimizeForProver` produces `full` and `min` contexts,
  then `prepareFrmSubsData(~ctx=ctxMin)` builds `frms`, plus `parenCnt` and other data.
- When an editor first needs the worker (for example "Unify all"),
  `MM_wrk_ctx_proc.beginWorkerInteractionUsingCtx` sends `preCtx` (the `min` context) to the worker,
  which keeps it in `preCtxCache` and builds its own `frms`, `parenCnt` etc. (`makeWrkPrecalcData`).
- Every proof explorer tab (`MM_cmp_pe_frame_full`) loads its own context via `loadFrameContext`
  (the AST is sent to the worker again, a new context comes back),
  then runs `ctxOptimizeForProver` and `prepareFrmSubsData` on it (`createInitialState`, around line 184).
- All transfers between the main thread and the worker are structured clones
  (`MM_wrk_api.serialize` is `%identity`), so every transfer creates a full copy plus a serialization buffer.
  Structured clone preserves shared object identity inside one message, but it does not deduplicate strings.

## 3. Measurements in V8 (Node.js)

Measured with Node 20 using the compiled `.res.js` modules
and the local `/home/aidev/metamath/set.mm` (52 MB, pure ASCII).
Each structure was measured in a fresh process to avoid GC noise
(in-place stripping of fields gave misleading numbers).

| Structure | Size |
|---|---|
| File text | 52 MB |
| Parsed AST (after structured clone) | 187 MB |
| AST without comments | 168 MB |
| AST without proofs | 110 MB |
| Loaded `mmContext` (after structured clone) | 280 MB |
| `frms` built from one context | 256 MB |

Breakdown of one cloned `mmContext` (fields of all 51,525 frames):

| Frame field | Size |
|---|---|
| `hyps` | 110 MB |
| `proof` | 78 MB |
| other frame fields (`frameVarToSymb`, `varTypes`, `varHyps`, `label`, …) | 52 MB |
| `disj` | 20 MB |
| `asrt` | 16 MB |
| `descr` | 11 MB |
| `descrNorm` | 10 MB |

Breakdown of `frms` (`frmSubsData` per frame):

| `frmSubsData` field | Size |
|---|---|
| `varGroups` | 96 MB |
| `frmConstParts` | 67 MB |
| `constParts` | 56 MB |
| `subs` | 23 MB |
| `hypsE` | 6 MB |

Other facts:

- Frames contain 381,495 hypothesis objects, but only 89,790 distinct ones (by type + label + renumbered expr).
  Interning them in a simulation reduced one cloned context from 280 MB to 205 MB.
- Proofs contain 1,568,322 label strings, but only 43,415 distinct labels.
  Interning does not survive structured clone (strings are copied), so this is not an easy win.
- Compressed proof blocks total 18.6M characters.
- In the worker, before cloning, `descrNorm` strings are V8 ropes (cons strings) produced by
  `normalizeDescr` (`trim → toLowerCase → replaceAll`).
  They take about 112 MB until flattened; cloning flattens them to about 10 MB.
  This only affects transient memory in the worker.

## 4. Measurements in Firefox (about:memory reports)

The user saved `about:memory` reports into `/home/aidev/tmp/mm-lamp-memory-reports`
(gzipped JSON, `version 1`, one report per step, plus a `_minimized` variant
taken after "Minimize memory usage").
mm-lamp ran in its own content process (`webIsolated=https://expln.github.io`), loaded from `expln.github.io/lamp/dev`.

Steps performed by the user:

1. Just loaded the page.
2. Selected a local set.mm in the context selector, did not apply.
3. Clicked "Apply changes".
4. Opened 4 proof explorer tabs.
5. Closed the 4 proof explorer tabs.
6. Ran "Unify all" in an editor.
7. Reloaded set.mm (trash icon, re-add the file, "Apply changes").
8. Collapsed and expanded the context selector, switched tabs (to force re-renders).

mm-lamp process, minimized reports, MB.
"JS data" is the sum of arrays, objects and strings of the main thread,
excluding the set.mm text string (see the note below the table).

| Step | Resident | Arrays | Objects + slots | Strings (2-byte) | Main-thread JS data | Worker |
|---|---|---|---|---|---|---|
| 1 | 313 | 5 | 70 | 0 | ~110 | – |
| 2 | 717 | 26 | 122 | 125 | ~300 | 2 |
| 3 | 1,334 | 308 | 303 | 152 | ~730 | 2 |
| 4 | 3,429 | 1,027 | 940 | 388 | ~2,500 | 2 |
| 5 | 1,487 | 308 | 302 | 152 | ~730 | 2 |
| 6 | 1,903 | 308 | 301 | 152 | ~730 | 397 |
| 7 | 2,830 | 590 | 525 | 304 | ~1,420 | 397 |
| 8 | 2,828 | 589 | 524 | 304 | ~1,420 | 397 |

Conclusions:

- Loading set.mm costs about 0.6 GB resident in the main thread; this is not worse than V8.
- **Each proof explorer tab costs about 460 MB of JS data (about 520 MB resident).**
  Closing the tabs frees everything (step 5), so the explorer does not leak.
- The worker is empty until it is first used; after "Unify all" it holds about 400 MB (context + `frms`).
  Before minimizing, the worker also showed about 180 MB of garbage from parsing and loading.
- **After a reload (step 7) the main thread holds two complete copies** of the AST, contexts and `frms`,
  and two copies of the set.mm text (`copies=2` in the report).
  Forcing re-renders of the context selector and switching tabs (step 8) did not release anything.
- The browser's main (parent) process stayed around 500 MB in this sequence.
  An earlier observation of 4.9 GB in the parent process was not reproduced and is not explained.
- All strings derived from set.mm are stored as **two-byte** strings in Firefox
  (for example `"|-"`, `"wcel"`, `"->"`), while string literals from the JS code are Latin-1.
  Two-byte storage doubles the character data and makes short tokens use the larger string cell
  (two-byte inline strings hold up to 3 chars in the thin cell, Latin-1 up to 7).
- The set.mm text string is reported as 2,048 MB (4,096 MB with 2 copies).
  This is overstated: the whole process was only 1.3 GB resident at that time.
  It is probably a large reserved buffer coming from `readAsBinaryString`.
  The real character data is about 104 MB per copy (52M chars × 2 bytes).

## 5. Heap snapshot analysis (what retains the old data after a reload)

The user saved a Firefox DevTools heap snapshot taken after step 8:
`/home/aidev/tmp/mm-lamp-memory-reports/after_step_8.fxsnapshot`
(gzipped, 968 MB uncompressed, 21.4M nodes, 40.9M edges).

### 5.1 How the snapshot was analyzed

The `.fxsnapshot` format is a gzipped stream of varint-length-prefixed protobuf messages
(`devtools/shared/heapsnapshot/CoreDump.proto`): one `Metadata`, then `Node` messages, the first being the root.
Relevant `Node` fields: `id`=1, `typeName`=2 / `typeNameRef`=3 (two-byte strings),
`size`=4, `edges`=5, `jsObjectClassName`=7 / `jsObjectClassNameRef`=8 (one-byte strings),
`coarseType`=9, `scriptFilename`=10 / 11 (one-byte), `descriptiveTypeName`=12 / 13 (two-byte).
`Edge` fields: `referent`=1, `name`=2 / `nameRef`=3 (two-byte).
Each `*Ref` indexes a table of previously seen strings, one table for two-byte and one for one-byte strings.
String contents are not stored in the snapshot, only sizes,
so objects were identified by their property names and by identity.

A streaming decoder was written in Node (parsing took about 12 s and fit in about 3 GB of memory).
It and the analysis scripts are in `scripts/heap-snapshot` (see section 9).
The approach: decode into typed arrays, resolve edge referent ids to node indices via a sorted id array,
then run BFS for shortest retaining paths and build a reverse adjacency to walk retainers upwards.
Note that whole-graph reachability is useless here because the window global reaches everything;
walking direct retainers upwards and checking which objects React hook state refers to was what worked.

### 5.2 Which copy is current

Three `preCtxData` objects exist (objects with both `ctxV` and `frms` fields):

- The **current** one: React hook state (`memoizedState`, `baseState`, `lastRenderedState`)
  and component props (`memoizedProps`, `pendingProps`) refer to it.
  Its `srcs[0].ast` is the AST of the context selector's current `mmScope`, which holds the current text.
- The **stale (pre-reload)** one: no React state or props refer to it.
  It has its own AST, `full` and `min` contexts and `frms`.
- An empty one (the initial `preCtxDataMake` value); it is small.

### 5.3 Retainer 1: the worker `onmessage` handler pins the first loaded file text

The stale set.mm text is retained through a native callback root (`mCallback`, a DOM `CallbackObject`)
whose function's scope chain is:

- a block scope holding `beginWorkerInteraction`'s locals (`id`, `localSendToWorker`);
- the `beginWorkerInteraction` call scope (`procName`, `onResponse`);
- the `MM_wrk_client` module scope (`webworkerRef` holding the `Worker`, the `clients` array, `MM_wrk_api` imports).

The only natively held closure that fits is `webworker["onmessage"]` in `MM_wrk_client.sendToWorkerPriv`.
Apparently the production minifier inlined `sendToWorkerPriv` into `beginWorkerInteraction`,
so the `onmessage` closure is created inside the scope of the worker interaction that first created the worker.
Through `onResponse` it reaches `MM_wrk_ParseMmFile.beginParsingMmFile`'s callbacks
and then `parseSingleScope`'s `onDone` closure, which holds the pre-parse `mmSingleScope` with `fileText`.

Consequences:

- The text of the first parsed file stays alive until the worker is terminated
  (`MM_wrk_client.terminateWorker`, called by the "terminate" button of progress dialogs).
- After a termination, the next interaction that creates a worker gets pinned instead.
- If that first interaction were a context load (`MM_wrk_LoadCtx`), its scopes (with ASTs) would be pinned,
  which is much bigger than a file text.

### 5.4 Retainer 2: stale props of editor statement components pin the previous `preCtxData`

Every retaining path to the stale `preCtxData` has the same shape:

```text
HTMLSpanElement (inside an editor statement)
  -[__reactFiber$…]-> fiber -[return]-> parent fiber -[pendingProps]-> props
  -[onLongClick]-> closure -> editor render scope (variable `ne`) -> stale preCtxData
```

Explanation:

- React keeps two fibers per component (current and alternate).
  A DOM node's `__reactFiber$…` key can point to the alternate, whose props are from the render before the last one.
- `MM_cmp_user_stmt` is memoized with `propsAreSame` (`MM_cmp_user_stmt.res:616`).
  It compares `preCtxVer`, so the statements re-render once after a context change.
  After that single re-render the alternate fibers still hold the props from before the reload.
- Those props contain callbacks such as `onLabelEditRequested`, `onTypEditRequested`, `onJstfEditRequested`
  (passed as `onLongClick`), created in the editor render (`MM_cmp_editor.res`, around line 2130).
- In SpiderMonkey (and V8), all closures created in one function invocation share one environment object
  that contains every variable captured by any of them.
  So a single stale callback keeps the whole old render scope alive, including `state.preCtxData`
  with its AST (via `srcs`), `full` and `min` contexts and `frms`.
- The retention is bounded to one old version: it disappears when the statements re-render again.
  Collapsing the context selector or switching tabs does not re-render the memoized statements.
  This matches the plateau reported in the issue.

### 5.5 Things that were checked and ruled out

- `MM_api_editor.editorsData` (module-level map, one entry per editor) holds the **current** `preCtxData`.
- `MM_api_editor.stateCached` / `stateJsonCached` were empty (the user did not use macros or MCP).
  Note that they do keep a whole `editorState` per tab when `editor.getState` is called through the API,
  so they would also retain an old `preCtxData` after a context reload until the next `getState` call.
  This is a latent issue worth fixing together with fix 2 (see section 6).
- The context selector's `prevState` is replaced with the new scope in `actNewCtxIsReady`
  (`MM_cmp_context_selector.res:521-528`) and is not the retainer.
- The editor undo history (`MM_editor_history`) stores only text snapshots, not contexts.
- Inactive tabs stay mounted (hidden with `display:none`, `MM_cmp_root.res:862`), so they do receive updates.
- `MM_api_explorer.lastSearchResult` holds frames of the context it was computed for; it is small.

## 6. Proposed fixes, in suggested order of implementation

The order balances savings, effort, and risk.
Fixes 1 and 2 target what grows on every reload (the issue's scenario);
fix 3 gives the largest steady-state savings; the rest are smaller wins.

| # | Fix | Expected savings (Firefox) | Effort / risk |
|---|---|---|---|
| 1 | Top-level worker `onmessage` handler | ~104 MB pinned text (more if the first worker job was a context load) | Tiny / low |
| 2 | Release heavy data of the old `preCtxData` after a context change | ~700 MB in the reload workflow | Small–medium / medium |
| 3 | Lazy unification data in `frmSubsData` | ~240 MB in the main thread and ~240 MB per open explorer tab | Medium, mechanical / medium |
| 4 | Intern identical hypotheses in `createFrame` | ~27% of every context copy (~75 MB per copy in V8) | Small / low–medium |
| 5 | Read files with `file.text()` instead of `readAsBinaryString` | Up to half of string memory (~150–400 MB in the reports) | Tiny / low, must be verified |
| 6 | Drop `fileText` for local files after parsing | ~104 MB (Firefox, two-byte) | Tiny / low |

### Fix 1: top-level worker `onmessage` handler

File: `src/metamath/worker/MM_wrk_client.res`.

- Move the body of `webworker["onmessage"] = msg => {...}` into a top-level function,
  for example `let onWorkerMessage = msg => {...}`, and assign `webworker["onmessage"] = onWorkerMessage`.
- The handler only uses module-level values (`clients`), so it does not need any per-call scope.
- It may also be worth making sure the minifier cannot inline the worker creation into a closure scope again,
  for example by keeping worker creation in its own top-level function that is called from `sendToWorkerPriv`.
- Verification: in the production build, load set.mm, reload it, minimize memory in `about:memory`,
  and check that the report shows `copies=1` for the set.mm string after fix 6 or after the old scope is gone.
  A heap snapshot can confirm that no `mCallback` root reaches a `fileText`.

### Fix 2: release heavy data of the old `preCtxData`

Goal: when the root replaces `preCtxData` with a new one, the old object should no longer reference
the AST, contexts and `frms`, so stale closures (section 5.4) only pin a nearly empty object.

Relevant code:

- `MM_wrk_pre_ctx_data.res`: `type preCtxData`, `preCtxDataMake`, `preCtxDataUpdate`.
- `MM_cmp_root.res`: the root state holds `preCtxData` (`createInitialState`, `setState` around line 59),
  and passes it to every tab (`preCtxData=state.preCtxData`).
- `MM_cmp_editor.res`: `actPreCtxDataUpdated` (around line 384) switches the editor to the new `preCtxData`.

Possible approaches:

- Make the heavy fields disposable, for example `mutable` fields (`srcs`, `ctxV`, `frms`, `parenCnt`,
  `asrtSyntaxTrees`, …) or a single mutable holder record, and clear them on the old object
  after the new `preCtxData` has been committed (for example in a `useEffect` in the root
  that remembers the previous value).
- Note that `ctxV` and `settingsV` are `version` records; the version numbers must stay valid
  because components compare `preCtxData.ctxV.ver` and `preCtxData.settingsV.ver`.

Risks to handle:

- In-flight operations that started with the old `preCtxData` (bottom-up prover, unify all, syntax tree building,
  explorer searches, API calls) must not crash if the data is cleared while they run.
  Options: delay the release until such operations finish,
  or make every consumer tolerate a released object (it is going to be discarded anyway).
- Settings changes also produce a new `preCtxData` via `preCtxDataUpdate(~settings)`.
  The context part may be shared between the old and the new object in that case.
  Only release objects that are not referenced by the new `preCtxData`.

Related latent issue: `MM_api_editor.stateCached` (`MM_api_editor.res:128`) stores a whole `editorState` per tab.
It should store only what is needed to validate the cache (for example the state object identity in a `WeakRef`,
or a version number), or be cleared when the context changes.

Verification: repeat steps 3, 6, 7 of section 4 and check that step 7 is close to step 6
(no doubling of arrays, objects and strings).

### Fix 3: lazy unification data in `frmSubsData`

File: `src/metamath/mm-utils/MM_substitution.res` (`type frmSubsData`, `prepareFrmSubsDataForFrame` at line 540,
`prepareFrmSubsData` at line 575).

- Today every frame gets `frmConstParts`, `constParts`, `varGroups` and `subs` up front (about 240 of 256 MB).
- The main thread and explorer tabs use `frms` mostly for lookups by label or order
  (`frmsGetByLabel`, `frmsSize`, `sortFrames`, `frmsSelect`), and unify only a few frames.
- Compute these fields on first use, for example store `mutable unifData: option<...>`
  and access it through a function like `frmGetUnifData(frm)`.
  Renaming or hiding the fields makes the compiler list every call site.
- Call sites that read the fields directly (about 20):
  `MM_asrt_apply.res` (lines ~172–238, 336–341, 419–427, 510–626),
  `MM_provers.res` (lines ~42–45, 594–597),
  `MM_apply_asrt_matcher.res` (lines ~57–93),
  `MM_cmp_unify_bottom_up.res` (lines ~125–128),
  `MM_wrk_editor_substitution.res` (lines ~182–185).
- `constParts`, `varGroups` and `subs` are mutable scratch buffers used during unification.
  Each frame must keep its own instance, as today; they must not be shared between frames.
- `numOfHypsE` and `hypsE` are cheap and can stay eager (`numOfHypsE` is used for sorting and checks).
- The worker usually ends up computing most frames while proving, so its memory stays similar.
  The big savings are in the main thread and in every explorer tab.
- Watch for performance: the check on first use is in hot unification loops.
  Keep it a cheap `switch` on an option, and run the provers' integration tests.

Verification: unit and integration tests (`npm run compile-test-all-unit`, `npm run compile-test-all-int`),
plus an `about:memory` report after opening 4 explorer tabs (step 4 of section 4).

### Fix 4: intern identical hypotheses

File: `src/metamath/mm-utils/MM_context.res`.

- In `createFrame` (around line 1216), hypotheses are renumbered per frame:
  `mandatoryHypotheses->Array.map(renumberVarsInHypothesis(ctxToFrameRenum, _))`.
- While `loadContext` runs, keep a lookup table from `typ + label + renumbered expr` to a hypothesis object
  and reuse an existing object when the key repeats.
  A module-level `ref<option<Belt_HashMapString.t<hypothesis>>>` set at the start of `loadContext`
  and reset at the end (also on exceptions) is the simplest approach.
  Without the table (for example in editors), `createFrame` behaves as today.
- Structured clone preserves shared identity inside one message,
  so the savings carry over to the main thread, the worker, and explorer tabs.
- **Required companion change:** `moveConstsToBegin` (around line 1481) mutates expressions in place
  via `renumberConstsInExpr` for `frame.hyps`, `frame.asrt` and `frame.varTypes`.
  With shared hypotheses, an expression would be renumbered once per frame that shares it.
  Track already processed arrays by identity (for example a JS `Set` of array references)
  and renumber each array only once.
- Observation: `ctxOptimizeForProver` → `ctxUpdate` makes shallow copies of frames,
  so `ctxMin` shares hypothesis arrays with `ctxFull`, and `moveConstsToBegin` runs on both.
  This works today only because the second renumbering is effectively the identity.
  Keep this in mind when changing `moveConstsToBegin`.
- `frmConstParts` (immutable) could later be cached per shared hypothesis as well, but that is optional.

Verification: `MM_context_test.res` has `moveConstsToBegin` tests; run unit and integration tests.

### Fix 5: read files with `file.text()`

File: `src/rescript-utils/main/react-components/Expln_React_TextFileReader.res` (line 11).

- `readAsBinaryString` maps each byte to one character, which produces a two-byte string in Firefox
  and also garbles any non-ASCII UTF-8 content (for example in comments).
- Replace it with `file.text()` (or `readAsText`, or `TextDecoder` on `file.arrayBuffer()`).
- It is not certain that Firefox stores the result as Latin-1.
  Verify with an `about:memory` report after loading set.mm:
  short tokens like `"|-"` should be listed under `latin1` instead of `two-byte`.
- If the result is still two-byte, an alternative is to build the string in JS from bytes
  (for example `String.fromCharCode` over chunks of a `Uint8Array`), which yields Latin-1 strings.
  That keeps the current byte-to-char behavior, so it does not fix the non-ASCII issue.

### Fix 6: drop `fileText` for local files after parsing

File: `src/metamath/ui/MM_cmp_context_selector.res`.

- In `parseSingleScope` (around line 218), in the `Ok((ast, allLabels))` branch,
  set `fileText` to `Some(UseAst)` for local files.
- For local files the text is not used after parsing:
  `loadMmFileTextForSingleScope` already uses `UseAst` for local sources,
  and `loadedTexts` (around line 1001) reuses texts only for web sources.
- Keep the text for web sources, where it avoids downloading the file again.
- This also prevents any leftover closure or component from pinning the 52M-character text.

## 7. Other possible improvements (not easy)

- Keep the AST only in the worker.
  The main thread would no longer hold about 190 MB of AST,
  and the AST would not be cloned to the worker on every context load and explorer tab.
  The context selector uses the AST for includes (`collectIncludesToLoadInAst`, `replaceIncludesInAst`)
  and labels (`getAllAstrLabels`), so this is a real refactor.
- Avoid the round trip of the context: the worker builds the context in `MM_wrk_LoadCtx`, sends it to the main thread,
  and later receives `preCtx` back via `SetPreCtx`.
  The steady state is the same, but transient memory and time would drop.
- Explorer tabs: each tab builds its own context and `frms`.
  After fix 3 the cost is lower; sharing more with the main `preCtxData` would need a design change.
- Proof label strings (1.57M strings, 43k distinct) cannot be deduplicated across structured clone.
  A different proof representation would be needed.

## 8. How to verify fixes in Firefox

The workflow used in this analysis:

1. Open mm-lamp in a fresh tab (ideally a fresh content process).
2. Perform the steps of section 4 (load, apply, open explorer tabs, close them, unify, reload).
3. After each step, open `about:memory`, click "Minimize memory usage",
   then "Measure and save…", and save the report with a numbered descriptive name.
4. Compare the mm-lamp process's arrays, objects, strings, worker and resident memory between steps.
5. For retention questions, take a heap snapshot in DevTools (Memory tab → Take snapshot → Save)
   and analyze it as described in section 5.1.

Useful report paths inside the JSON (`reports[]` entries with `process`, `path`, `kind`, `units`, `amount`):

- `resident`, `explicit/...` (bytes, `units == 0`).
- `explicit/window-objects/.../js-realm(...)/classes/class(Array|Object|Function)/objects/...` for the main thread.
- `explicit/window-objects/.../js-zone(...)/strings/...` for strings, split into `latin1` and `two-byte`,
  with notable strings listed individually as `string(length=..., copies=..., "...")`.
- `explicit/workers/workers(expln.github.io)/worker(...)/...` for the web worker.

## 9. Scripts

All scripts used in this analysis are in `scripts/`, next to this file.
They are throwaway investigation tools: short, uncommented and not part of the build or the tests.
The snapshot decoder writes about 1 GB of binary files into whatever directory you run it from, 
so run it from a scratch directory.

### 9.1 V8 measurements (`scripts/v8`)

These scripts load the compiled ReScript modules from `src/metamath` (run `npm run compile` first).
They read set.mm from the path in the `SET_MM` environment variable (default: `set.mm` in the current directory).
They need `--expose-gc` and a large heap, for example:

```bash
cd memory-usage-analysis/scripts/v8
SET_MM=/path/to/set.mm node --expose-gc --max-old-space-size=8000 ctx-field-sizes.js hyps
```

| Script | What it measures |
|---|---|
| `ast-and-ctx-clone-sizes.js` | Text, AST, cloned AST, context, cloned context, measured cumulatively |
| `ast-variants-sizes.js` | Cloned AST, with arg `ast`, `astNoComments` or `astNoProofs` |
| `ctx-field-sizes.js` | One frame field of a cloned context (arg: `descr`, `proof`, `hyps`, `disj`, `asrt`, `frameNo`, or `ALL`) |
| `descr-and-proof-stats.js` | Character counts of descriptions and proofs, distinct counts |
| `frms-size.js` | Size of `frms` built from a cloned context |
| `frms-field-sizes.js` | Size of each `frmSubsData` field (`subs`, `constParts`, `varGroups`, …) |
| `hyp-interning-simulation.js` | Cloned context size without and with (`intern` arg) shared hypotheses |

Measuring by setting fields to `undefined` in place gave misleading results because of GC timing.
The reliable method is to build only the measured data in a fresh process and compare with the baseline.

### 9.2 about:memory reports (`scripts/about-memory`)

Run with Python 3; the argument is a report file or a directory with `*.json.gz` reports.

| Script | Purpose |
|---|---|
| `check-report.py <file>` | Validate a report and show per-process totals and the top mm-lamp entries |
| `summary-per-report.py <dir>` | One line per report: resident, explicit, window, workers, main process |
| `top-entries.py <files…>` | Largest mm-lamp entries of each report, with long paths shortened |
| `category-table.py <dir>` | The step-by-step table of section 4 (arrays, objects, strings, worker, …) |

`check-report.py` and `summary-per-report.py` match the mm-lamp process by `expln.github.io`
in the process name; change that for a locally served build.

### 9.3 Heap snapshot (`scripts/heap-snapshot`)

The decoder writes binary files (`snap_*.bin`, `snap_strings.json`, later `rev.bin`)
into the **current directory**, and the analysis scripts read them from there.
Run everything from a scratch directory with several GB of free disk space and about 3.5 GB of free memory.

```bash
mkdir /tmp/snap-work && cd /tmp/snap-work
node --max-old-space-size=3500 .../heap-snapshot/snap_parse.js /path/to/snapshot.fxsnapshot
node --max-old-space-size=3000 .../heap-snapshot/big-strings-paths.js
node --max-old-space-size=3500 .../heap-snapshot/build-reverse-and-print-string-retainers.js 0 i 16
```

| Script | Purpose |
|---|---|
| `snap_common.js` | Gunzip and split the snapshot into protobuf messages |
| `snap_count.js` | Count nodes and edges only |
| `snap_parse.js` | Decode the snapshot into typed arrays and save them |
| `snap_load.js` | Load the saved arrays; helpers for labels, BFS from the root and printing paths |
| `big-strings-paths.js` | Shortest root path to every node larger than 20 MB |
| `root-edge-stats.js` | Kinds of root edges and their counts |
| `mcallback-groups.js` | Native callback (`mCallback`) roots grouped by function script, with scope variables |
| `find-objects-by-property.js` | Objects having given property names (`singleScopes`, `ctxV`, `byLabel`, …) and their paths |
| `root-kinds-reaching-big-strings.js` | Which kinds of root edges reach each big string (shows that everything reaches everything) |
| `build-reverse-and-print-string-retainers.js` | Builds `rev.bin` (reverse edges) and prints the retainer tree of a big string |
| `print-retainers.js` | Retainer tree of given node indices (needs `rev.bin`); args: depth, node indices |
| `prectxdata-direct-holders.js` | Direct holders of the three `preCtxData` objects, with the edges above them |
| `react-state-refs.js` | Whether React hook state or props refer to given objects; this identified the current context |
| `independent-root-paths.js` | Repeated shortest root paths to a node, cutting the root edge of each found path |
| `match-scopes-and-prectxdata.js` | Links the `mmScope` objects to their ASTs, texts and `preCtxData` objects |
| `dump-editorsdata-entry.js`, `dump-editorsdata-buckets.js` | Contents of `MM_api_editor.editorsData` entries |
| `dump-closure-scope-chain.js` | Scope chain of a closure, with the property names of captured objects |
| `closure-scope-walk.js` | What a closure pins through scope links only, stopping at module scopes |

Many of these scripts contain **node indices hard-coded from the analyzed snapshot**
(for example `91609`, `4032707`, `797556`, `9587305`, `22315`).
Indices are assigned in decoding order, so they are only valid for `after_step_8.fxsnapshot`.
For a new snapshot, first find the objects of interest with `big-strings-paths.js`,
`find-objects-by-property.js` and `match-scopes-and-prectxdata.js`, then replace the indices.
Also, the minified property and variable names (`ne`, `he`, `i`, …) are specific to the analyzed bundle.
