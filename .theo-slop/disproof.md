# Stage 2 independent review

Reviewed `38546397a3606444d75e49245ba03eca9a819af5`. All four audit.json findings survived. None were disproved or vetoed. Separate timing and CI candidates are counted below.

I ran focused probes in Debian Emacs 30.1 with source loaded under -Q --batch. I used temporary files, simulated Lake output and selection, and evaluated the two Cort case bodies directly with instrumentation. I checked upstream Lean sources at the fixture version v4.35.0. No live Lake build, full suite, lint or Actions run was performed. Stage 1 baseline timings are context only.

## Audit findings

### S1 (survived) Empty LEAN_PATH components disable completion

`leaner-ts-search.el:48-81,94-106`

With Foo.lean and .lake/build/lib/lean/Foo.olean, a successful process-file stub returning the relative library path L gave a readable Foo and completion for `import F`. With a cold cache, :L, L::x and L: each raised (wrong-type-argument stringp nil) during expansion and returned nil through completion. The later project scan cannot recover. Lean v4.35.0 Init/System/FilePath.lean:296-304 splits and rejoins path components, and Lake/Config/Env.lean:254-255 includes the inherited path.

Handle empty components explicitly while retaining valid entries, precedence and project files. Keep missing Lake nonfatal for completion.

### S2 (survived) A custom source root produces a false import

`leaner-ts-search.el:38-46,64-76,109-119`

The default layout resolved Foo correctly. Moving only the source to src/Foo.lean and setting package srcDir to src left Foo pointing at missing root/Foo.lean after refresh. The readable entry became src.Foo. Selecting Foo raised user-error before find-file. Lake v4.35.0 Config/LeanLib.lean:33-39 and Config/Module.lean:86-102 separate library source and compiled paths. Workspace.lean:356-357 lists compiled directories.

README.org:239-242 limits lookup to standard layouts. The concrete defect is the bogus import and broken mapping for this known layout. Avoid guessing by basename or promising general Lake configuration support. Check default, dependency and toolchain mappings with a live build before changing resolution.

### T1 (survived) The cache test accepts discarded results

`test/leaner-ts-features-tests.el:796-827`

Evaluating the test expression returned (1 t 2) both normally and when a wrapper executed the original indexer then returned nil. A pre-entry error did escape. The library directory is absent, the recursive scan stub returns nil and the refresh value is discarded. Integration lines 190-191 check real modules in one buffer only.

Keep the scan counts. Supply a known source, check its mapping in both buffers, then change the fixture and check the refreshed mapping.

### T2 (survived) The missing Lake case can bypass its stub

`test/leaner-ts-features-tests.el:739-753`

Recording the stub arguments gave ("lake" nil t nil "env" "printenv" "LEAN_PATH") and a nil completion result. Raising an unrelated error at indexer entry gave nil with zero calls. The cache test catches that global mutation, but cannot prove this case exercised file-missing. The import tests replace the indexer.

Keep the nil assertion and check the recorded Lake call outside the error handler. Do not remove the no-project case.

## Supplemental candidates

One survived and two were disproved as proposed wins. These are outside audit.json.

### 10WH (survived) Bulk module annotations only

`leaner-ts-search.el:77-92`

Repeated the 10wh.md benchmark with 8,000 unique sorted entries, 12 alternating AB/BA pairs per range, GC before each interval and hash construction timed. Ordered outputs matched. Median paired A/B for the last 1,000 was 29.94x (third smallest 26.23x), first 1,000 was 1.87x (1.71x), and ten starting at offset 7,000 was 0.315x (0.304x).

Reject unconditional construction for small requests. Preserve completion order, first-match semantics, missing-name behavior, category and grouping. No end-to-end speedup or memory claim.

### CI1 (disproved) Grammar reuse lacks a net measurement

`.github/workflows/ci.yml:37-54 and release.yml:85-99`

Both install the grammar. The installer fetches and builds a pinned revision. Stage 1 compared installation to local availability, omitting Actions restore, validation, save and miss costs. The 1.94 s gross budget cannot establish a net win.

Keep release isolation and grammar validation.

### CI2 (disproved) Duplicate registration offers little measured benefit

`Makefile:31-46 and test/leaner-ts-mode-tests.el:31-35`

Both Cort invocations load the editing file, which also prepares and checks the grammar. The integration file has its own helpers. Stage 1 measured a control process without server startup. Its median paired saving was 38 ms and median ratio below 1.5x.

Reject splitting setup for this saving. Preserve editing coverage and the integration grammar guard.

## Compatibility and veto review

The pin differs from the baseline only in the six audit artifacts. All eleven libraries and the inventoried public API remain unchanged. The mode autoloads both search entry points, binds C-c C-m and installs completion locally (leaner-ts-mode.el:57-58,107,599). Retain optional prefix refresh, nonexclusive completion, project cache sharing, sorted name/source pairs and the toolchain mapping checked at test/leaner-ts-features-tests.el:485-493.

The Victim-Sleep Veto Rule protects both 50 ms accept-process-output loops. The IDE test waits for cat jobs under a five-second timeout (line 166). Integration pumps server events until a predicate succeeds or 25 seconds elapse (line 58). No fixed sleep removal was proposed. Leave both waits and their processes intact.

CI cancellation, timeouts, Lean caches and Keg reuse have no measured savings here. No workflow or actions.lock edit is warranted.
