# Changelog

## [0.9.0]
  * Added: opt-in `--reuse-session` flag (config key `reuse_session`, default off) loads each mutant module once and runs its ordered tests in one hint session (#149). Tests must be state-independent under reuse, and exception-catching runners such as AssertCheck's `withCheck` change timeout classification (error instead of plain failure) and can swallow session teardown, so they must not be combined with reuse.
  * Perf: `--workers` now uses a persistent pool of long-lived worker subprocesses instead of spawning a fresh process per mutant; a dead worker degrades that mutant to the usual `worker:` error classification and is replaced (#150). Package-environment discovery (`findPkgEnvArgs`) is computed once per run instead of per test (#145).
  * Fixed: cleanup is exception-safe — mutant hash directories, worker workload/result IPC files, project shard copies (directory, `.files`, `.result`), and spec temp files are removed in `finally` paths even on failure (#146, #151). `survivors.txt` is truncated at the start of each project run so it describes the latest run only (#147). `scripts/dogfood.sh` removes stale `.mutaskell/dogfood.*` evidence directories from previous runs at startup (#148).

## [0.8.58]
  * Fixed: `--git-diff-base REF` now stops with exit code 2 and `Error: git diff failed for base ref 'REF'` when `git diff` fails. Before, a missing, mistyped, or unfetched REF made mutaskell mutate every file and line and exit 0 (#130).

## [0.8.57]
  * Fixed: in project mode, `exclude_dirs` entries that contain a slash, such as `src/sub` or `vendor/`, now exclude those directories. Before, project mode matched only bare directory names, so nested paths and entries with a trailing slash excluded nothing (#129).

## [0.8.56]
  * Fixed: `--update-baseline FILE` now adds escaped mutant IDs to FILE and keeps the IDs already there. Before, it replaced FILE, so `--baseline FILE --update-baseline FILE` emptied the baseline on a run with no new escaped mutants (#128).

## [0.8.55]
  * Fixed: mutants that insert new syntax, such as `negate-literal`, `tuple-swap`, and operator substitutions, no longer pull a later comment from the same block into the replacement. Comments stay in place and the mutant source stays valid (#127).
  * Changed: removal mutators now remove a binding, clause, or statement together with the comment lines directly above it.

## [0.8.54]
  * Fixed: `--run-mutant-id` now applies configured quality gates and exits with code 2 when the requested ID matches no mutant (#131).

## [0.8.53]
  * Added: exploratory testing report covering baseline updates, git diff failure handling, path exclusion filtering, and single-mutant quality gates (#128, #129, #130, #131).

## [0.8.52]
  * Fixed: `other:tuple-swap` mutants now render valid source and preserve both tuple components (#119).

## [0.8.51]
  * Fixed: project mode now filters mutation operators by changed lines, ignore lines, annotations, and mutator names before sampling and rendering, preventing large diff-scoped files from timing out during preflight (#125).

## [0.8.50]
  * Fixed: preserve outer located annotations on `LetStmt` and `HsDo` in `selectRemoveLetBindingOps`, preventing `exactPrint` from fusing the `let` keyword and variable name (e.g. `letx = 1`) into invalid syntax in `do`-blocks (#120).

## [0.8.49]
  * Fixed: project and `--exec` modes now pass repeatable `--test-args` values to the configured or detected test command, preserving argument boundaries (#112).
  * Changed: project runs allow more time for bounded mutant generation on larger source files, so completed mutation evidence is less likely to omit those files.

## [0.8.48]
  * Fixed: `--timeout-coefficient` and `--noop` runs write baseline and pre-flight logs to isolated system temporary directories instead of the current working directory, preventing untracked log files in workspaces and `IOException` failures in read-only directories (#111).
  * Fixed: added `.mucheck-baseline-timing.log` to `.gitignore` as a fallback safeguard (#111).

## [0.8.47]
  * Fixed: project mode skips hidden dot-directories, so preserved mutants and internal state are not discovered as project sources (#110).

## [0.8.46]
  * Fixed: report logger and baseline writers create missing parent directories, so `--logger-json`, `--logger-html`, `--logger-gitlab`, `--logger-github`, `--logger-agentic-json`, and `--update-baseline` no longer throw an uncaught `IOException` after a completed run (#109).

## [0.8.45]
  * Added: exploratory testing reports under `docs/exploratory-testing/` covering CLI journeys, configuration, scoping, loggers, timing calibration, and project discovery (#109, #110, #111, #112).
  * Fixed: CI workflow now includes `--enable-tests` in build and test steps so the solver plan configures the test suite on clean package database runs.

## [0.8.44]
  * Changed: coding standards now state the production mutation gate as a hard requirement: covered-MSI of at least 80% for the changed scope in `src/` and `app/`, with raw MSI as an interim proxy clearing the same floor. `AGENTS.md` states the gate in its pointer to the standards.

## [0.8.43]
  * Changed: CI now runs build, test suite, and smoke test only. The per-PR coverage and mutation analysis steps were removed for runtime; mutation scoring stays available as a manual audit (`bash scripts/dogfood.sh`) and in the `setups/github-actions.yml` template for downstream projects.

## [0.8.42]
  * Added: CLI regression coverage for boxed and unboxed `Char` boundary literals in the `literal-values` mutator (#92).

## [0.8.41]
  * Added: manual production mutation audit for `src/` and `app/` at 80% MSI, with isolated runs, completion checks, retained evidence, and coding standards for production changes. Diff-aware PR automation is deferred.

## [0.8.40]
  * Fixed: project mode now applies inline `-- mucheck: disable-next-line` annotations (including mutator-specific names and `*` wildcards) and `ignore_source_lines`, matching single-file mode, during both evaluation (`runProject`) and dry runs (`--dry-run`) (#82).

## [0.8.39]
  * Fixed: project mode now honors `--git-diff-base`, filtering discovered source files to those changed relative to the base ref during both evaluation (`runProject`) and dry runs (`--dry-run`) (#81).
  * Fixed: project mode honors `--git-diff-lines`, restricting evaluated mutants within changed files to modified lines relative to `--git-diff-base` (#81).
  * Fixed: project runs on a clean working tree relative to the base ref discover 0 files and exit cleanly with 0 mutants (#81).

## [0.8.38]
  * Fixed: specifying a non-existent `--config FILE` now reports an error to stderr and exits with code 2 instead of silently ignoring the missing file (#80).

## [0.8.37]
  * Fixed: `--config=FILE` syntax is now recognized by pre-parse argument scanner `extractConfigArg`, ensuring configuration files and quality gates are loaded when using `--config=FILE` (#79).

## [0.8.36]
  * Fixed: a missing source file argument is now a CLI error — `Error: file not found: PATH` on stderr with exit code 2 — on plain runs, `--dry-run` and `--exec`, instead of an uncaught `IOException` with a GHC call stack and exit code 1 (#78).
  * Fixed: `getASTFromFile` catches the `IOException` from opening the source and returns a clean `Left` ("file not found: …"), so project mode and orchestrator report or skip the file instead of dying (#78).

## [0.8.35]
  * Fixed: `--git-diff-base` no longer treats an unchanged file as changed when a similarly named file appears in the diff (e.g. `Foo.hs` selected because `MyFoo.hs` changed, or `Main.hs` because `NotMain.hs` changed). Diff paths now match on path components with a `/` boundary, while still selecting a file when a changed path is a path-component suffix of it (`Foo.hs` vs `src/Foo.hs`) (#77).

## [0.8.34]
  * Fixed: `literal-values` mutator safely filters `pred` and `succ` on `Char` boundary literals (`minBound` and `maxBound`), preventing runtime exceptions on `HsChar` and `HsCharPrim` boundary values (#76).

## [0.8.33]
  * Fixed: inline `-- mucheck: disable-next-line` annotations now honor the same trailing-wildcard mutator patterns as `--disable` / `--enable`, including `other:*` and `*` (#69).

## [0.8.32]
  * Fixed: a coverage run with 0 covered mutants now reports covered-MSI as 0% in the summary, JSON, and `--min-covered-msi` gate, instead of silently falling back to the overall MSI and bypassing the gate (#68).
  * Fixed: `--min-covered-msi` now exits with code 2 and an explanatory message when coverage data is absent at the end of a run (e.g. the sampled-mutant fast path), instead of falling back to the overall MSI (#68).

## [0.8.31]
  * Fixed: survivor line-diff reporting in orchestrator and project mode now terminates with `(no line diff)` when the original and mutant have identical lines, instead of searching an infinite padded stream (#67).

## [0.8.30]
  * Fixed: an explicit `--tix FILE` that does not exist or does not parse is now a hard error (exit 2) naming the file, instead of silently running without coverage and failing `--min-covered-msi` at 0% (#63).
  * Fixed: `--min-covered-msi` (or `min_covered_msi`) without `--tix`, or with `--coverage` finding no `.tix`, exits with code 2 and explains that covered-MSI needs a tix file (#63).
  * Changed: `parseTix` / `parseTixIndex` return `Either String` so callers can tell an unreadable file apart from "no coverage requested"; project mode loads coverage before its baseline build (#63).

## [0.8.29]
  * Fixed: project mode separates mutation scope from project root, discovering the build working directory by walking upward for `cabal.project`, `*.cabal`, or `stack.yaml`, so invoking mutaskell on a subdirectory (e.g. `mutaskell src`) mutates only files under that scope while running build and test commands from the project root (#62).
  * Fixed: the startup banner prints both the mutation scope directory and the discovered project root (#62).
  * Fixed: project mode reports an explicit error naming missing project markers (`cabal.project`, `*.cabal`, `stack.yaml`) if no project root is found above the scope directory (#62).

## [0.8.28]
  * Fixed: project mode clears `.mutaskell/progress` upon completing all discovered files so subsequent runs start fresh instead of evaluating zero mutants and failing gates (#60).
  * Fixed: project mode runs with zero pending files now output an explicit notice naming the progress record rather than running a 0-mutant summary (#60).
  * Fixed: zero-mutant summaries format ratios with `(0%)` consistently with non-zero runs (#60).

## [0.8.27]
  * Added: a "Shared Fleet host" section in the agent instructions with bounded mutation commands — `--workers 1 --timeout 30` for local single-source runs and `--workers 1 --jobs 1 --timeout 30 --time-budget 1800` for local project runs — documenting that worker/job defaults are 1 while timeout and time budget default to unset, and reserving higher parallelism for isolated CI or a resource-capped environment (#58).

## [0.8.26]
  * Fixed: `--logger-agentic-json` and `--logger-gitlab` now emit valid JSON for Unicode and control characters; agentic context lines use single-escaped newlines (#61).

## [0.8.25]
  * Fixed: the `mutaskell` executable now links the threaded runtime, so `--workers N` actually evaluates up to N worker children concurrently. The non-threaded RTS blocked the whole runtime in each child's `waitForProcess`, so workers ran one at a time — and slower than `--workers 1` (#59). A spec test asserts the built executable reports the threaded RTS way; outcomes are unchanged.

## [0.8.24]
  * Changed: `removeOneElem` enumerates the single deletions directly instead of requesting every size-@(c-1)@ combination, so removal variants for explicit lists, case alternatives, function clauses and let/where bindings now cost work proportional to the variant count instead of exponential combination enumeration. Variant order, empty and singleton behaviour, and sampling draws are unchanged (#32).
  * Added: `bench/remove-one-elem.sh` and `bench/remove-one-elem-bench.hs`, which force direct and legacy removal variants over growing inputs and measure the production sampled cap-1 path on a literal list module (#32).

## [0.8.23]
  * Changed: interpreter worker children (`--workers N`) evaluate a workload document handed over by the parent — the already-selected mutant source, mutator identity and span, plus the effective tests, timeout, mutant retention and test arguments — instead of regenerating every candidate from the source. Generation and transport drop from one full generation per evaluated mutant to one per run, children no longer re-discover tests or re-measure the `--timeout-coefficient` baseline, and concurrent hint evaluations remain in separate processes (#33).
  * Added: classified worker errors for malformed or missing workload transport data; per-child transport files are cleaned up after each evaluation.
  * Added: workload documents and worker results are transferred as UTF-8 bytes, so mutant sources with non-ASCII text reach the child unchanged regardless of locale.
  * Added: `MUCHECK_TRACE=1` prints one stderr line per candidate-generation invocation; a run's trace-line count is its generation count.
  * Added: `bench/worker.sh` measures generation-only time (`--dry-run`) separately from end-to-end worker runs across worker counts 1, 2 and 4, reporting generation count, throughput and peak RSS per run.

## [0.8.22]
  * Changed: eligible single-file runs and the no-coverage `mucheck` path sample mutation operators before rendering, so only the selected operators are applied and rendered. Eligibility excludes coverage runs (`--coverage`, `--tix`) and any candidate filter (mutator patterns, inline suppression, baseline, blacklist, selected IDs, ignore or diff lines); a configured filter counts as active even when empty. Sampled runs may end below the cap after deduplication and no-op rejection, and their population can differ from the rendered-sampling path (#34).
  * Changed: mutant deduplication is indexed — rendered sources by hash buckets with full comparison on collisions, mutator/span candidates by an ordered set — preserving the first-occurrence population without the quadratic pairwise scans (#34).
  * Added: a generation phase profile in `bench/mutation.sh` and `bench/mutation-bench.hs` reporting selector work, operator sampling, AST application, mutator/span deduplication, rendering and source deduplication separately over growing inputs (#34).

## [0.8.21]
  * Changed: positional mutant diffs now compare source lines and merge contextual hunk ranges in linear passes, preserving valid ranges, changed-line parsing and empty-line boundaries (#35).
  * Changed: terminal, agentic JSON and HTML reports share each prepared mutant diff instead of rendering it independently (#35).
  * Added: `bench/diff.sh` and `bench/diff-bench.hs`, which measure single-change and many-change diff scaling over growing inputs (#35).

## [0.8.20]
  * Added: `Test.Mutaskell.Interpreter.ReusedSession`, an investigation prototype for reusing one hint session per mutant across its ordered tests (#36). It provides an instrumented fresh-session policy (matching the production evaluator, except that it restores the captured streams when a run is abandoned), a single-session policy with the same ordering, short-circuiting and per-test timeout rules, and a run-scoped package-environment cache. Neither `mucheck` nor the CLI selects a policy; the production evaluator and its defaults are unchanged. Equivalence tests cover survivors, early/late kills, invalid mutants, timeouts, runtime exceptions, mutable-state fixtures and every in-repo adapter plus a minimal custom adapter; stateful tests change results under reuse (an imported module's mutable state persists across tests), so reuse must stay an explicit opt-in. Documented reuse divergences: a timeout under an exception-catching test runner is recorded as an error instead of a kill, and an uncaught test exception is recorded as an error instead of propagating.
  * Added: `bench/reused-session.sh` and `bench/reused-session-bench.hs`, which force results over growing ordered test counts for survivors and late kills, reporting session/load counts, tests run, setup versus test execution time, wall time and peak residency (#36).

## [0.8.19]
  * Changed: `sample` now walks the input once (Knuth sequential sampling) instead of counting, indexing and copying a shrinking remainder on every draw. Nonpositive quotas still return empty; quotas at or above the input length still return the input in order; `sampleF` rounding and clamping are unchanged. Seeded runs are repeatable, but draws are not required to match the old shrinking-list sequence (#37).
  * Added: `bench/sample.sh` and `bench/sample-bench.hs`, which force half-sample and fixed-cap draws over growing inputs and report elapsed time separately from allocation and residency (#37).

## [0.8.18]
  * Changed: coverage spans are reduced with a sorted sweep and indexed for candidate containment, preserving span order, duplicates, overlaps, and boundary semantics while avoiding quadratic scans (#38).
  * Changed: project and dry-run coverage parsing now builds one run-scoped `.tix` index and reuses it across source files; missing and ambiguous module handling remains unchanged (#38).
  * Added: `bench/coverage.sh` forces disjoint-span reduction and indexed containment queries over growing inputs (#38).

## [0.8.17]
  * Changed: selector metadata now indexes test names and local type signatures once per generation path, preserving annotation exclusion and first-match zero-return behavior. Selector variants share their rendered before-node identity check, so no-op rejection remains before sampling without repeating that printing for every replacement (#39).
  * Added: `bench/mutation.sh` and `bench/mutation-bench.hs`, which measure selector work separately from cap-1 sampled rendering on typed-declaration-heavy and nested-subtree fixtures without attributing an end-to-end speedup absent a printing profile (#39).

## [0.8.16]
  * Changed: filter stages index baseline/blacklist IDs, annotation lines, changed lines and source lines once per input, and hash each mutant's current source once per ID filter, so membership is logarithmic instead of a repeated list scan. Empty filters still return the input list unchanged. Survivor order, annotation overlap, out-of-range lines, ignore-pattern matching, baseline/blacklist read warnings and identity semantics are unchanged (#40).
  * Added: `bench/filter.sh`, a wall-time benchmark that reports index construction, empty-filter overhead and populated filtering over growing candidate and lookup sizes (#40).

## [0.8.15]
  * Changed: project discovery prunes overlapping roots (a package dir that subsumes a declared `hs-source-dirs` root is not walked again) and lists each directory once, so a normal root-package layout walks the tree once instead of once per declared source dir. Discovery/resume/shard membership is indexed with sets instead of repeated list scans, and files are distributed to worker buckets in one pass. File selection, ordering, exclusions and shard membership are unchanged (#41).
  * Changed: CPP `cabal_macros.h` discovery is cached per project within a run, so a project with many CPP modules scans the build tree once instead of once per parse. Empty results are never cached, so a project whose macros appear only after a later build is re-scanned (#41).
  * Added: `bench/discovery.sh`, a wall-time benchmark over overlapping roots, growing resume lists, worker counts and CPP file counts, plus dry-run instrumentation for the discovery and macro scan counts (#41).

## [0.8.14]
  * Changed: project mode now folds strict summary counters as each file completes and releases that file's full mutant results once its survivor report is written, instead of accumulating every `(Mutant, Outcome)` pair until the final summary. Retained mutant source is bounded by the current file's sample rather than the whole run (#42).
  * Added: `bench/residency.sh`, a peak-RSS benchmark over increasing file counts at a fixed per-file mutant cap, used to verify the retention change (#42).

## [0.8.13]
  * Added: agent skills config for GitHub Issues (`docs/agents/`), default triage labels, and single-context domain docs. `AGENTS.md` is canonical; `CLAUDE.md` is a symlink.

## [0.8.12]
  * Fixed: `selectErrorGuardOps` now replaces `handle handler action` with `action` rather than `handler`, so the mutant typechecks and tests the unhandled action (#19).
  * Fixed: `selectErrorGuardOps` now parenthesises the `try` replacement (`return (Right e)`), so exactPrint emits `return (Right action)` rather than `return Right action`.

## [0.8.11]
  * Fixed: `selectNegateLiteralOps` now parenthesises the `negate x` replacement (`mkPar`), so injecting it into a function-application or constructor context exactPrints as `add (negate 5) x` / `Left (negate 5)` rather than `add negate 5 x` / `Left negate 5`, which parsed as extra arguments and never typechecked (#20).

## [0.8.10]
  * Fixed: `selectFlipMaybeOps` now parenthesises the `Nothing` → `Just undefined` replacement (`mkPar`), so injecting it into a function-application context exactPrints as `isNothing (Just undefined)` rather than `isNothing Just undefined`, which parsed as `(isNothing Just) undefined` and never typechecked (#21).

## [0.8.9]
  * Fixed: `selectBindToSequenceOps` now transfers entry delta positions to the replacement wildcard pattern (`transferEntryDP origPat`), preserving the `<-` keyword token and layout during `exactPrint` and preventing `_` from fusing into `_action` (#22).

## [0.8.8]
  * Fixed: `selectPatternConstructorFlipOps` now encloses flipped `Nothing` patterns in `(Just _)` and assigns leading whitespace to the wildcard pattern, preventing `Just_` variable identifier emission and preserving function clause arity (#23).

## [0.8.7]
  * Fixed: `summaryMsi` and `summaryTotal` now evaluate overall Mutation Score Indicator (MSI) against evaluated mutants (`_maNumMutants - _maErrors`) rather than taking `max _maCoveredNumMutants _maNumMutants`, resolving discrepancy between terminal summary, `--min-msi` quality gates, and `--logger-json` under coverage sampling (#24).

## [0.8.6]
  * Fixed: `sample` in `Test.Mutaskell.Utils.Common` now handles `n <= 0` gracefully by returning `[]`, preventing a crash with `Prelude.!!: index too large` when `n < 0` (#25).

## [0.8.5]
  * Fixed: `unifiedDiff` now formats hunk headers with standard `+` addition ranges (`@@ -lo,oldCount +lo,newCount @@`) conforming to POSIX and Git diff specifications (#26).
  * Fixed: `parseDiffChangedLines` now parses hunk body lines to identify changed line numbers in diffs with context lines as well as zero-context diffs, enabling seamless roundtrip with `unifiedDiff` (#26).

## [0.8.4]
  * Changed: refactored codebase into a functional pearl style with pure, composable combinators:
    * `choose` rewritten as direct combinations recursion rather than filtering $2^N$ subsequences
    * `adjacentSwaps` rewritten as a concise, direct recursive pearl eliminating list index lookups
    * `mutateOne` and `holes` list decomposition combinators introduced across AST mutation passes
    * `MAnalysisSummary` equipped with `Semigroup`, `Monoid`, `Eq`, and pure domain metric calculations (`summaryMsi`, `summaryCoveredMsi`, `summaryNoErrors`)
    * `summaryFromMutantSummaries` refactored to a single-pass strict fold
    * Cleaned up all HLint warnings across `src`, `app`, and `Examples`

## [0.8.3]
  * Fixed: CPP files that use `MIN_VERSION_*` macros no longer flood stderr with a multi-line GHC internal-error trace when `cabal_macros.h` is not available (e.g. during `--dry-run` on an unbuilt project). mutaskell now detects the missing macros before invoking the preprocessor and returns a clean skip message instead. Files using only `__GLASGOW_HASKELL__` or OS guards are unaffected.

## [0.8.2]
  * Fixed: baseline build-failure hints are now targeted to the specific failure. A dependency solver failure ("Could not resolve dependencies") surfaces `cabal update` as the primary fix; a missing-compiler error surfaces `ghcup run --ghc <version>`; other failures fall back to a generic suggestion. Previously all build failures showed the same generic list regardless of cause.
  * Fixed: stdout is now line-buffered from startup, so project-mode progress lines and error messages appear in the correct order when output is piped or redirected.

## [0.8.1]
  * Fixed: baseline build and test failures in project mode now print the last 15 lines of the captured output inline, point to the full log at `.mutaskell/exec.log`, and include actionable hints (GHC version mismatch, wrong command, override flags `--build-cmd`/`--test-cmd`). Previously the error was a single terse line with no log reference and no suggested remediation.

## [0.8.0]
  * Fixed: project discovery no longer drops a source directory that a library/executable shares with a test-suite. mutaskell's own `test-suite spec` lists `hs-source-dirs: test app`, and the earlier test-exclusion logic wrongly excluded `app` (the executable's own code). Test/bench dirs are now excluded only when no library/executable also builds from them
  * Changed: function/operator substitution makes a single whole-AST traversal matching every configured group, instead of one traversal per group (~20 SYB sweeps). Combined with hash-keyed mutant de-duplication (replacing an O(n²) full-source string compare), this speeds up generation, especially on large modules
  * Changed: per-file generation is bounded in two separate phases — operator selection (capped at 30s) then rendering (the soft budget) — and rendered mutants accumulate as they are produced, so a large module yields a representative sample rather than zero (e.g. `app/App/Output.hs`/`App/Project.hs` now yield ~30 mutants each). Project `--dry-run` reports true per-file counts and marks files that exceed the timeout as skipped
  * Note: a very large module (mutaskell's own 1454-line `Mutation.hs`) can still yield zero mutants, because every mutant re-renders the whole module via `exactPrint` (~0.5s each) and generating even one exceeds the budget. The real fix is a generator-representation change (incremental/diff rendering); tracked in `docs/orchestrator-roadmap.md`
  * Added: project mode — point mutaskell at a directory (`mutaskell .` or `mutaskell ~/pandoc`) and it drives the project's own build/test across the whole repo, no `--exec` or flags required. It auto-detects the build/test commands (cabal: `cabal build all` / `cabal test all`; stack: `stack build` / `stack test`), discovers source files from the `hs-source-dirs` declared in the project's `.cabal` files plus each package directory, runs the baseline build+test exactly once, then mutates each file in turn and reports a single project-level score
  * Added: project mode is resilient — a file that fails to parse or whose generation blows up is logged and skipped, and the run continues rather than aborting
  * Added: project mode is resumable — completed files are recorded in `.mutaskell/progress`, so re-running after an interrupt skips finished work; surviving mutants are written to `.mutaskell/survivors.txt` with a before/after line diff. All run-state lives under a single `.mutaskell/` directory so the rest of the working tree stays clean (gitignore one entry)
  * Added: `--jobs N` parallel project runs. The discovered files are sharded across N isolated copies of the repo (rsync'd minus `.git`/`dist-newstyle`/`.mutaskell`), one worker subprocess per shard, and the results merged into a single project score. Isolation is required because the orchestrator edits files in place. Verified on the demo: ~1.5x at N=2 with correct result merge. Honest limits: file-level sharding can be uneven on few-file repos, and each worker pays a cold first build (so the speedup shows once per-mutant build+test dominates); the clean "≥2x at 4 jobs" target needs a balanced, many-file, build/test-dominated workload
  * Added: budget flags `--max-mutants N` (cap total mutants across the run) and `--time-budget SECONDS` (stop after a wall-clock budget); either way the run ends early and reports a partial score instead of running unbounded. `--max-mutants` is now a real CLI flag, not config-only
  * Added: coverage-guided generation in project/orchestrator mode. With `--tix FILE` or `--coverage`, operators whose target span lies in code not exercised by the test suite (per the HPC `.tix`) are dropped *before* sampling and rendering, so the sample budget and every build/test cycle is spent only on covered code. Verified on the demo: Calc.hs drops from 12 to 11 mutants once the untested `twice` is gated out, consistently and driven by the tix
  * Fixed: parallel project runs (`--jobs N`) no longer hide worker failures. The master ignored worker exit codes, so a worker whose baseline build/test failed (or that crashed) exited before writing its result and its whole shard vanished silently — the merged score looked clean and green. The master now checks each worker's exit code and, if any failed, prints a loud error naming the failed workers and exits 3 instead of reporting an incomplete score as success
  * Fixed: project mode no longer mutates test-suite/benchmark source code. Discovery is now stanza-aware — `hs-source-dirs` under `library`/`executable` are mutated; those under `test-suite`/`benchmark` are excluded from the walk. Mutating the tests themselves is meaningless for mutation testing and polluted the score (e.g. the demo dropped from 35 to 12 mutants once `test/` was excluded)
  * Fixed: `--jobs` worker copies no longer inherit a stale `.ghc.environment.*` / `cabal.project.local` from the original repo (rsync now excludes them); those bake in absolute paths to the original `dist-newstyle` and could misdirect a worker's toolchain or hint-based tests
  * Fixed: the parallel master no longer crashes on a malformed worker result file (a worker killed mid-write left a partial line that a bare `read` threw on); parsing is now defensive
  * Fixed: coverage gating only applies when the module name resolves to exactly one entry in the `.tix`. In a multi-package repo two modules can share a name; the old code picked the first match and could apply the wrong module's coverage (dropping covered mutants or keeping uncovered ones). 0 or >1 matches now means "do not gate", which is safer than gating with the wrong data
  * Fixed: parallel project runs (`--jobs N`) are now resumable. The master reads `.mutaskell/progress`, shards only the not-yet-done files, and merges each worker's completed-file list back in, so a re-run skips finished work and reports "all done" when nothing remains (previously each worker's progress lived in an ephemeral copy and was discarded)
  * Fixed: a file whose generation exceeds the time budget is no longer silently recorded as "done" with zero mutants (which made resume skip it forever); generation now reports whether it completed, and only genuinely-finished files are recorded done
  * Added: tests for the new surface — CLI round-trips for `--exec`/`--build-cmd`/`--test-cmd`/`--max-mutants`/`--time-budget`/`--jobs` (and bad-int rejection), `adjacentSwaps` (n-1 swaps, empty for singletons), and `genSampledMutants` (non-empty + respects the `maxNumMutants` cap)
  * Fixed: `getUnCoveredPatches` now reads only the requested module's `.mix` instead of requiring every module in the `.tix` to resolve. A multi-module `.tix` (e.g. a cabal project whose test-suite modules' `.mix` files live in a different directory) previously failed the whole coverage lookup if any single `.mix` was missing
  * Changed: function-clause reordering now generates adjacent-pair swaps (`n-1` variants) instead of the full `n!` permutation set. The factorial set made generation blow up super-linearly — and then quadratically through the dedup pass — on functions with many clauses (the dominant cause of the ~23% of real-repo files whose generation previously timed out); adjacent swaps still exercise clause-order sensitivity while keeping generation linear
  * Added: orchestrator mode (`--exec`) that drives the project's real build and test commands instead of the `hint` interpreter. Mutants are written to the source file in place and classified by the real toolchain (build fails → skipped; tests fail → killed; tests pass → alive; test timeout → killed). New flags `--build-cmd` and `--test-cmd` (defaults `cabal build` / `cabal test`). This is what lets mutaskell run against a real multi-package project rather than a single self-contained module
  * Added: safety/correctness invariants in `--exec` mode — the original file is restored after every mutant and on any exception or interrupt; mutant generation is forced under a timeout so files whose generation blows up abort with an actionable message instead of hanging; build/test output is redirected to `.mutaskell/exec.log` rather than an undrained pipe (avoids child-process deadlock on large output)
  * Added: CPP-aware parsing (`getASTFromFile`) used by `--exec` and `--dry-run`. A sweep of five large repos found every sampled parse failure (20/20) was a CPP file; the string parser does not run the C preprocessor. CPP files now parse via `ghc-exactprint`'s `parseModuleWithCpp`, with cabal's `cabal_macros.h` auto-discovered under `dist-newstyle` for `MIN_VERSION_*` guards. Verified on the Pandoc clone: `Class/CommonState.hs` went from a parse error to 8 generated mutants
  * Fixed: `--dry-run` no longer crashes (`Prelude.maximum: empty list`) on files that generate zero mutants, such as pure re-export modules (`Text.Pandoc`, `Data.Aeson`); it now reports `Total 0`
  * Note: each `--exec` mutant triggers a real recompile + test run, so it is slow on large repos, and generation can still blow up on literal-dense files (guarded by a timeout). See `docs/orchestrator-roadmap.md` for the measured evidence and next steps

## [0.7.0]
  * Added: idiomatic same-type neighbour-swap groups to the default function-substitution config — `all`/`any`, `and`/`or`, `take`/`drop`, `tail`/`init`, `takeWhile`/`dropWhile`, `elem`/`notElem`, `div`/`quot`, `mod`/`rem`, `words`/`lines`, `unwords`/`unlines`, and `when`/`unless`. These are the "right shape, wrong neighbour" mistakes that compile and slip past weak tests; `div`/`quot` and `mod`/`rem` are focused negative-operand probes
  * Fixed: identifier substitution dropped the name's backquote adornment, so an infix use such as `x ``div`` y` was emitted as the ill-typed `x quot y` and silently skipped. The substitution now preserves the original located node and swaps only the name, so backtick-infix functions (`div`, `mod`, `quot`, `rem`, `elem`, `notElem`) mutate correctly
  * Note: the `when`/`unless` swap only fires when `unless` is in scope; a module importing just `when` will see that mutant skipped as non-compilable

## [0.6.4]
  * Fixed: `negate-if-else` no longer drops the `else` branch. The then/else swap reused each branch's original layout delta, producing source that never compiled (silently counted as skipped); it now transfers the correct entry delta so the swapped `if` compiles and is actually evaluated
  * Fixed: `negate-guards` now parenthesises the negated guard. A guard such as `n > 0` was mutated to `not n > 0` (parsed `(not n) > 0`), a precedence error that never compiled; it is now correctly emitted as `not (n > 0)`
  * Added: regression tests asserting the *emitted source* of both negation mutators is well-formed (branch-swapped `if` retains both branches; negated guard is parenthesised), closing the gap left by tests that only checked operator generation

## [0.6.3]
  * Fixed: documented `Build & test` command in `CLAUDE.md` now uses `--write-ghc-environment-files=always`; a plain `cabal build all` does not write the `.ghc.environment.*` file the integration test needs, so following the old instructions on a fresh tree made `IntegrationSpec` fail
  * Fixed: `IntegrationSpec` now fails with an actionable message when the `.ghc.environment.*` file is missing, and distinguishes "all mutants skipped as non-compilable" (a misconfigured interpreter environment) from a genuine zero-kill result, instead of surfacing only an opaque `killed == 0` failure

## [0.6.2]
  * Fixed: licence reverted to GPL-2.0-or-later with full GPLv2 text; MIT relicensing was not permissible without consent from original copyright holders

## [0.6.1]
  * Fixed: removed committed internal tool files (`.claude/scheduled_tasks.lock`, `.serena/project.yml`, `todo.md`, `old.md`); added `.claude/` and `.serena/` to `.gitignore`
  * Fixed: stale `MuCheck.cabal` references in `haskell-ci.yml` comment header
  * Fixed: schema `$id`, `title`, and `description` updated to reference `mutaskell`
  * Fixed: CLAUDE.md corrected all `master` → `main` branch references
  * Fixed: all CI workflow `push`/`pull_request` branch filters updated from `master` to `main` so HLint, OSV-scanner, and mutation jobs trigger correctly

## [0.6.0]
  * Changed: package renamed from `MuCheck` to `mutaskell`; all library modules moved from `Test.MuCheck.*` to `Test.Mutaskell.*`; binary renamed from `mucheck` to `mutaskell`

## [0.5.8]
  * Added: `setups/` directory with ready-to-use GitHub Actions workflow, GitLab CI job, and three `.mucheck.yaml` templates (conservative, strict, diff-only)
  * Changed: README rewritten with plain-language explanation of why mutation testing matters, concrete examples of AI-generated test patterns that escape mutation, covered-MSI guidance, and a get-started section
  * Fixed: CLAUDE.md shipping workflow updated to prevent recurring version revert: version bump now required in the PR itself, and agents must branch from `origin/master` before doing any work

## [0.5.7]
  * Added: `&&`/`||` logical operator swap and `foldl`/`foldr` fold-direction swap to default function substitution groups
  * Added: 8 new dedicated mutation operators — `list-literal` (empty or shrink explicit list literals), `bind-to-sequence` (wildcard monadic binds), `pattern-constructor` (flip `Just`/`Nothing`, `Left`/`Right`, `True`/`False` in patterns), `append-strip` (drop one side of `++`), `flip-args` (swap arguments of known binary functions such as `compare`, `div`, `elem`), `seq-strip` (remove `seq x y` → `y`), `tuple-swap` (swap pair components), `ordering-literal` (flip `GT`↔`LT`, replace `EQ`)

## [0.5.6]
  * Changed: CI mutation job now caches the GHC 9.12.1 toolchain (`/usr/local/.ghcup`) and the Hackage package index (`~/.cabal/packages`) between runs; previously GHC was downloaded (286 MB) and installed from scratch on every run, costing ~1m45s; the cabal store was already cached

## [0.5.5]
  * Changed: README badges consolidated from five (Mutation Analysis, HLint, OSV-Scanner, Docs, License) to three (CI, Docs, License); HLint and OSV-Scanner badges removed
  * Added: "Mutation Types: Before & After" section in README with a concrete Haskell before/after example for each of the 23 mutation types
  * Changed: Haddock pages deployment now passes `--haddock-hyperlinked-source` so each identifier in the hosted docs links to a syntax-highlighted source view

## [0.5.4]
  * Fixed: `selectRemoveStmtOps` no longer applies to list comprehensions (`HsDo ListComp`); the previous `isValidDo` check incorrectly allowed removing the mandatory result `LastStmt` from a comprehension, leaving a body-less comprehension that triggered a GHC 9.12.1 `pprComp` panic; `isDo` is now restricted to `DoExpr`/`MDoExpr` only
  * Fixed: `--noop` pre-flight failure now prints the actual interpreter error to stderr so users can diagnose test format problems (e.g. wrong return type, missing imports) instead of receiving only the generic "test suite does not pass" message
  * Fixed: `--help` footer now uses `footerDoc`/`vsep` so mutator names and exit codes render as structured lines instead of a single reflowed paragraph

## [0.5.3]
  * Fixed: replaced the line-based worker IPC protocol (`workerSerialize`/`workerDeserialize`) with a self-contained JSON object; a single extra newline inside a mutant diff or test output could corrupt the line-based deserialiser; JSON handles embedded newlines safely; a `version` field is included for future schema evolution; verified correct results with `--workers 2` against `Examples/AssertCheckTest.hs`
  * Changed: migrated AST backend from `haskell-src-exts` to the GHC API (`ghc` + `ghc-exactprint >= 1.12`); the parser now uses GHC 9.12's actual parser so all language extensions (`LambdaCase`, `TypeFamilies`, `GADTs`, `LinearTypes`, etc.) are supported; previously any source using an unsupported extension was silently parsed as empty and produced zero mutants
  * Changed: `getASTFromStr` now returns `IO (Either String Module_)` instead of `Either String Module`; callers updated throughout the library and CLI; the `ghc --print-libdir` call is made once per parse, not once per run
  * Changed: mutant serialisation changed from `haskell-src-exts`'s `prettyPrint` to `ghc-exactprint`'s `exactPrint`; unchanged source regions are preserved exactly; several mutators (`negate-literal`, `zero-return`, `pattern-match`, `remove-where-binding`) were updated to emit correct `EpAnn` delta annotations so `exactPrint` produces compilable output
  * Changed: mutations are now generated from non-test declarations only but applied to the full module AST, so `exactPrint` can render every declaration at its original source position without EpAnn corruption
  * Fixed: `remove-self-assign` mutator now correctly recognises `let x = x in …` bindings that GHC parses as `FunBind` rather than `PatBind`
  * Removed: `haskell-src-exts` dependency; `MuOp`, `Mutation`, test helpers, and the `Here` quasi-quoter now use GHC's type aliases (`Module_`, `Expr_`, `Decl_`, etc.)
  * Changed: updated `tested-with` to `GHC ==9.12.1`

## [0.5.2]
  * Changed: replaced the hand-rolled `parseYamlKV` config loader with the `yaml` library; config files now correctly handle quoted strings, inline lists (`[a, b]`), block lists, and multi-line values that the old split-on-`:` parser rejected; unknown config keys are still rejected with a clear error listing valid keys
  * Added: `parseYamlConfigStr` exported from `App.Opts` for testing YAML config parsing from inline strings; three new tests in `CLISpec` cover inline lists, block lists, and unknown-key rejection

## [0.5.1]
  * Changed: replaced the hand-rolled `parseOpts`/`parseOptsFrom` CLI parser with `optparse-applicative`; the binary now generates `--help` output automatically and reports flag errors in the standard format; shell completion scripts are available via `--bash-completion-script` / `--zsh-completion-script`
  * Changed: the HPC coverage flag is now `--tix FILE` (was `-tix FILE`); update any scripts or CI configs that used the old single-dash form
  * Changed: `main` now uses `execParser` directly; the two-pass arg scanning is replaced with a lightweight `extractConfigArg` pre-scan for `--config`; the hand-rolled `help` function is removed in favour of optparse-applicative auto-generated help

## [0.5.0]
  * Changed: `tested-with` in `MuCheck.cabal` narrowed to `GHC ==9.8.2`; the broader matrix in `haskell-ci.yml` is disabled (`if: false`) because it exceeds the five-minute CI budget; broader compatibility is aspirational
  * Removed: `GenerationMode` type (`FirstOrderOnly`/`FirstAndHigherOrder`) and `genMode` field from `Config`; the field was never consulted by `programMutantsWith` (which always used `mutatesN` with order 1); removes dead code and simplifies the `Config` record
  * Added: `showMuVar`, `parseMuVar`, and `matchesMuVarPat` to `Test.MuCheck.Config`; library consumers can now convert `MuVar` values to/from strings and use the same pattern-matching logic as `--disable`/`--enable`; `parseMuVar` round-trips with `showMuVar`; `ConfigSpec` tests cover all constructors
  * Fixed: filter-before-sample ordering in the mutant pipeline; all deterministic filters (`--disable`/`--enable`, annotations, baseline, blacklist, diff-lines, ignore-lines, `--run-mutant-id`) are now applied before sampling; previously filters ran on the already-sampled set so quota was spent on candidates that were subsequently discarded; `--max-mutants` is now also passed to `sampler` directly
  * Changed: decomposed `app/Main.hs` into focused sub-modules: `App.Filter` (filter stages), `App.Output` (loggers and terminal output), `App.Worker` (subprocess parallelism and IPC), `App.Exit` (exit-code policy); `Main.hs` itself now contains only `main`, `runOpts`, `noopCheck`, `resolveTimeout`, `dryRun`, and `help`
  * Changed: removed the redundant once-based applicability probe from `relevantOps` in `Test.MuCheck.Utils.Syb`; the probe traversed the AST O(n_ops) extra times to check if each operator could fire, but `mutate` already handles non-applicable ops by returning an empty list; reduces the per-run traversal count by ~n_ops

## [0.4.23]
  * Fixed: `evalTest` now discovers the `.ghc.environment.*` file in the current directory and passes it to `unsafeRunInterpreterWithArgs` via `-package-env`; on GHC 9.8+ the GHC API no longer reads this file automatically, causing hint to report `WontCompile` for every mutant that imported a project-local package (the entire integration test suite was producing 0 kills); this restores correct behaviour across all supported GHC versions
  * Fixed: `evalMutant` now writes each mutant to a path matching its module name (e.g. `<tmpdir>/<hash>/Examples/AssertCheckTest.hs` for `module Examples.AssertCheckTest`) so that GHC can load it correctly via hint regardless of whether the version enforces file-path/module-name correspondence; previously all mutants were `WontCompile`-skipped on GHC 9.8.2 in CI
  * Fixed: `allTests` now combines both `{-# ANN #-}` annotation-based and naming-convention-based (`prop_*`, `test_*`, `spec_*`) test discovery rather than treating conventions as a fallback; a module that mixes both styles no longer silently drops convention-named tests from evaluation
  * Fixed: `getMix` in `Test.MuCheck.Tix` now returns `IO (Either String Mix)` instead of calling `error`; a missing `.mix` file prints `"Coverage error: cannot find <module> in .hpc — is the test suite built with -fhpc?"` to stderr and exits with code 2
  * Fixed: `--worker-output` is confirmed absent from the user-facing help text (`mucheck -h`); it remains parseable for internal subprocess IPC use only
  * Fixed: both `--logger-json` and `--logger-agentic-json` outputs confirmed to use a consistent 0–1 float scale for `msi`; added a README section documenting the `--logger-json` output format with a JSON example
  * Changed: `Examples/AssertCheckTest.hs` updated to demonstrate naming-convention auto-discovery (`test_*` and `prop_*` prefixes) alongside the legacy `{-# ANN #-}` annotation; `Examples/Main.hs` updated accordingly
  * Fixed: `test/Spec.hs` cleaned up — removed dead manual `main`/`spec` wiring that conflicted with the active `hspec-discover` pragma; added a comment explaining that new `*Spec.hs` files are picked up automatically
  * Added: `test/Test/MuCheck/IntegrationSpec.hs` — end-to-end test that calls the `mucheck` library function on `Examples/AssertCheckTest.hs` and asserts kills > 0 and count consistency; run selectively with `--test-option=--match --test-option="/integration/"`
  * Added: extended `Test.MuCheck.CLISpec` with 18 tests covering flag round-trips, bad-argument error messages, and config-file override behaviour
  * Fixed: reached 100% Haddock coverage across all modules; addressed missing documentation in `AssertCheck`, `AssertCheckAdapter`, and `Print`; fixed stale `testSummaryFn` and `MuOP` references in docstrings

## [0.4.22]
  * Fixed: passing both `--enable` and `--disable` together now exits with code 2 and a clear error message instead of silently letting `--enable` win
  * Changed: extracted `Opts`, `parseOptsFrom`, and related config functions into a new `App.Opts` module so the test suite can exercise CLI parsing directly
  * Added: six unit tests in `Test.MuCheck.CLISpec` covering the `--enable`/`--disable` conflict, unknown flags, and missing file argument

## [0.4.21]
  * Fixed: add `workers` to `schema/mucheck-config-schema.json`; editors with YAML autocomplete now suggest it and schema-validating tools no longer reject it

## [0.4.20]
  * Fixed: `getASTFromStr` now returns `Either String Module_` instead of crashing on parse failure
  * Fixed: `genMutants`, `getAllTests`, and `mucheck` now propagate parse errors gracefully to the terminal and exit with code 2

## [0.4.19]
  * Add `--workers N` flag: evaluate mutants concurrently using N subprocess workers; hint is not thread-safe so each worker is a fresh process; output is synchronized through the parent to prevent interleaved lines

## [0.4.18]
  * Fixed: HPC module name lookup to correctly handle package/target prefixes
  * Fixed: HPC .mix file loading robustness for flattened .hpc directories (common in CI)
  * Refactored: `removeRedundantSpans` for better robustness
  * Improved: MSI accuracy by correctly identifying uncovered code (example MSI improved from 59% to 76%)
  * Add `exclude_dirs` config key: list of path prefixes; skip mutation if the target file path starts with any listed prefix
  * Add `genMutantsWithExtra` API in `Test.MuCheck.Mutation`: accepts additional custom `(MuVar, Module_ -> [MuOp])` selector functions for third-party mutators without forking
  * Auto-discover test functions by naming convention (`prop_*`, `test_*`, `spec_*`) when no `{-# ANN ... "Test" #-}` annotations are present
  * Improve error display: `showE` now produces clean single-line summaries; `WontCompile` shows only the first GHC error message
  * Add covered-MSI >= 50% quality gate to CI mutation workflow using HPC coverage data; copy mix files from dist-newstyle to .hpc/ so getMix can resolve them

## [0.4.17]
  * Add `zero-return` mutator: replace each function match body with the zero value for its declared return type; applies to functions with a type signature in the same module (`Bool` → `False`, `Int`/`Integer` → `0`, `Double`/`Float` → `0.0`, `String` → `""`, `[a]` → `[]`, `Maybe a` → `Nothing`, `IO a` → `return undefined`)
  * Add 8 tests for `removeRedundantSpans` and `removeUncovered` (coverage-filtering code path)
  * Add MuVar coverage test for `zero-return`

## [0.4.16]
  * Add `ignore_source_lines` config key: list of substrings; suppress mutations on source lines containing any substring
  * Add `skip_without_test` config key: when true, skip source modules with no test annotations and exit cleanly
  * Fix output ordering race: after evaluation, read the final progress counts in the main thread and print them before the summary; eliminates interleaving between stderr progress and stdout output
  * Publish JSON Schema for the config file at `schema/mucheck-config-schema.json` with `additionalProperties: false` for editor autocomplete support

## [0.4.15]
  * Add `silent_mode` config key: print only the final summary line; suppress all per-mutant output and the mutator breakdown table
  * Add `max_mutants` config key: cap the total number of sampled mutants before evaluation
  * Add `json_output` config key: persistent path for JSON run summary, equivalent to `--logger-json` but set via config
  * Add `html_output` config key: persistent path for HTML report, equivalent to `--logger-html` but set via config
  * Reject unknown keys in the config file with a clear error message listing all known keys
  * Add a complete `.mucheck.yaml` example to the README documenting all supported config keys

## [0.4.14]
  * Add `--logger-html <file>` flag: write a standalone HTML mutation report with per-mutant diffs, source context, and colour-coded status badges
  * Add `--test-args <arg>` flag: pass additional arguments to the test runner on every invocation (repeatable); forwarded via `withArgs`
  * Add `--coverage` flag: auto-discover a `.tix` coverage file in the current directory without requiring `-tix FILE`
  * Add YAML config file support: auto-load `.mucheck.yaml` from the project root; supported keys: `min_msi`, `min_covered_msi`, `timeout`, `quiet`, `disable_mutators`, `enable_mutators`; CLI flags override config values
  * Add `--config <file>` flag: specify an alternate config file path instead of auto-loading `.mucheck.yaml`
  * Print a live progress line to stderr during evaluation showing kill/alive/error/skip counts; suppressed in `--quiet` mode
  * Add `evaluateMutants` optional per-mutant callback and `[String]` extra-args parameters to the library API
  * Complete the help text: document all flags including `--quiet`, `--verbose`, `--debug`, `--no-diffs`, `--timeout`, `--min-covered-msi`, and `--output-statuses`

## [0.4.13]
  * Add `--logger-agentic-json <file>` flag: write per-mutant JSON with stable IDs, descriptions, context lines, and MSI summary for LLM consumption
  * Add `--git-diff-lines` flag: restrict mutations to lines changed relative to `--git-diff-base` (requires `--git-diff-base`)
  * Add `--keep-mutants <dir>` flag: write mutant files to a named directory and preserve them after evaluation
  * Write mutant files to the system temp directory by default (instead of `.mutants/` in the project); clean up after each evaluation
  * Cache the parsed AST in `genMutantsWith` to avoid double-parsing the source file
  * Add 22 MuVar coverage tests ensuring each mutator produces at least one mutant on a minimal canonical input
  * Enable GitHub Pages for Haddock documentation deployment

## [0.4.12]
  * Add `--logger-github <file>` flag: write GitHub Actions `::warning` annotations for escaped mutants
  * Add `--logger-gitlab <file>` flag: write a GitLab Code Quality JSON artifact for escaped mutants
  * Track non-compilable mutants as `Skipped` (distinct from interpreter `Errors`) in the summary and per-mutator breakdown table
  * Add `MSumSkipped` constructor to `MutantSummary`; `--output-statuses` filter now uses `s` for skipped
  * Add `--timeout-coefficient N` flag: set per-mutant timeout to N × measured baseline test-suite runtime
  * Add `--git-diff-base <ref>` flag: skip mutation if the source file does not appear in `git diff --name-only <ref>`
  * Include `skipped` field in `--logger-json` output

## [0.4.11]
  * Add `--run-mutant-id <id>` flag: evaluate only the mutant with the given stable ID; skips aggregate summary and exit-policy gates
  * Add `--blacklist <file>` flag: suppress mutations whose ID appears in a file (for permanently excluding false-positive mutants)
  * Print a compact unified diff for each mutant by default; `--no-diffs` suppresses it; `--verbose` still shows the full source after the diff
  * Add inline comment annotations: `-- mucheck: disable-next-line` (all mutators) or `-- mucheck: disable-next-line name1,name2` (named mutators) suppress mutations on the following source line
  * Add CI status badges (Mutation, HLint, OSV-Scanner, Docs, License) to README

## [0.4.10]
  * Add `--logger-json <file>` flag: write a compact JSON summary (total, killed, alive, errors, MSI) to a file after each run
  * Include `covered_code_msi` in `--logger-json` output when a `-tix` file is provided
  * Add `--baseline <file>` flag: skip mutants whose stable ID appears in a file from a previous run
  * Add `--update-baseline <file>` flag: write the IDs of surviving mutants to a file after the run
  * Add `.worktrees` to `.gitignore`; fix escaped-newline formatting bug in `.gitignore`

## [0.4.9]
  * Fix bug in `PrimChar` mutation where it incorrectly used the `Char` constructor
  * Refine `replace-mutable-arg` mutator to avoid matching common single-letter variables like `r`, `m`, and `t`
  * Fix compilation warnings regarding partial functions (`head`), non-exhaustive patterns, and redundant `Typeable` deriving
  * Refactor `stopFast` to stop on the first interpreter error, preventing redundant attempts
  * Improve `fullSummary` and `summarizeResults` to robustly handle multiple test results without relying on `last`

## [0.4.8]
  * Add Dependabot configuration for GitHub Actions and Cabal dependencies
  * Add an OSV-Scanner vulnerability scanning workflow to CI
  * Add a code formatting gate using Fourmolu to CI
  * Build and deploy a Haddock documentation site to GitHub Pages
  * Add a cyclomatic complexity gate using Homplexity to CI
  * Add an MSI quality gate to CI that fails the build if the project's own mutation score drops below 50%
  * Audit and remove dead fields (`_maOriginalNumMutants`) in `MAnalysisSummary`
  * Add generated report artifacts to `.gitignore`
  * Add a link to the deployed documentation site in the `README`

## [0.4.7] (Jonathan Baldie)
  * Add `Data.Bits` operators (`.&.`, `.|.`, `xor`, `shiftL`, `shiftR`, `complement`) to the configurable symbol operator groups
  * Skip mutations whose application site falls inside a type signature, class head, or instance head to avoid generating non-compilable mutants
  * Add `--min-covered-msi <pct>` flag: exit with code 5 if the covered-code MSI is below the threshold
  * Add `--ignore-msi-with-no-mutations` flag: treat MSI quality gates as passed when no mutable constructs are found
  * Add `--timeout N` flag: kill mutant evaluation after N seconds
  * Add `--quiet` flag: suppress output for killed and errored mutants; show only alive mutants
  * Add `--verbose` flag: print per-mutant evaluation details (mutant source, test output)
  * Add `--debug` flag: print mutant stable IDs and raw interpreter diagnostics during a run
  * Add `--no-diffs` flag: suppress the per-mutant unified diff output
  * Add `--output-statuses <chars>` flag: filter terminal output to specific result types (`k`, `a`, `e`, `s`)

## [0.4.6] (Jonathan Baldie)
  * Add `flip-either` mutator: flip between `Right x` and `Left x`
  * Add `remove-forkIO` mutator: strip `forkIO`, `async`, and `withAsync` concurrency wrappers
  * Add `bracket-degenerate` mutator: replace `bracket` with `acquire >>= action`, removing cleanup
  * Add `error-guard` mutator: replace exception handlers (`catch`, `handle`, `try`) with no-ops
  * Add `replace-mutable-arg` mutator: replace mutable variables (`ref`, `mvar`, `tvar`) with `undefined`
  * Enable several GHC language extensions by default in `getASTFromStr` (e.g. `ScopedTypeVariables`, `GADTs`, `TypeFamilies`)

## [0.4.5] (Jonathan Baldie)
  * Add `remove-self-assign` mutator: remove `let x = x` and `x <- return x` self-assignments
  * Add `negate-literal` mutator: replace positive numeric literals with their negation
  * Add `string-literal` mutator: replace non-empty string literals in comparisons with `""`
  * Add `bool-operand` mutator: replace operands in `&&` and `||` with `True`/`False`
  * Add `flip-maybe` mutator: flip between `Just x` and `Nothing`
  * Clean up redundant imports in `Mutation.hs`

## [0.4.4] (Jonathan Baldie)
  * Add `case-alt-remove` mutator: remove one alternative at a time from `case...of` expressions
  * Add `case-default-remove` mutator: remove the catch-all `_` or `otherwise` alternative from `case...of` and guards
  * Add `remove-stmt` mutator: remove one statement at a time from `do`-blocks
  * Add `remove-let-binding` mutator: remove individual bindings from `let...in` and `do`-block `let` statements
  * Add `remove-where-binding` mutator: remove individual bindings from `where` clauses
  * Fix AST traversal to reach bindings in nested constructs
  * Add `Stmt`, `Alt`, and `Rhs` support to the `MuOp` framework

## [0.4.3] (Jonathan Baldie)
  * Add `remove-not` mutator: strip `not` from negated sub-expressions
  * Add `remove-negation` mutator: strip `negate` and prefix `-` from expressions
  * Deduplicate identical mutants (same prettyPrint output) before evaluation to avoid redundant test runs
  * Add `--disable NAME` and `--enable NAME` flags for selective mutation; trailing `*` wildcard supported
  * Add hspec tests for `selectRemoveNotOps` and `selectRemoveNegationOps`

## [0.4.2] (Jonathan Baldie)
  * Add `--fail-on-escaped` flag: exit with code 4 if any mutant survives all tests
  * Add `--min-msi PCT` flag: exit with code 5 if MSI falls below the given percentage threshold
  * Add `--noop` flag: run tests on unmodified source before mutation begins; exit with code 3 if they fail
  * Define and document exit codes: 0=pass, 2=bad arguments, 3=noop failure, 4=escaped mutants, 5=MSI below threshold; unknown flags now exit 2 instead of crashing
  * Print per-mutator breakdown table (killed / alive / errors per MuVar variant) after every run summary

## [0.4.1] (Jonathan Baldie)
  * Update `.cabal` metadata: homepage, maintainer, and source-repository stanzas to point to the jonbaldie/mucheck fork
  * Print MSI (killed ÷ (killed + alive)) as a percentage as the top-line metric in the final summary
  * Count file-write errors during mutant creation in `_maErrors`; never silently discard a mutant that could not be written to disk
  * Skip mutations that produce an AST identical to the original after `prettyPrint` to eliminate false no-op escapes
  * Add `--dry-run` flag: print a per-mutator count of all mutations that would be generated without evaluating any

## [0.4.0.1] (Rahul Gopinath)
  * Make mucheck compilable with latest Haskell libraries

## [0.4.0.0] (Rahul Gopinath)
  * Fix function mutation by making it similar to other mutation operators.
  * Allow users to specify their own groups of interchangeable functions
  * Use test annotations to get tets
  * Make testing module based.
  * Use a better datatype so that we can infer the summarization function to use.
  * Samples on mutants rather than mutation operators
  * Extracts the location of mutation for later use.
  * Add more test cases for mutations
  * Read the HPC Tix files, and use them to filter out unused mutants.
  * Failfast when we fail not when we err.
  * Add a sample adapter

## [0.3.0.0] (Rahul Gopinath)
  * Heavy refacoring, now summary is based on mutations rather than tests.
  * Mutation fails fast on either load errors or test failures

## [0.2.1.1] (Rahul Gopinath)
  * Make it usable from d-mucheck
  * Include logfile name for captured output (or the log string otherwise).

## [0.2.1.0] (Rahul Gopinath)
  * Remove need to pass in module name
  * Add new literal mutators including booleans
  * Refactor Mutation so that IO and Rand are pushed further out, and a sampler is introduced that user can override.
  * Fix the bug where maxMutants were just the first n mutants, rather than n being randomly sampled.
  * Move writefile to front where more choices about it can be made.
  * We no longer require modulename to be passed in.
  * Fix bug in replaceFst

## [0.2.0.0] (Rahul Gopinath)
  * Better documentation
  * Add tests for SYB once
  * Split it to a library and adapter modules
  * Simplify adapter interface
  * Capture stdout and stderr of test runs.

## [0.1.3.0] (Rahul Gopinath)
  * Migrate mucheck to Test namespace
  * Add more tests
  * Fix eamples in docs

## [0.1.2.2] (Rahul Gopinath)
  * Handle single pattern function definitions correctly.

## [0.1.2.1] (Rahul Gopinath)
  * Fix minor tagging issue

## [0.1.2.0] (Rahul Gopinath)
  * Update usage docs
  * Add hspec test framework support
  * Add docs on some functions
  * Refactor summarizable to require only two functions
  * Changes to allow random sampling of mutant categories
  * Refactor more functions to common utils
  * Add a changelog
  * Add a todo

## [0.1.1.0] (Rahul Gopinath)
  * Add command line args
  * Add support for executable in cabal
  * Update docs
  * Add hspec tests for common utils
  * Refactor common utils
  * Better description in cabal
  * Better summarizable class for adding new test frameworks

## [0.1.0.1] (Rahul Gopinath)
  * Refactor the entire project
  * Add tests
  * Add docs
  * Fix null check in ops
  * Add support for functions with no parameter and operators (Onetwogoo)

## [0.1.0.0]
  * Added main, examples, mucheck.cabal,readme (Rahul Gopinath)
  * Added HUnit support (Duc Lee)

## [0.0.1.0] 2013-10-11
  * Initial implementation (Duc Lee)
