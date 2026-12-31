# mutaskell

Catch weak tests in Haskell before they calcify: small source changes that
should fail the suite and do not. Mutation testing answers whether the tests
would catch a real bug of that shape — not only whether lines executed.

`mutaskell` is a local CLI built on the GHC parser. It mutates production
source, re-runs your tests, and reports kills, escapes, and scores (including
coverage-aware covered-MSI). Site docs: https://quality-gates.github.io/mutaskell

## Quick start

```console
cabal build --write-ghc-environment-files=always all
cabal run mutaskell -- src/YourModule.hs
```

That mutates the module and prints mutant status. Prefer a coverage-aware run
when you can supply a `.tix` file (see the full guide). Exit non-zero when a
configured score gate fails.

Common next steps:

```console
cabal run mutaskell -- --tix your-test-suite.tix src/YourModule.hs
cabal run mutaskell -- --tix your-test-suite.tix --min-covered-msi 70 src/YourModule.hs
cabal run mutaskell -- --git-diff-base origin/main .
```

Ready-made CI and config samples live in `setups/`.

## Install

Build from this repository with Cabal (see the full guide for package setup and
the sample adapter). Published docs: https://quality-gates.github.io/mutaskell

## Tune the gate

Drop a `.mucheck.yaml` in the project root:

```yaml
min_covered_msi: 70
timeout: 30
workers: 4
quiet: true
```

`min_covered_msi` needs coverage data: pass `--tix FILE` (or `--coverage`).
Raise floors over time. Use covered-MSI so untested new code does not look like
weaker existing tests. Diff-only and baseline-style workflows are in the full
guide and `setups/`.

## Suppress one intentional exception

Disable mutators or narrow scope via config and CLI. See the full guide
(Supported Mutations, Config file, project mode).

For a source-local suppression, put `-- mucheck: disable-next-line` immediately
before the line to skip. Add comma-separated mutator names to limit the
suppression; names may end in `*` for a prefix match, so `other:*` matches all
`other:` mutators and `*` suppresses every mutator on the next line.

## Drop it into CI

```yaml
# GitHub Actions — copy setups/github-actions.yml
- run: cabal build --write-ghc-environment-files=always all
- run: cabal run mutaskell -- --tix your-test-suite.tix --min-covered-msi 70 src
```

```yaml
# GitLab — see setups/gitlab-ci.yml for Code Quality artifacts
```

## Maintainers

Run `bash scripts/dogfood.sh` to mutation-test the production Haskell in `src/`
and `app/` against the real Cabal test suite. The script works in a private
copy and writes build logs, mutation results, and completion evidence beneath
`.mutaskell/`. Save the evidence with your review before starting another
audit. The next run removes the previous report marked `.managed`. Only one
audit can run per checkout. If a hard kill leaves `.mutaskell/.dogfood-lock`,
check that no audit is running before removing the empty lock directory.

The unchanged suite must pass within the same time limit as each mutant.
If the suite times out on unchanged code or on a mutant, the audit stops
without a score. Check `mutation.log` in the report for the baseline timing
and any timeout. If the unchanged suite needs more than the local 30 seconds,
run the audit on an isolated GitHub Actions runner. Ordinary project runs
still give the baseline unlimited time and count mutant timeouts as kills.

This is a manual audit; automated PR dogfooding is planned as a
diff-aware workflow. See
[Coding standards](CODING_STANDARDS.md#production-mutation-gate) for the required
score, metric choice, and rules for accepting a run.

Full guide below. Site docs: https://quality-gates.github.io/mutaskell  
Started as a fork of [MuCheck](https://github.com/vrthra/mucheck); rewritten on
the GHC parser with CLI, coverage-guided mutation, and CI integrations.

---

# Why mutation testing?

Code coverage tells you which lines executed during a test run. It tells you nothing about whether the tests would catch a bug. A test suite that calls every function without ever checking return values will show 100% coverage while catching nothing.

Mutation testing answers the harder question: **if the code were wrong, would the tests fail?** mutaskell makes small, deliberate changes to your source — flipping `+` to `-`, swapping `True` to `False`, dropping a base case, replacing `Just x` with `Nothing` — and re-runs the test suite. If the tests still pass, that mutation *escaped*. An escaped mutant means a real bug of that shape would go undetected in production too.

## It catches AI-generated test slop

LLMs are good at producing tests that pass. They're not optimising for tests that would catch bugs — they're producing code that looks like tests. Mutation testing exposes the difference.

**Testing existence instead of value.** An LLM asked to test a lookup function will often write:

```haskell
it "finds the user" $
  Map.lookup userId db `shouldSatisfy` isJust
```

Mutate the value stored in the map — wrong role, wrong email, anything — and this test still passes. It only checks that *something* came back. `shouldBe (Just expectedUser)` kills the mutant; `shouldSatisfy isJust` does not.

**Avoiding boundary values.** Given a validation function:

```haskell
isValidEmail :: String -> Bool
isValidEmail s = '@' `elem` s && '.' `elem` s
```

An LLM writes ``isValidEmail "user@example.com" `shouldBe` True``. Mutate `&&` to `||` — the test input has both characters, so it still returns `True` and the test still passes. The mutant only dies when you test an input like `"user@example"` (has `@` but no `.`), which the LLM never thought to include.

**Testing the wrong property.** For a sort function, an LLM often asserts on length rather than order:

```haskell
it "sorts a list" $
  length (qsort [3,1,2]) `shouldBe` 3
```

Mutate the comparator so equal elements end up in the wrong partition. Length is still 3. The test passes. ``qsort [3,1,2] `shouldBe` [1,2,3]`` kills it immediately.

**Testing each function in isolation with cherry-picked inputs.** A pipeline `parse → validate → process` gets three separate unit tests, each with a hand-crafted input that happens to work. Mutate `parse` to return a slightly wrong value — a default port of `0` instead of `80` — and all three tests still pass because `validate` and `process` are fed their own canned inputs, not `parse`'s output. Only an end-to-end test that feeds a real input through the whole pipeline and checks the final result would catch it.

The common thread: the tests verify that code ran, not that it produced the right answer. Mutation testing forces that distinction into the open.

## The metric to track: covered-MSI

Raw MSI counts mutations in code your tests never execute. Add a new function with no tests yet, and your score drops — not because your existing tests got weaker, but because there's more untested code. That's a coverage problem, not a test quality problem, and conflating the two makes the number hard to act on.

Covered-MSI only counts mutations in lines your test suite actually ran through, using GHC's HPC coverage data. It stays flat when you add untested code and drops when your existing tests stop catching things they used to catch. That's the signal worth gating on in CI.

Use `--min-covered-msi 70` as a starting point. To get covered-MSI, build your test suite with `--enable-coverage` and pass the resulting `.tix` file via `--tix` — the get-started section below shows the exact commands.

Two edge cases behave conservatively: if your tests cover none of the module's mutants, covered-MSI is 0% (not silently replaced by the raw MSI); and if `--min-covered-msi` is set but no coverage data is available at the end of a run, the run fails with an error naming the missing prerequisite.

## Get started

**Minimal run** (no coverage data):

```bash
cabal build --write-ghc-environment-files=always all
cabal run mutaskell -- src/YourModule.hs
```

**With coverage** (recommended — unlocks covered-MSI):

```bash
# Build and run your test suite with coverage instrumentation
echo "package your-package-name" > cabal.project.local
echo "  coverage: True" >> cabal.project.local
cabal run exe:your-test-suite
rm -f cabal.project.local

# Copy .mix files where mucheck can find them
mkdir -p .hpc
find dist-newstyle -name "*.mix" -exec cp {} .hpc/ \;

# Pass the generated .tix file to mucheck
cabal run mutaskell -- --tix your-test-suite.tix src/YourModule.hs
```

**With a config file** — drop a `.mucheck.yaml` in your project root:

```yaml
min_covered_msi: 70    # fail CI if covered-MSI drops below 70%
timeout: 30            # kill slow mutant evaluations after 30s
workers: 4             # evaluate 4 mutants in parallel
quiet: true            # only print surviving mutants, not every kill
```

**CI and config examples** — the `setups/` directory in this repo contains ready-to-use files:

| File | What it is |
| :--- | :--- |
| `setups/github-actions.yml` | Complete GitHub Actions workflow; copy to `.github/workflows/mutation.yml` |
| `setups/gitlab-ci.yml` | GitLab CI job with Code Quality artifact; paste into `.gitlab-ci.yml` |
| `setups/conservative.mucheck.yaml` | Low bar for first adoption; rename to `.mucheck.yaml` and raise the threshold over time |
| `setups/strict.mucheck.yaml` | High bar for mature or greenfield projects |
| `setups/diff-only.mucheck.yaml` | Only mutates changed lines; pair with `--git-diff-base` for fast PR checks |

The `--write-ghc-environment-files=always` flag is required so the `hint` interpreter can find your project's modules at runtime. The `.ghc.environment.*` file it generates is already in `.gitignore`.

# Documentation

Full documentation is available on the [mutaskell GitHub Pages site](https://quality-gates.github.io/mutaskell).

# Install required packages:

```
$ cabal update
$ cabal install cabal-install
$ cabal install --only-dependencies --enable-tests
```
# Use the provided sample adapter

We are going to use the simplistic `Test.Mutaskell.TestAdapter.AssertCheck`
module for our example.

First, we need the coverage information of our tests. While it is not
a required part, it is *strongly* recommended that you provide the coverage
information of your module using `-fhpc` flag to ghc. mutaskell can cut down
on the number of mutants generated drastically by using the `HPC` information.
In order to run `sample-test` with coverage enabled we have to pass the `--enable-coverage` flag to cabal.
The coverage information is written to the file`sample-test.tix` in the current directory.

```
cabal run --enable-coverage exe:sample-test
```

We are now ready to run mucheck, let us run it.

```
cabal run mutaskell -- --tix sample-test.tix Examples/AssertCheckTest.hs
```

This results (after a sufficiently large time) in

```
Total mutants: 19 (basis for %)
        Covered: 13
        Sampled: 13
        Errors: 0  (0%)
        Alive: 1/19
        Killed: 12/19 (63%)
```
This suggests that initially `19` mutants were generated, which was reduced to
just 13 mutants that contained mutations where test suites can find them.

The run resulted in just one of the mutants being alive, with a mutation score
of 63%.

All the steps above can also be done by running this make command in mutaskell
directory.

```
make hpcex
```

## Important

Currently `mutaskell` is restricted to running mutation analysis on a single
module at a time. In order for it to work, the module being tested should
contain the tests also.

mutaskell discovers test functions in two ways:

1. **Naming convention**: Functions whose names start with `prop_`, `test_`, or `spec_` are picked up automatically.
2. **Annotation**: Any function annotated with `{-# ANN <name> "Test" #-}` is treated as a test. Use this as an opt-in override for names that do not follow a convention.

If you have supporting functions that should not be mutated, annotate them with `{-# ANN <name> "TestSupport" #-}`.
This allows mutaskell to find the tests to run, and also to figure out which of
the functions to leave alone while mutating.

Take a look at the `Examples/AssertCheckTest.hs` to see how mucheck expects the
module to be.

## Supported Mutations

mutaskell currently supports:

1.  Literal values (Int, Float, Char, String, Bool)
2.  Standard functions and operators substitution (includes `&&`/`||` swap, `foldl`/`foldr` swap, all comparison, arithmetic, and bitwise operator groups, and idiomatic same-type neighbour pairs: `all`/`any`, `and`/`or`, `take`/`drop`, `tail`/`init`, `takeWhile`/`dropWhile`, `elem`/`notElem`, `div`/`quot`, `mod`/`rem`, `words`/`lines`, `unwords`/`unlines`, and `when`/`unless`)
3.  If-else swapping
4.  Guarded boolean negation
5.  Pattern match permutation and removal
6.  `not` removal from negated expressions (`remove-not`)
7.  `negate` removal from expressions (`remove-negation`)
8.  `case...of` alternative removal (`case-alt-remove`)
9.  Default alternative (`_` or `otherwise`) removal from `case...of` and guards (`case-default-remove`)
10. Do-block statement removal (`remove-stmt`)
11. Let-binding removal from `let...in` and `do` blocks (`remove-let-binding`)
12. Where-binding removal from declarations (`remove-where-binding`)
13. Self-assignment removal: `let x = x` and `x <- return x` (`remove-self-assign`)
14. Numeric literal negation: `42` → `(negate 42)` (`negate-literal`)
15. String literal replacement in comparisons with `""` (`string-literal`)
16. Boolean operand replacement in `&&` and `||` with `True`/`False` (`bool-operand`)
17. `Maybe` value flipping: `Just x` ↔ `Nothing` (`flip-maybe`)
18. `Either` value flipping: `Right x` ↔ `Left x` (`flip-either`)
19. Concurrency wrapper removal: `forkIO`, `async`, `withAsync` (`remove-forkIO`)
20. Resource bracket degeneration: `bracket acquire release action` → `acquire >>= action` (`bracket-degenerate`)
21. Exception handler removal: `catch`, `handle`, `try` replaced with no-ops (`error-guard`)
22. Mutable argument replacement: `IORef`/`MVar`/`TVar` replaced with `undefined` (`replace-mutable-arg`)
23. Zero-return: replace each function match body with the zero value for its declared return type — `False`, `0`, `""`, `Nothing`, `[]`, or `return undefined` for IO (`zero-return`)
24. Explicit list literal emptying or one-element removal: `[x, y, z]` → `[]` or `[x, z]` etc. (`list-literal`)
25. Monadic bind stripping: `x <- action` → `_ <- action`, testing that the bound value is used (`bind-to-sequence`)
26. Pattern constructor flip: `Just x`/`Nothing`, `Left e`/`Right e`, `True`/`False` in patterns (`pattern-constructor`)
27. Append strip: `xs ++ ys` → `xs` or `ys`, testing that both halves of a concatenation are needed (`append-strip`)
28. Argument flip for known binary functions: `compare x y` → `compare y x` (`flip-args`)
29. `seq` strip: `seq x y` → `y`, testing that forced evaluation is required (`seq-strip`)
30. Tuple component swap: `(a, b)` → `(b, a)` (`tuple-swap`)
31. `Ordering` literal flip: `GT` ↔ `LT`, `EQ` → `GT` or `LT` (`ordering-literal`)

### Mutation Types: Before & After

Each mutant is a single, minimal change to your source. Below is a concrete example for every mutation type.

**1. Literal values** — substitutes nearby numeric, char, string, or bool literals

```haskell
-- Before
threshold = 10
-- After
threshold = 11
```

**2. Functions and operators** — swaps operators or functions within configured groups (arithmetic, comparison, bitwise, logical `&&`/`||`, folds `foldl`/`foldr`, and more)

```haskell
-- Before
x = a + b
-- After (arithmetic)
x = a - b
-- Before
result = a && b
-- After (logical)
result = a || b
-- Before
sorted = foldl f z xs
-- After (fold direction)
sorted = foldr f z xs
```

The group also includes idiomatic same-type **neighbour pairs** — the "right
shape, wrong neighbour" mistakes that compile cleanly and slip past weak tests:

```haskell
ok    = all (> 0) xs    -- → any (> 0) xs      (quantifier)
first = take 3 xs       -- → drop 3 xs         (list slicing)
keep  = takeWhile p xs  -- → dropWhile p xs
found = x `elem` xs     -- → x `notElem` xs    (membership)
h     = x `div` 2       -- → x `quot` 2        (integral division)
when c act             -- → unless c act       (monadic conditional)
```

Two of these are deliberately narrow probes. `div`/`quot` and `mod`/`rem`
differ **only on negative operands** (floor vs truncate), so a surviving
mutant means your tests never exercised a negative input. And `when`/`unless`
only mutates when `unless` is in scope — a module that imports just `when` from
`Control.Monad` will see that mutant skipped as non-compilable.

**3. If-else swapping** — swaps the then and else branches

```haskell
-- Before
if valid then "ok" else "fail"
-- After
if valid then "fail" else "ok"
```

**4. Guarded boolean negation** — negates a guard condition

```haskell
-- Before
f x | x > 0 = "positive"
-- After
f x | not (x > 0) = "positive"
```

**5. Pattern match permutation and removal** — reorders clauses or drops one

```haskell
-- Before
classify 0 = "zero"
classify n = "nonzero"
-- After (permutation)
classify n = "nonzero"
classify 0 = "zero"
```

**6. `not` removal** (`remove-not`) — strips `not` from a negated predicate

```haskell
-- Before
guard (not (null xs))
-- After
guard (null xs)
```

**7. `negate` removal** (`remove-negation`) — strips `negate` from an expression

```haskell
-- Before
abs (negate x)
-- After
abs x
```

**8. `case...of` alternative removal** (`case-alt-remove`) — removes one branch

```haskell
-- Before
case x of { Just v -> v; Nothing -> 0 }
-- After
case x of { Nothing -> 0 }
```

**9. Default alternative removal** (`case-default-remove`) — removes the `_` or `otherwise` branch

```haskell
-- Before
case x of { 0 -> "zero"; _ -> "other" }
-- After
case x of { 0 -> "zero" }
```

**10. Do-block statement removal** (`remove-stmt`) — removes one statement from a `do` block

```haskell
-- Before
do
  logEvent ev
  processEvent ev
-- After
do
  processEvent ev
```

**11. Let-binding removal** (`remove-let-binding`) — removes one binding from a `let...in` or `do let`

```haskell
-- Before
let result = compute x
    adjusted = result + 1
in adjusted
-- After
let adjusted = result + 1
in adjusted
```

**12. Where-binding removal** (`remove-where-binding`) — removes one binding from a `where` clause

```haskell
-- Before
f x = g y
  where y = x + 1
-- After
f x = g y
```

**13. Self-assignment removal** (`remove-self-assign`) — removes `let x = x` or `x <- return x`

```haskell
-- Before
do
  x <- return x
  process x
-- After
do
  process x
```

**14. Numeric literal negation** (`negate-literal`) — wraps a numeric literal with parenthesised `negate`

```haskell
-- Before
offset = 42
-- After
offset = (negate 42)
```

**15. String literal replacement** (`string-literal`) — replaces the string in a comparison with `""`

```haskell
-- Before
x == "hello"
-- After
x == ""
```

**16. Boolean operand replacement** (`bool-operand`) — replaces one operand of `&&` or `||` with `True` or `False`

```haskell
-- Before
valid && authorised
-- After
True && authorised
```

**17. `Maybe` flipping** (`flip-maybe`) — swaps `Just x` and `Nothing`

```haskell
-- Before
Just result
-- After
Nothing
```

```haskell
-- Before
isNothing value
-- After
isNothing (Just undefined)
```

**18. `Either` flipping** (`flip-either`) — swaps `Right x` and `Left x`

```haskell
-- Before
Right result
-- After
Left result
```

**19. Concurrency wrapper removal** (`remove-forkIO`) — drops `forkIO`, `async`, or `withAsync`

```haskell
-- Before
forkIO (worker queue)
-- After
worker queue
```

**20. Resource bracket degeneration** (`bracket-degenerate`) — removes the release action from `bracket`

```haskell
-- Before
bracket acquire release action
-- After
acquire >>= action
```

**21. Exception handler removal** (`error-guard`) — replaces `catch`/`handle`/`try` with a no-op

```haskell
-- Before
catch (riskyOp x) handler
-- After
riskyOp x

-- Before
handle handler (riskyOp x)
-- After
riskyOp x

-- Before
try (riskyOp x)
-- After
return (Right (riskyOp x))
```

**22. Mutable argument replacement** (`replace-mutable-arg`) — replaces an `IORef`/`MVar`/`TVar` argument with `undefined`

```haskell
-- Before
modifyIORef ref (+1)
-- After
modifyIORef undefined (+1)
```

**23. Zero-return** (`zero-return`) — replaces the body of a function clause with the zero value for its return type

```haskell
-- Before
isValid x = x > 0
-- After
isValid x = False
```

**24. Explicit list literal** (`list-literal`) — empties a non-empty list or removes one element

```haskell
-- Before
xs = [1, 2, 3]
-- After (empty)
xs = []
-- After (one removed)
xs = [2, 3]
```

**25. Monadic bind stripping** (`bind-to-sequence`) — replaces `x <- action` with `_ <- action`, testing that the bound value is used downstream

```haskell
-- Before
result <- readFile path
return result
-- After
_ <- readFile path
return result  -- compile error: 'result' unbound
```

**26. Pattern constructor flip** (`pattern-constructor`) — flips a constructor in a pattern: `Just`↔`Nothing`, `Left`↔`Right`, `True`↔`False`

```haskell
-- Before
f (Just x) = x + 1
f Nothing  = 0
-- After
f Nothing  = x + 1  -- x unbound: compile error (killed)
f (Just _) = 0
```

**27. Append strip** (`append-strip`) — replaces `xs ++ ys` with `xs` or with `ys`, testing that both halves are needed

```haskell
-- Before
result = prefix ++ suffix
-- After (left only)
result = prefix
-- After (right only)
result = suffix
```

**28. Argument flip** (`flip-args`) — swaps the two arguments of a known binary function

```haskell
-- Before
cmp = compare x y
-- After
cmp = compare y x
```

**29. `seq` strip** (`seq-strip`) — removes `seq x y`, replacing it with `y`, testing that the forced evaluation is required

```haskell
-- Before
f x acc = seq acc (acc + x)
-- After
f x acc = acc + x
```

**30. Tuple swap** (`tuple-swap`) — swaps the two components of a pair expression

```haskell
-- Before
pair = (key, value)
-- After
pair = (value, key)  -- compile error when types differ (killed)
```

**31. `Ordering` literal flip** (`ordering-literal`) — flips `GT` ↔ `LT`; replaces `EQ` with `GT` or `LT`

```haskell
-- Before
cmp = GT
-- After
cmp = LT
```

### Language Extensions

mutaskell uses the actual GHC parser (via `ghc` + `ghc-exactprint`) so it
supports **all** GHC language extensions out of the box — `LambdaCase`,
`TypeFamilies`, `GADTs`, `LinearTypes`, `OverloadedStrings`, and anything else
GHC 9.12 accepts.  There is no extension whitelist; if GHC can parse your
source, mutaskell can mutate it.

### Command-Line Interface

mutaskell supports several CLI flags for configuring mutation runs and output:

*   `--dry-run`: Show mutation counts by type without evaluating, plus the
    discovery scan counts and CPP macro scans the run performed.
*   `--noop`: Verify tests pass on unmodified source first (exits with 3 on failure).
*   `--fail-on-escaped`: Exit with code 4 if any mutant survives.
*   `--run-mutant-id ID`: Evaluate one stable mutant ID. Aggregate output is suppressed, but quality gates still apply; an ID with no matching mutant exits with code 2.
*   `--min-msi PCT`: Exit with code 5 if overall MSI is below PCT percent.
*   `--min-covered-msi PCT`: Exit with code 5 if covered-code MSI is below PCT percent. Requires `--tix FILE`, or `--coverage` finding a `.tix`; without one the run exits with code 2 before mutating.
*   `--ignore-msi-with-no-mutations`: Treat MSI quality gates as passed when no mutable constructs are found.
*   `--disable NAME` / `--enable NAME`: Skip or run only mutants of the named type (repeatable).
*   `--quiet`: Suppress output for killed and errored mutants; show only alive mutants.
*   `--verbose`: Print per-mutant evaluation details (mutant source, test output).
*   `--debug`: Print raw interpreter diagnostics and mutant type during a run.
*   `--no-diffs`: Suppress the per-mutant unified diff output.
*   `--output-statuses CHARS`: Filter terminal output to specific result types (`k`, `a`, `e`, `s`).
*   `--workers N`: With N greater than one, reuse N subprocesses to evaluate mutants concurrently. Each process runs its own hint interpreter. The default is serial evaluation.
*   `--reuse-session` (config: `reuse_session: true`, default off): Load each mutant once and run its tests in order in one hint session. Use this only when tests are independent: imported modules can retain state between tests. With AssertCheck's `withCheck`, a timeout can count as an interpreter error instead of a test failure. Keep the default fresh session per test if you rely on that distinction.
*   `--timeout N`: Kill mutant evaluation after N seconds.
*   `--timeout-coefficient N`: Set per-mutant timeout to N × measured baseline test-suite runtime.
*   `--logger-github FILE`: Write GitHub Actions `::warning` annotations for escaped mutants to FILE.
*   `--logger-gitlab FILE`: Write a GitLab Code Quality JSON artifact for escaped mutants to FILE.
*   `--git-diff-base REF`: Skip mutation if the source file is not in `git diff --name-only REF`. In project mode, scopes discovered source files to changes relative to REF. If `git diff` fails, for example because REF does not exist or was not fetched, mutaskell writes `Error: git diff failed for base ref 'REF'` to stderr and exits with code 2.
*   `--git-diff-lines`: Restrict mutants to lines changed relative to `--git-diff-base` (requires `--git-diff-base`). In project mode, restricts evaluated mutants in changed files to modified lines.
*   `--baseline FILE`: Skip mutants whose stable ID appears in FILE.
*   `--update-baseline FILE`: Add the IDs of escaped mutants to FILE. IDs already in FILE stay, so `--baseline FILE --update-baseline FILE` records new escaped mutants and keeps the known ones. Delete FILE to start a new baseline.
*   `--keep-mutants DIR`: Write mutant files to DIR and keep them after evaluation (default: system temp, deleted after each evaluation).
*   `--logger-agentic-json FILE`: Write per-mutant JSON with stable IDs, descriptions, context, and MSI summary for LLM consumption.
*   `--logger-html FILE`: Write a standalone HTML mutation report to FILE with per-mutant diffs, source context, and a colour-coded summary.
*   `--test-args ARG`: Pass ARG to the test runner on every invocation (repeatable). In project and `--exec` modes, arguments are appended after `--` to the detected or specified test command.
*   `--coverage`: Auto-discover a `.tix` coverage file in the current directory without requiring `--tix FILE`. If none is found the run proceeds without coverage.
*   `--tix FILE`: If FILE does not exist or does not parse, the run exits with code 2 and an error naming FILE.
*   `--config FILE` / `--config=FILE`: Load config from FILE instead of auto-loading `.mucheck.yaml` from the project root. If FILE does not exist, mutaskell exits with code 2 and an error.
*   Missing source file: a file argument that does not exist (plain run, `--dry-run`, or `--exec`) exits with code 2 and `Error: file not found: PATH`, instead of an uncaught exception.
*   `--exec`: Orchestrator mode — drive the project's real build/test commands instead of the `hint` interpreter (see below).
*   `--build-cmd CMD`: Build command for project/`--exec` mode (default: auto-detected, e.g. `cabal build all`).
*   `--test-cmd CMD`: Test command for project/`--exec` mode (default: auto-detected, e.g. `cabal test all`).
*   `--max-mutants N`: Cap the total number of mutants evaluated (in project mode, across the whole run).
*   `--time-budget SECONDS`: Stop a project run after a wall-clock budget and report a partial score.

### How mutants are sampled

`--max-mutants N` (and the library `maxNumMutants` setting) caps how many
mutants a run evaluates. The quota is spent at one of two stages:

*   **Operator-first sampling.** A single-file run that requests no coverage
    data (`--coverage`, `--tix`) and applies no candidate filter (`--disable`,
    `--enable`, baseline, blacklist, `--run-mutant-id`, `--ignore-lines`,
    `--git-diff-lines`, or inline `-- mucheck: disable-next-line`
    suppression) samples mutation operators before any mutant is applied and
    rendered. Only the selected operators cost rendering work, so generation
    time is bounded by the sample size: each selected operator applies at
    exactly one site, so at most one application and one rendering are
    performed per selected operator. A configured filter counts as active
    even when its file or list is empty. Duplicate sources and no-op mutants
    may make the final sample smaller than the cap; mutaskell does not draw
    more operators to refill it. The library `mucheck` entry point uses the
    same operator-first sampling when its coverage file holds no data for the
    module.
*   **Rendered sampling.** Single-file runs with a coverage requirement or any
    candidate filter first apply and render every candidate, deduplicate the
    rendered sources, apply the filters in order, and then sample the filtered
    list. These runs need the full candidate list, so generation costs more.

Project mode applies its span and mutator-name filters to operators before
sampling and rendering; see below.

Both stages use the same per-mutator fractions and the same cap. The two
stages draw from different populations (operators versus rendered mutants), so
an eligible run does not select the same mutants as the same run with one
filter active. Deduplication keeps the first candidate for each mutator and
source site, and indexes candidates by a source hash with full comparison on
collisions, so distinct sources are never dropped because their hashes match.

### Project mode (run on a whole repository or subtree)

Point mutaskell at a **directory** and it runs over that scope the way
Infection (PHP) or a folder-level Go tool does — no flags required:

```bash
mutaskell ~/code/pandoc      # a whole repo
mutaskell .                  # the project you're standing in
mutaskell src                # scope mutation to files under src/
```

In project mode mutaskell:

*   **separates mutation scope from project root** — pointing at a subdirectory
    (e.g. `src`) mutates only files within that scope while build and test
    commands run from the project root (discovered by walking up for
    `cabal.project`, `*.cabal`, or `stack.yaml`);
*   **auto-detects** the build/test commands (cabal → `cabal build all` /
    `cabal test all`; stack → `stack build` / `stack test`); override with
    `--build-cmd` / `--test-cmd`;
*   **discovers** source files from the `hs-source-dirs` declared in the
    project's `.cabal` files, plus each package directory, while skipping
    hidden dot-directories such as `.mutants/` and `.mutaskell/`;
*   **filters operators before sampling** — `--disable` / `--enable`, inline
    `-- mucheck: disable-next-line` annotations (including mutator names and
    `*` wildcards), `ignore_source_lines`, and `--git-diff-lines` restrict the
    operator set before mutants are sampled or rendered. The same filters apply
    in project dry runs and evaluation, so the sample budget is spent on
    eligible operators;
*   runs the **baseline** build + test exactly once, then mutates each file in
    turn, driving the real toolchain (same classification as `--exec` below);
*   **survives bad files** — a file it cannot parse or whose generation blows up
    is logged and skipped, and the run continues;
*   is **resumable** — completed files are recorded in `.mutaskell/progress`, so
    an interrupted run skips finished work on re-run; `.mutaskell/progress` is
    cleared when a run completes all files so the next run starts fresh. Delete
    `.mutaskell/` to force a fully fresh run if an interrupted run should not be
    resumed. Each run clears `.mutaskell/survivors.txt` and writes a before/after
    diff for each survivor it finds. Save the report before resuming if you need
    the results for files that already finished;
*   ends with a single **project-level score**.

All run-state (progress, survivor report, build/test log) lives under a single
`.mutaskell/` directory in the project root, so the rest of the tree stays clean.
Add `.mutaskell/` to the target repo's `.gitignore`.

Because each mutant drives a real build + test, scope large repos with a budget:

```bash
mutaskell ~/code/pandoc --max-mutants 200          # cap total mutants
mutaskell ~/code/pandoc --time-budget 1800         # stop after 30 minutes
```

A budgeted run stops early and reports a partial score rather than running
unbounded.

Parallel runs: `--jobs N` shards the files across N isolated copies of the repo
(one worker subprocess each) and merges the results. Isolation is required
because the orchestrator edits files in place. Each worker pays a cold first
build (`dist-newstyle` is not copied), so the speedup shows once per-mutant
build+test dominates; sharding is per-file, so very uneven file sizes limit the
gain on small repos.

```bash
mutaskell ~/code/megaparsec --jobs 4 --max-mutants 200
```

Coverage-guided generation: with `--tix FILE` (or `--coverage` to auto-discover
a `.tix` in the project root), operators in code the test suite does not exercise
are dropped before sampling — tests can only kill mutants in code they run, so
this skips wasted build/test cycles. Generate the `.tix` by running the suite
with HPC first (e.g. `cabal test --enable-coverage`). Note: for cabal projects
the `.mix` files live under `dist-newstyle`; point `.hpc` resolution at them (a
symlink works) — fully automatic discovery of the cabal HPC layout is not yet
done. In project mode, the selected `.tix` is parsed once per run and reused
for every source file.

### Orchestrator mode (`--exec`)

By default mutaskell evaluates each mutant by loading it into an in-process
`hint` interpreter.  That works for a single self-contained module but cannot
cope with a real multi-package project: it does not see the project's
dependencies, build configuration, or test suite.

`--exec` switches to the model used by tools like Infection (PHP) and Stryker:
it edits the source file in place, runs the project's **own** build and test
commands, and classifies each mutant by what the real toolchain does with it.

```bash
# From the project root, with a green test suite:
mutaskell src/MyModule.hs --exec \
  --build-cmd "cabal build" \
  --test-cmd  "cabal test"
```

Classification:

| Toolchain result            | Outcome   |
| :-------------------------- | :-------- |
| build fails                 | `Skipped` (compiler rejected the mutant; not a real kill) |
| build ok, tests fail        | `Killed`  |
| build ok, tests pass        | `Alive`   (a gap in the tests) |
| tests exceed `--timeout`    | `Killed`  (the change caused non-termination) |

Notes and current limitations (being honest about the edges):

*   The unmodified project **must build and its tests must pass** first;
    otherwise a failure cannot be attributed to a mutation (exit 3).
*   The original file is restored after every mutant **and** on interrupt, so a
    cancelled run never leaves mutated source behind.  Build/test output for the
    last command is written to `.mutaskell/exec.log`.
*   It is **slow**: each mutant triggers a real (incremental) recompile plus a
    test run.  Scope tightly with `--enable`, coverage, or a narrow test command
    (e.g. `--test-cmd 'cabal test spec --test-options "--skip integration"'`).
*   **CPP** files (`#if`/`#ifdef`) are parsed via `ghc-exactprint`'s CPP path.
    `MIN_VERSION_*` guards additionally need cabal's generated `cabal_macros.h`,
    which is auto-discovered under `dist-newstyle` once the project is built
    (which `--exec` requires anyway). Simple version/OS guards parse without it.
*   Some files (dense literal tables) make **generation** itself blow up; `--exec`
    bounds it with a timeout and aborts with a message rather than hanging.
*   `--exec` operates on **one file**; to run over a whole repository, use
    project mode (point mutaskell at a directory — see above).

See `docs/orchestrator-roadmap.md` for measured evidence and the remaining work.

### JSON logger output

The `--logger-json FILE` flag writes a compact JSON summary after each run. The `msi` and `covered_code_msi` fields are always reported on a **0–1 scale** (not as percentages):

```json
{
  "total": 42,
  "killed": 30,
  "alive": 10,
  "skipped": 2,
  "errors": 0,
  "msi": 0.75,
  "covered_code_msi": 0.80
}
```

`covered_code_msi` is `null` when no `--tix` file is provided. The `--logger-agentic-json` output uses the same 0–1 scale for `msi` in its `summary` object.

`--logger-json`, `--logger-github`, `--logger-gitlab`, `--logger-agentic-json`, `--logger-html`, and `--update-baseline` create missing parent directories before writing. A report path such as `build/reports/summary.json` does not require the folder to exist first.

### Config file

mutaskell auto-loads `.mucheck.yaml` from the project root if it exists. CLI flags override config values. Supported keys:

```yaml
# .mucheck.yaml — example config; unknown keys are rejected with an error
# JSON Schema: schema/mucheck-config-schema.json
min_msi: 80                       # Minimum required MSI (0–100); exit 5 if below
min_covered_msi: 80               # Minimum required covered-code MSI (requires --tix)
timeout: 30                       # Per-mutant timeout in seconds
max_mutants: 200                  # Cap the total number of sampled mutants
quiet: true                       # Suppress killed/error output; show only survivors
silent_mode: true                 # Print only the final summary line; no per-mutant output
skip_without_test: true           # Skip files with no test annotations; exit 0
json_output: mucheck.json         # Always write a JSON summary here after every run
html_output: mucheck.html         # Always write an HTML report here after every run
disable_mutators: [literal-values, negate-if-else]  # Mutators to skip
enable_mutators: [functions]                         # Restrict to these mutators only
ignore_source_lines: [NOTEST, uncovered]             # Skip mutations on lines containing these substrings
exclude_dirs: [vendor/, generated/]                  # Skip target if path starts with any listed prefix
```

In project mode, an `exclude_dirs` entry with more than one path part, such as `src/generated`, excludes that directory and everything below it, relative to the project root. An entry that is one directory name, such as `generated` or `generated/`, excludes every directory with that name at any depth.
