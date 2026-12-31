module Test.Mutaskell.CLISpec where

import System.Directory (doesFileExist, removePathForcibly, withCurrentDirectory)
import System.Exit (ExitCode (..))
import System.IO (writeFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (callProcess, readProcessWithExitCode)
import Test.Hspec

import App.Opts
    ( Opts(..)
    , defaultOpts
    , extractConfigArg
    , loadConfig
    , parseOptsFrom
    , parseYamlConfigStr
    )
import Test.Mutaskell.WorkerSpec (findMucheckBin)

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
    it "warns about shared interpreter state in --help" $ do
        binary <- findMucheckBin
        case binary of
            Nothing -> pendingWith "build mutaskell before running CLI tests"
            Just exe -> do
                (ec, out, _) <- readProcessWithExitCode exe ["--help"] ""
                ec `shouldBe` ExitSuccess
                unwords (words out) `shouldContain` "tests must be state-independent"

    it "accepts project exclusions alongside session settings" $ do
        let yaml = "exclude_dirs: [vendor, src/generated]\nreuse_session: true"
        fmap (optExcludeDirs . ($ defaultOpts)) (parseYamlConfigStr yaml)
            `shouldBe` Right ["vendor", "src/generated"]

    describe "parseOptsFrom" $ do
        it "rejects --enable and --disable used together" $ do
            let result = parseOptsFrom defaultOpts
                          ["--enable", "functions", "--disable", "literal-values", "SomeFile.hs"]
            result `shouldBe` Left "Cannot use --enable and --disable together; use one or the other"

        it "accepts --enable alone" $ do
            let result = parseOptsFrom defaultOpts ["--enable", "functions", "SomeFile.hs"]
            case result of
                Right _  -> return ()
                Left err -> expectationFailure $ "Expected Right but got Left: " ++ err

        it "accepts --disable alone" $ do
            let result = parseOptsFrom defaultOpts ["--disable", "literal-values", "SomeFile.hs"]
            case result of
                Right _  -> return ()
                Left err -> expectationFailure $ "Expected Right but got Left: " ++ err

        it "rejects --disable and --enable in any order" $ do
            let result = parseOptsFrom defaultOpts
                          ["--disable", "literal-values", "--enable", "functions", "SomeFile.hs"]
            result `shouldBe` Left "Cannot use --enable and --disable together; use one or the other"

        it "rejects --min-covered-msi without --tix or --coverage, naming both flags" $ do
            let result = parseOptsFrom defaultOpts ["--min-covered-msi", "50", "F.hs"]
            case result of
                Left err -> do
                    err `shouldContain` "--min-covered-msi"
                    err `shouldContain` "--tix"
                Right _ -> expectationFailure "Expected Left but got Right"

        it "accepts --min-covered-msi with --tix" $ do
            let result = parseOptsFrom defaultOpts
                          ["--min-covered-msi", "50", "--tix", "c.tix", "F.hs"]
            fmap optMinCoveredMsi result `shouldBe` Right (Just 50)

        it "accepts --min-covered-msi with --coverage" $ do
            let result = parseOptsFrom defaultOpts
                          ["--min-covered-msi", "50", "--coverage", "F.hs"]
            fmap optMinCoveredMsi result `shouldBe` Right (Just 50)

        it "returns Left for unknown flags" $ do
            let result = parseOptsFrom defaultOpts ["--unknown-flag", "SomeFile.hs"]
            case result of
                Left _  -> return ()
                Right _ -> expectationFailure "Expected Left but got Right"

        it "returns Left when no file argument is given" $ do
            let result = parseOptsFrom defaultOpts []
            case result of
                Left _  -> return ()
                Right _ -> expectationFailure "Expected Left but got Right"

        -- Flag round-trip tests (a): each flag sets the expected Opts field
        it "--dry-run sets optDryRun" $ do
            let result = parseOptsFrom defaultOpts ["--dry-run", "F.hs"]
            fmap optDryRun result `shouldBe` Right True

        it "--noop sets optNoop" $ do
            let result = parseOptsFrom defaultOpts ["--noop", "F.hs"]
            fmap optNoop result `shouldBe` Right True

        it "--fail-on-escaped sets optFailOnEscape" $ do
            let result = parseOptsFrom defaultOpts ["--fail-on-escaped", "F.hs"]
            fmap optFailOnEscape result `shouldBe` Right True

        it "--quiet sets optQuiet" $ do
            let result = parseOptsFrom defaultOpts ["--quiet", "F.hs"]
            fmap optQuiet result `shouldBe` Right True

        it "--verbose sets optVerbose" $ do
            let result = parseOptsFrom defaultOpts ["--verbose", "F.hs"]
            fmap optVerbose result `shouldBe` Right True

        it "--no-diffs sets optNoDiffs" $ do
            let result = parseOptsFrom defaultOpts ["--no-diffs", "F.hs"]
            fmap optNoDiffs result `shouldBe` Right True

        it "--workers sets optWorkers" $ do
            let result = parseOptsFrom defaultOpts ["--workers", "4", "F.hs"]
            fmap optWorkers result `shouldBe` Right 4

        it "--reuse-session sets optReuseSession, default off" $ do
            fmap optReuseSession (parseOptsFrom defaultOpts ["--reuse-session", "F.hs"]) `shouldBe` Right True
            optReuseSession defaultOpts `shouldBe` False
            fmap optReuseSession (parseOptsFrom defaultOpts ["F.hs"]) `shouldBe` Right False

        it "--min-msi sets optMinMsi" $ do
            let result = parseOptsFrom defaultOpts ["--min-msi", "80", "F.hs"]
            fmap optMinMsi result `shouldBe` Right (Just 80)

        it "--timeout sets optTimeout" $ do
            let result = parseOptsFrom defaultOpts ["--timeout", "30", "F.hs"]
            fmap optTimeout result `shouldBe` Right (Just 30)

        it "--logger-json sets optLoggerJson" $ do
            let result = parseOptsFrom defaultOpts ["--logger-json", "out.json", "F.hs"]
            fmap optLoggerJson result `shouldBe` Right (Just "out.json")

        it "--tix sets optTix" $ do
            let result = parseOptsFrom defaultOpts ["--tix", "cov.tix", "F.hs"]
            fmap optTix result `shouldBe` Right "cov.tix"

        -- Orchestrator / project-mode flags
        it "--exec sets optExec" $ do
            let result = parseOptsFrom defaultOpts ["--exec", "F.hs"]
            fmap optExec result `shouldBe` Right True

        it "--build-cmd sets optBuildCmd" $ do
            let result = parseOptsFrom defaultOpts ["--build-cmd", "cabal build all", "F.hs"]
            fmap optBuildCmd result `shouldBe` Right (Just "cabal build all")

        it "--test-cmd sets optTestCmd" $ do
            let result = parseOptsFrom defaultOpts ["--test-cmd", "cabal test all", "F.hs"]
            fmap optTestCmd result `shouldBe` Right (Just "cabal test all")

        it "--max-mutants sets optMaxMutants" $ do
            let result = parseOptsFrom defaultOpts ["--max-mutants", "50", "F.hs"]
            fmap optMaxMutants result `shouldBe` Right (Just 50)

        it "--time-budget sets optTimeBudget" $ do
            let result = parseOptsFrom defaultOpts ["--time-budget", "1800", "F.hs"]
            fmap optTimeBudget result `shouldBe` Right (Just 1800)

        it "--jobs sets optJobs" $ do
            let result = parseOptsFrom defaultOpts ["--jobs", "4", "F.hs"]
            fmap optJobs result `shouldBe` Right 4

        it "--run-mutant-workload sets optRunMutantWorkload" $ do
            let result = parseOptsFrom defaultOpts ["--run-mutant-workload", "wl.json", "F.hs"]
            fmap optRunMutantWorkload result `shouldBe` Right (Just "wl.json")

        it "defaults: optRunMutantWorkload is Nothing" $
            optRunMutantWorkload defaultOpts `shouldBe` Nothing

        it "defaults: optJobs is 1, optExec is False, optMaxMutants is Nothing" $ do
            optJobs defaultOpts `shouldBe` 1
            optExec defaultOpts `shouldBe` False
            optMaxMutants defaultOpts `shouldBe` Nothing

        it "--jobs with non-integer returns Left" $ do
            let result = parseOptsFrom defaultOpts ["--jobs", "lots", "F.hs"]
            case result of
                Left _  -> return ()
                Right _ -> expectationFailure "Expected Left but got Right"

        it "--max-mutants with non-integer returns Left" $ do
            let result = parseOptsFrom defaultOpts ["--max-mutants", "many", "F.hs"]
            case result of
                Left _  -> return ()
                Right _ -> expectationFailure "Expected Left but got Right"

        -- Error cases (b, c): bad arguments
        it "--min-msi with non-integer returns Left" $ do
            let result = parseOptsFrom defaultOpts ["--min-msi", "notanint", "F.hs"]
            case result of
                Left _  -> return ()
                Right _ -> expectationFailure "Expected Left but got Right"

        it "--timeout with non-integer returns Left" $ do
            let result = parseOptsFrom defaultOpts ["--timeout", "abc", "F.hs"]
            case result of
                Left _  -> return ()
                Right _ -> expectationFailure "Expected Left but got Right"

        it "--workers with non-integer returns Left" $ do
            let result = parseOptsFrom defaultOpts ["--workers", "two", "F.hs"]
            case result of
                Left _  -> return ()
                Right _ -> expectationFailure "Expected Left but got Right"

        -- Config loader tests (d): config values applied as defaults; CLI overrides
        it "config file min_msi is applied as default" $ do
            case parseYamlConfigStr "min_msi: 60" of
                Left err -> expectationFailure $ "Parse error: " ++ err
                Right fn -> optMinMsi (fn defaultOpts) `shouldBe` Just 60

        it "CLI --min-msi overrides config file value" $ do
            case parseYamlConfigStr "min_msi: 60" of
                Left err -> expectationFailure $ "Parse error: " ++ err
                Right fn -> do
                    let base = fn defaultOpts
                    case parseOptsFrom base ["--min-msi", "90", "F.hs"] of
                        Right opts -> optMinMsi opts `shouldBe` Just 90
                        Left err'  -> expectationFailure $ "Expected Right but got Left: " ++ err'

        it "config file quiet: true is applied" $ do
            case parseYamlConfigStr "quiet: true" of
                Left err -> expectationFailure $ "Parse error: " ++ err
                Right fn -> optQuiet (fn defaultOpts) `shouldBe` True

        it "config file workers is applied" $ do
            case parseYamlConfigStr "workers: 3" of
                Left err -> expectationFailure $ "Parse error: " ++ err
                Right fn -> optWorkers (fn defaultOpts) `shouldBe` 3

        it "config file reuse_session is applied" $ do
            case parseYamlConfigStr "reuse_session: true" of
                Left err -> expectationFailure $ "Parse error: " ++ err
                Right fn -> optReuseSession (fn defaultOpts) `shouldBe` True

        it "config YAML inline list for disable_mutators is parsed" $ do
            case parseYamlConfigStr "disable_mutators: [functions, literal-values]" of
                Left err -> expectationFailure $ "Parse error: " ++ err
                Right fn -> optDisable (fn defaultOpts) `shouldBe` ["functions", "literal-values"]

        it "config YAML block list for disable_mutators is parsed" $ do
            case parseYamlConfigStr "disable_mutators:\n  - functions\n  - literal-values" of
                Left err -> expectationFailure $ "Parse error: " ++ err
                Right fn -> optDisable (fn defaultOpts) `shouldBe` ["functions", "literal-values"]

        it "config unknown key is rejected with error" $ do
            case parseYamlConfigStr "unknown_key: foo" of
                Left _  -> return ()
                Right _ -> expectationFailure "Expected Left for unknown key"

    describe "--run-mutant-id" $ do
        it "applies --fail-on-escaped to an escaping selected mutant" $ do
            bin <- findMucheckBin
            case bin of
                Nothing -> pendingWith "mucheck binary not built (run cabal build all)"
                Just exe -> do
                    (ec, out, errOut) <- readProcessWithExitCode exe
                        [ "Examples/AssertCheckTest.hs"
                        , "--run-mutant-id", "x3080590130699250735"
                        , "--workers", "1"
                        , "--timeout", "30"
                        , "--fail-on-escaped"
                        ] ""
                    ec `shouldBe` ExitFailure 4
                    (out ++ errOut) `shouldContain` "[ALIVE]"

        it "applies --min-msi to a selected mutant" $ do
            bin <- findMucheckBin
            case bin of
                Nothing -> pendingWith "mucheck binary not built (run cabal build all)"
                Just exe -> do
                    (ec, out, errOut) <- readProcessWithExitCode exe
                        [ "Examples/AssertCheckTest.hs"
                        , "--run-mutant-id", "x3080590130699250735"
                        , "--workers", "1"
                        , "--timeout", "30"
                        , "--min-msi", "100"
                        ] ""
                    ec `shouldBe` ExitFailure 5
                    (out ++ errOut) `shouldContain` "MSI"

        it "reports an unknown selected mutant as a CLI error" $ do
            bin <- findMucheckBin
            case bin of
                Nothing -> pendingWith "mucheck binary not built (run cabal build all)"
                Just exe -> do
                    (ec, _out, errOut) <- readProcessWithExitCode exe
                        [ "Examples/AssertCheckTest.hs"
                        , "--run-mutant-id", "typo-mutant-id"
                        , "--workers", "1"
                        , "--timeout", "30"
                        ] ""
                    ec `shouldBe` ExitFailure 2
                    errOut `shouldContain` "Error: mutant ID 'typo-mutant-id' not found"

    -- A missing source file must be a CLI argument error (exit 2, one-line
    -- message), not an uncaught IOException with a GHC call stack (issue #78).
    describe "missing source file" $ do
        it "plain run exits 2 with a readable error, not an uncaught IOException" $ do
            bin <- findMucheckBin
            case bin of
                Nothing -> pendingWith "mucheck binary not built (run cabal build all)"
                Just exe -> do
                    (ec, out, errOut) <-
                        readProcessWithExitCode exe ["/no/such/MutaskellFile.hs"] ""
                    ec `shouldBe` ExitFailure 2
                    (out ++ errOut) `shouldContain` "file not found"
                    (out ++ errOut) `shouldNotContain` "Uncaught exception"

        it "--dry-run exits 2 with a readable error, not an uncaught IOException" $ do
            bin <- findMucheckBin
            case bin of
                Nothing -> pendingWith "mucheck binary not built (run cabal build all)"
                Just exe -> do
                    (ec, out, errOut) <- readProcessWithExitCode exe
                        ["--dry-run", "/no/such/MutaskellFile.hs"] ""
                    ec `shouldBe` ExitFailure 2
                    (out ++ errOut) `shouldContain` "file not found"
                    (out ++ errOut) `shouldNotContain` "Uncaught exception"

    describe "Char boundary literals" $ do
        it "--dry-run handles boxed and unboxed boundary Char literals" $ do
            bin <- findMucheckBin
            case bin of
                Nothing -> pendingWith "mucheck binary not built (run cabal build all)"
                Just exe -> withSystemTempDirectory "mutaskell-char-boundaries" $ \dir -> do
                    let source = dir ++ "/BoundaryChars.hs"
                        contents = unlines
                            [ "{-# LANGUAGE MagicHash #-}"
                            , "module M where"
                            , "f0 = '\\0'"
                            , "fNul = '\\NUL'"
                            , "fHex = '\\x00'"
                            , "fMax = '\\1114111'"
                            , "f0Prim = '\\0'#"
                            , "fMaxPrim = '\\1114111'#"
                            ]
                    writeFile source contents
                    (ec, out, errOut) <- readProcessWithExitCode exe
                        ["--dry-run", source] ""
                    ec `shouldBe` ExitSuccess
                    out `shouldContain` "literal-values"
                    out `shouldContain` "Total"
                    (out ++ errOut) `shouldNotContain` "Uncaught exception"

    -- Issue #128: a run with --baseline and --update-baseline on the same
    -- file must keep the known escaped mutants in that file.
    describe "--update-baseline" $ do
        it "keeps known baseline IDs when the same file is also the --baseline input" $ do
            bin <- findMucheckBin
            case bin of
                Nothing -> pendingWith "mucheck binary not built (run cabal build all)"
                Just exe -> withSystemTempDirectory "mutaskell-update-baseline" $ \dir -> do
                    let source = dir ++ "/Fixture.hs"
                        baseline = dir ++ "/baseline.txt"
                        runWith extra = readProcessWithExitCode exe
                            ([source, "--workers", "1", "--timeout", "30"] ++ extra) ""
                    writeFile source $ unlines
                        [ "module Fixture where"
                        , "import Test.Mutaskell.TestAdapter.AssertCheck"
                        , "answer :: Int -> Int"
                        , "answer a = a"
                        , "test_answer = assertCheck True"
                        ]
                    (ec1, _, _) <- runWith ["--update-baseline", baseline]
                    ec1 `shouldBe` ExitSuccess
                    seeded <- filter (not . null) . lines <$> readFile baseline
                    seeded `shouldNotBe` []
                    (ec2, _, _) <- runWith
                        ["--baseline", baseline, "--update-baseline", baseline]
                    ec2 `shouldBe` ExitSuccess
                    updated <- filter (not . null) . lines <$> readFile baseline
                    updated `shouldBe` seeded

    describe "extractConfigArg" $ do
        it "extracts config file with space syntax" $ do
            extractConfigArg ["--config", "myconfig.yaml"] `shouldBe` Just "myconfig.yaml"

        it "extracts config file with equals syntax" $ do
            extractConfigArg ["--config=myconfig.yaml"] `shouldBe` Just "myconfig.yaml"

        it "extracts config file with equals syntax among other arguments" $ do
            extractConfigArg ["--dry-run", "--config=myconfig.yaml", "File.hs"] `shouldBe` Just "myconfig.yaml"

        it "extracts config file with space syntax among other arguments" $ do
            extractConfigArg ["--dry-run", "--config", "myconfig.yaml", "File.hs"] `shouldBe` Just "myconfig.yaml"

        it "returns Nothing when no --config flag is given" $ do
            extractConfigArg ["--dry-run", "File.hs"] `shouldBe` Nothing

        it "returns Nothing for empty args" $ do
            extractConfigArg [] `shouldBe` Nothing

        it "returns Nothing when --config has no following argument" $ do
            extractConfigArg ["--config"] `shouldBe` Nothing

        it "extracts empty string when --config=" $ do
            extractConfigArg ["--config="] `shouldBe` Just ""

    describe "--config=FILE syntax" $ do
        it "enforces configuration quality gates when passed as --config=FILE" $ do
            bin <- findMucheckBin
            case bin of
                Nothing -> pendingWith "mucheck binary not built (run cabal build all)"
                Just exe -> withSystemTempDirectory "mutaskell-test" $ \tmpDir -> do
                    let cfgFile = tmpDir ++ "/quality-gate.yaml"
                    writeFile cfgFile "min_covered_msi: 50\n"
                    (ec, out, errOut) <- readProcessWithExitCode exe
                        ["--config=" ++ cfgFile, "Examples/AssertCheckTest.hs", "--dry-run"] ""
                    ec `shouldBe` ExitFailure 2
                    (out ++ errOut) `shouldContain` "--min-covered-msi requires coverage data"

        it "reports config parse error when passed as --config=FILE" $ do
            bin <- findMucheckBin
            case bin of
                Nothing -> pendingWith "mucheck binary not built (run cabal build all)"
                Just exe -> withSystemTempDirectory "mutaskell-test" $ \tmpDir -> do
                    let cfgFile = tmpDir ++ "/invalid.yaml"
                    writeFile cfgFile "unknown_key: true\n"
                    (ec, out, errOut) <- readProcessWithExitCode exe
                        ["--config=" ++ cfgFile, "Examples/AssertCheckTest.hs", "--dry-run"] ""
                    ec `shouldBe` ExitFailure 2
                    (out ++ errOut) `shouldContain` "Unknown config key"

    describe "loadConfig" $ do
        it "returns Left when explicit config file does not exist" $ do
            res <- loadConfig (Just "/nonexistent/config.yaml")
            case res of
                Left err -> err `shouldContain` "Config file not found: /nonexistent/config.yaml"
                Right _  -> expectationFailure "Expected Left, got Right"

        it "returns Right id when default config does not exist" $ do
            res <- loadConfig Nothing
            case res of
                Left err -> expectationFailure $ "Expected Right id, got Left: " ++ err
                Right _  -> return ()

    describe "missing config file" $ do
        it "fails with exit 2 and prints error to stderr with space syntax" $ do
            bin <- findMucheckBin
            case bin of
                Nothing -> pendingWith "mucheck binary not built (run cabal build all)"
                Just exe -> do
                    (ec, _out, errOut) <- readProcessWithExitCode exe
                        ["--config", "/nonexistent/config.yaml", "Examples/AssertCheckTest.hs", "--dry-run"] ""
                    ec `shouldBe` ExitFailure 2
                    errOut `shouldContain` "Config file not found: /nonexistent/config.yaml"

        it "fails with exit 2 and prints error to stderr with equals syntax" $ do
            bin <- findMucheckBin
            case bin of
                Nothing -> pendingWith "mucheck binary not built (run cabal build all)"
                Just exe -> do
                    (ec, _out, errOut) <- readProcessWithExitCode exe
                        ["--config=/nonexistent/config.yaml", "Examples/AssertCheckTest.hs", "--dry-run"] ""
                    ec `shouldBe` ExitFailure 2
                    errOut `shouldContain` "Config file not found: /nonexistent/config.yaml"

        it "succeeds with defaults when no --config is passed and default config does not exist" $ do
            bin <- findMucheckBin
            case bin of
                Nothing -> pendingWith "mucheck binary not built (run cabal build all)"
                Just exe -> do
                    (ec, out, _errOut) <- readProcessWithExitCode exe
                        ["Examples/AssertCheckTest.hs", "--dry-run"] ""
                    ec `shouldBe` ExitSuccess
                    out `shouldContain` "Total"

    describe "project mode git diff options" $ do
        it "dry-run scopes to git-diff-base files in project mode" $ do
            bin <- findMucheckBin
            case bin of
                Nothing -> pendingWith "mucheck binary not built (run cabal build all)"
                Just exe -> withSystemTempDirectory "mutaskell-proj-cli" $ \dir -> do
                    withCurrentDirectory dir $ do
                        callProcess "git" ["init", "-q"]
                        callProcess "git" ["config", "user.email", "test@example.com"]
                        callProcess "git" ["config", "user.name", "test"]
                        writeFile "cabal.project" "packages: .\n"
                        writeFile "A.hs" "module A where\na = 1\n"
                        writeFile "B.hs" "module B where\nb = 2\n"
                        callProcess "git" ["add", "."]
                        callProcess "git" ["commit", "-qm", "base"]
                        writeFile "A.hs" "module A where\na = 10\n"
                        (ec, out, _) <- readProcessWithExitCode exe
                            [".", "--dry-run", "--git-diff-base", "HEAD"] ""
                        ec `shouldBe` ExitSuccess
                        out `shouldContain` "Discovered 1 source file(s)."
                        out `shouldContain` "A.hs"
                        out `shouldNotContain` "B.hs"

        it "dry-run on clean working tree discovers 0 files" $ do
            bin <- findMucheckBin
            case bin of
                Nothing -> pendingWith "mucheck binary not built (run cabal build all)"
                Just exe -> withSystemTempDirectory "mutaskell-proj-cli" $ \dir -> do
                    withCurrentDirectory dir $ do
                        callProcess "git" ["init", "-q"]
                        callProcess "git" ["config", "user.email", "test@example.com"]
                        callProcess "git" ["config", "user.name", "test"]
                        writeFile "cabal.project" "packages: .\n"
                        writeFile "A.hs" "module A where\na = 1\n"
                        callProcess "git" ["add", "."]
                        callProcess "git" ["commit", "-qm", "base"]
                        (ec, out, _) <- readProcessWithExitCode exe
                            [".", "--dry-run", "--git-diff-base", "HEAD"] ""
                        ec `shouldBe` ExitSuccess
                        out `shouldContain` "Discovered 0 source file(s)."
                        out `shouldContain` "Total generated mutants (sampled per file): 0"

    describe "git diff base failure" $ do
        let failsOnBadRef args = do
                bin <- findMucheckBin
                case bin of
                    Nothing -> pendingWith "mucheck binary not built (run cabal build all)"
                    Just exe -> do
                        (ec, out, errOut) <- readProcessWithExitCode exe args ""
                        ec `shouldBe` ExitFailure 2
                        errOut `shouldContain` "Error: git diff failed for base ref 'non-existent-ref'"
                        out `shouldNotContain` "Mutation score"

        it "exits 2 in single-file mode when the base ref does not resolve" $
            failsOnBadRef
                [ "Examples/AssertCheckTest.hs", "--git-diff-base", "non-existent-ref"
                , "--max-mutants", "1", "--workers", "1", "--timeout", "30" ]

        it "exits 2 in single-file mode with --git-diff-lines when the base ref does not resolve" $
            failsOnBadRef
                [ "Examples/AssertCheckTest.hs", "--git-diff-base", "non-existent-ref"
                , "--git-diff-lines", "--max-mutants", "1", "--workers", "1", "--timeout", "30" ]

        it "exits 2 in project mode when the base ref does not resolve" $ do
            bin <- findMucheckBin
            case bin of
                Nothing -> pendingWith "mucheck binary not built (run cabal build all)"
                Just exe -> withSystemTempDirectory "mutaskell-proj-cli" $ \dir ->
                    withCurrentDirectory dir $ do
                        callProcess "git" ["init", "-q"]
                        callProcess "git" ["config", "user.email", "test@example.com"]
                        callProcess "git" ["config", "user.name", "test"]
                        writeFile "cabal.project" "packages: .\n"
                        writeFile "A.hs" "module A where\na = 1\n"
                        callProcess "git" ["add", "."]
                        callProcess "git" ["commit", "-qm", "base"]
                        (ec, out, errOut) <- readProcessWithExitCode exe
                            [".", "--dry-run", "--git-diff-base", "non-existent-ref"] ""
                        ec `shouldBe` ExitFailure 2
                        errOut `shouldContain` "Error: git diff failed for base ref 'non-existent-ref'"
                        out `shouldNotContain` "Discovered"

    describe "baseline and noop log file cleanup" $ do
        it "--timeout-coefficient does not leave .mucheck-baseline-timing.log in working directory" $ do
            bin <- findMucheckBin
            case bin of
                Nothing -> pendingWith "mucheck binary not built (run cabal build all)"
                Just exe -> do
                    let timingLog = ".mucheck-baseline-timing.log"
                    removePathForcibly timingLog
                    (ec, _, _) <- readProcessWithExitCode exe
                        [ "Examples/AssertCheckTest.hs"
                        , "--timeout-coefficient", "2.0"
                        , "--max-mutants", "1"
                        , "--workers", "1"
                        , "--timeout", "30"
                        ] ""
                    timingExists <- doesFileExist timingLog
                    removePathForcibly timingLog
                    ec `shouldBe` ExitSuccess
                    timingExists `shouldBe` False

        it "--noop does not leave .mucheck-noop.log in working directory" $ do
            bin <- findMucheckBin
            case bin of
                Nothing -> pendingWith "mucheck binary not built (run cabal build all)"
                Just exe -> do
                    let noopLog = ".mucheck-noop.log"
                    removePathForcibly noopLog
                    (ec, _, _) <- readProcessWithExitCode exe
                        [ "Examples/AssertCheckTest.hs"
                        , "--noop"
                        , "--max-mutants", "1"
                        , "--workers", "1"
                        , "--timeout", "30"
                        ] ""
                    noopExists <- doesFileExist noopLog
                    removePathForcibly noopLog
                    ec `shouldBe` ExitSuccess
                    noopExists `shouldBe` False




