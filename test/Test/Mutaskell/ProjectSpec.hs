-- | End-to-end tests for project mode, run against a synthetic project with
-- cheap build/test commands so no real toolchain is involved:
--
--   * build command @true@ — every mutant compiles
--   * test command greps a sentinel line in @M1.hs@ — green on the original
--     source (the baseline must pass), red once @M1.hs@ is mutated.  Mutants of
--     the other files leave the sentinel alone, so some survive.
--
-- The seam is 'runProject' observed through its run-state files
-- (@--result-out@ counts, the survivor report, and the progress log), so these
-- tests pin the aggregate behaviour that must not move when summary state is
-- restructured.
module Test.Mutaskell.ProjectSpec where

import Control.Concurrent (threadDelay)
import Control.Exception (finally, onException, try)
import Control.Monad (forM_, when)
import Data.List (isInfixOf, sort, stripPrefix)
import System.Directory
    ( createDirectoryIfMissing
    , doesDirectoryExist
    , doesFileExist
    , getCurrentDirectory
    , listDirectory
    , setCurrentDirectory
    , withCurrentDirectory
    )
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>), takeDirectory)
import System.IO (readFile')
import System.IO.Error (isDoesNotExistError)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Signals (nullSignal, sigKILL, signalProcess)
import System.Posix.Types (ProcessID)
import System.Process (callProcess, env, getProcessExitCode, proc, readProcessWithExitCode,
                       terminateProcess, withCreateProcess)
import System.Timeout (timeout)
import Test.Hspec

import qualified App.Orchestrator as Orchestrator
import App.Orchestrator (stateDir)
import App.Opts (Opts (..), defaultOpts, parseOpts)
import qualified App.Project as Project
import App.Project
    ( DiscoveryStats (..)
    , discoverSourcesWithStats
    , distribute
    , filterDiff
    , findProjectRoot
    , restrictToShard
    , runProject
    , runProjectDryRun
    )
import Test.Mutaskell.Tix (tixReadCount)
import Test.Mutaskell.Utils.Print (catchOutputStr)
import Test.Mutaskell.WorkerSpec (findMucheckBin)

-- | A small module with constructs every mutator family can hit.
sampleModule :: String -> String
sampleModule name = unlines
    [ "module " ++ name ++ " where"
    , ""
    , "f :: Int -> Int"
    , "f x = x + 1"
    , ""
    , "g :: Int -> Int"
    , "g x = x * 2"
    , ""
    , "h :: Int -> Bool"
    , "h x = x > 0"
    ]

-- | 'sampleModule' with a suppress-all annotation on every mutation site.
fullyAnnotatedModule :: String -> String
fullyAnnotatedModule name = unlines
    [ "module " ++ name ++ " where"
    , ""
    , "f :: Int -> Int"
    , "-- mucheck: disable-next-line"
    , "f x = x + 1"
    , ""
    , "g :: Int -> Int"
    , "-- mucheck: disable-next-line"
    , "g x = x * 2"
    , ""
    , "h :: Int -> Bool"
    , "-- mucheck: disable-next-line"
    , "h x = x > 0"
    ]

-- | 'sampleModule' with a mutator-specific annotation on every mutation site.
literalAnnotatedModule :: String -> String
literalAnnotatedModule name = unlines
    [ "module " ++ name ++ " where"
    , ""
    , "f :: Int -> Int"
    , "-- mucheck: disable-next-line literal-values"
    , "f x = x + 1"
    , ""
    , "g :: Int -> Int"
    , "-- mucheck: disable-next-line literal-values"
    , "g x = x * 2"
    , ""
    , "h :: Int -> Bool"
    , "-- mucheck: disable-next-line literal-values"
    , "h x = x > 0"
    ]

-- | 'sampleModule' with a wildcard annotation on every mutation site.
wildcardAnnotatedModule :: String -> String
wildcardAnnotatedModule name = unlines
    [ "module " ++ name ++ " where"
    , ""
    , "f :: Int -> Int"
    , "-- mucheck: disable-next-line *"
    , "f x = x + 1"
    , ""
    , "g :: Int -> Int"
    , "-- mucheck: disable-next-line *"
    , "g x = x * 2"
    , ""
    , "h :: Int -> Bool"
    , "-- mucheck: disable-next-line *"
    , "h x = x > 0"
    ]

-- | 'sampleModule' with an ignore-line marker on every mutation site.
ignoredLineModule :: String -> String
ignoredLineModule name = unlines
    [ "module " ++ name ++ " where"
    , ""
    , "f :: Int -> Int"
    , "f x = x + 1  -- IGNORE"
    , ""
    , "g :: Int -> Int"
    , "g x = x * 2  -- IGNORE"
    , ""
    , "h :: Int -> Bool"
    , "h x = x > 0  -- IGNORE"
    ]

-- | Write @n@ independent source files into @root@.
makeProject :: FilePath -> Int -> IO ()
makeProject root n = do
    writeFile (root </> "cabal.project") "packages: .\n"
    forM_ [1 .. n] $ \i ->
        writeFile (root </> ("M" ++ show i ++ ".hs")) (sampleModule ("M" ++ show i))

-- | Project-mode options driving the synthetic project.  The test command is
-- green exactly while @M1.hs@ still holds its original @x + 1@ line.
projectOpts :: FilePath -> FilePath -> Opts
projectOpts root resultOut = defaultOpts
    { optFile      = root
    , optBuildCmd  = Just "true"
    , optTestCmd   = Just "grep -q 'x + 1' M1.hs"
    , optResultOut = Just resultOut
    }

-- | Test command that checks the separator, argument boundaries, and quoting.
testArgsCheckCmd :: String
testArgsCheckCmd =
    "sh -c 'test \"$#\" -eq 4 && test \"$1\" = -- "
        ++ "&& test \"$2\" = \"space value\" && test \"$3\" = marker "
        ++ "&& test \"$4\" = \"O'\\''Brien\"' _"

-- | A cabal file whose package dir (@. @) overlaps the declared library and
-- executable source dirs — the layout mutaskell's own repo has.
writeCabalProject :: FilePath -> IO ()
writeCabalProject root =
    writeFile (root </> "overlap.cabal") $ unlines
        [ "cabal-version: 2.4"
        , "name: overlap"
        , "version: 0.1"
        , ""
        , "library"
        , "    hs-source-dirs: src"
        , "    exposed-modules: A"
        , ""
        , "executable oexe"
        , "    hs-source-dirs: app"
        , "    main-is: Main.hs"
        , ""
        , "test-suite otest"
        , "    type: exitcode-stdio-1.0"
        , "    hs-source-dirs: test"
        , "    main-is: Spec.hs"
        ]

-- | Write @path -> body@ files under @root@, creating parent directories.
writeFiles :: FilePath -> [(FilePath, String)] -> IO ()
writeFiles root files = forM_ files $ \(p, body) -> do
    createDirectoryIfMissing True (root </> takeDirectory p)
    writeFile (root </> p) body

-- | Run project mode and restore the process working directory afterwards
-- (project mode chdirs into the target project).
runProjectRestoring :: Opts -> IO ()
runProjectRestoring opts = do
    old <- getCurrentDirectory
    runProject opts `finally` setCurrentDirectory old

-- | Run project dry-run and restore the process working directory afterwards.
runProjectDryRunRestoring :: Opts -> IO ()
runProjectDryRunRestoring opts = do
    old <- getCurrentDirectory
    runProjectDryRun opts `finally` setCurrentDirectory old

-- | Read the @killed alive skipped total@ line written for the parent.
readCounts :: FilePath -> IO (Int, Int, Int, Int)
readCounts p = do
    s <- readFile p
    return $ case map read (words s) of
        [k, a, sk, t] -> (k, a, sk, t)
        _             -> error ("bad result line: " ++ s)

data CancelAt = BaselineBuild | MutantTest | ShardBuild deriving Eq

checkCancellation :: CancelAt -> Expectation
checkCancellation phase = withSystemTempDirectory "mutaskell-cancel" $ \tmp -> do
    let root = tmp </> "project"
        marker = tmp </> "ready"
        duringTest = phase == MutantTest
        jobs = if phase == ShardBuild then "2" else "1"
        block = "sleep 20 & child=$!; echo $$ $child > \"$READY.tmp\"; "
             ++ "pwd >> \"$READY.tmp\"; mv \"$READY.tmp\" \"$READY\"; wait"
        testCmd = "if ! cmp -s M1.hs original; then " ++ block ++ "; fi"
        args = [root, "--workers", "1", "--jobs", jobs, "--timeout", "30",
                "--time-budget", "1800", "--max-mutants", "1",
                "--build-cmd", if duringTest then "true" else block,
                "--test-cmd", if duringTest then testCmd else "true"]
            ++ if duringTest then ["--only-files", tmp </> "files"] else []
        await check = do
            ready <- check
            if ready then pure () else threadDelay 20000 >> await check
        gone pid = do
            result <- try (signalProcess nullSignal pid) :: IO (Either IOError ())
            pure (either isDoesNotExistError (const False) result)
        stop pid = do
            _ <- try (signalProcess sigKILL pid) :: IO (Either IOError ())
            pure ()
    createDirectoryIfMissing True root
    makeProject root 1
    writeFile (root </> "original") (sampleModule "M1")
    writeFile (tmp </> "files") "M1.hs\n"
    environment <- getEnvironment
    binary <- findMucheckBin
    case binary of
        Nothing -> pendingWith "build mutaskell before running CLI tests"
        Just exe -> withCreateProcess (proc exe args) { env = Just (("READY", marker) : environment) } $
            \_ _ _ ph -> do
                timeout 10000000 (await (doesFileExist marker)) `shouldReturn` Just ()
                [ids, cwd] <- lines <$> readFile' marker
                let pids = map read (words ids) :: [ProcessID]
                flip onException (mapM_ stop pids) $ do
                    terminateProcess ph
                    timeout 5000000 (await ((/= Nothing) <$> getProcessExitCode ph))
                        `shouldReturn` Just ()
                    getProcessExitCode ph `shouldReturn` Just (ExitFailure 143)
                    timeout 2000000 (mapM_ (await . gone) pids) `shouldReturn` Just ()
                    readFile' (root </> "M1.hs") `shouldReturn` sampleModule "M1"
                    doesFileExist (root </> stateDir </> "progress") `shouldReturn` False
                    when (phase == ShardBuild) $
                        doesDirectoryExist (takeDirectory cwd) `shouldReturn` False

checkDeadline :: String -> Maybe String -> ExitCode -> (String -> Expectation) -> Expectation
checkDeadline cmd auditOutcome expected check = withSystemTempDirectory "mutaskell-audit" $ \root -> do
    makeProject root 1
    writeFile (root </> "original") (sampleModule "M1")
    writeFile (root </> "files") "M1.hs\n"
    binary <- findMucheckBin
    case binary of
        Nothing -> pendingWith "build mutaskell before running CLI tests"
        Just exe -> withCurrentDirectory root $ do
            let args = maybe [] (const ["--audit"]) auditOutcome ++
                    [ ".", "--only-files", "files", "--result-out", "counts"
                    , "--workers", "1", "--jobs", "1", "--timeout", "1"
                    , "--time-budget", "1800", "--max-mutants", "1", "--build-cmd", "true"
                    , "--test-cmd", "if cmp -s M1.hs original; then echo control >> runs; fi; " ++ cmd
                    ]
            (ec, out, err) <- readProcessWithExitCode exe args ""
            ec `shouldBe` expected
            case auditOutcome of
                Nothing -> out `shouldContain` "Baseline OK."
                Just outcome -> do
                    let prefix = "Audit baseline: " ++ outcome ++ " limit=1s elapsed="
                    case [t | line <- lines err, Just t <- [stripPrefix prefix line]] of
                        [t] | [(seconds, "s")] <- reads t ->
                            (seconds :: Double) `shouldSatisfy` (>= if outcome == "TimedOut" then 1 else 0)
                        _ -> expectationFailure err
            readFile' "runs" `shouldReturn` "control\n"
            readFile' "M1.hs" `shouldReturn` sampleModule "M1"
            when (expected /= ExitSuccess) $ do
                out `shouldNotContain` "Project mutation summary"
                doesFileExist "counts" `shouldReturn` False
                doesFileExist (stateDir </> "progress") `shouldReturn` False
            check err

checkAudit :: String -> String -> ExitCode -> (String -> Expectation) -> Expectation
checkAudit cmd outcome = checkDeadline cmd (Just outcome)

spec :: Spec
spec = describe "runProject (serial)" $ do
    describe "audit" $ do
        it "accepts the largest representable deadline only for the project root" $ do
            let limit = (maxBound :: Int) `div` 1000000
                audit target seconds = parseOpts [target, "--audit", "--timeout", show seconds]
            fmap optTimeout (audit "." limit) `shouldBe` Right (Just limit)
            audit "." (limit + 1) `shouldSatisfy` either (isInfixOf "--timeout") (const False)
            audit "src" limit `shouldSatisfy` either (isInfixOf "project scoring") (const False)

        it "rejects a slow unchanged suite before evaluating mutants" $
            checkAudit "sleep 2" "TimedOut" (ExitFailure 3) $ \err ->
                err `shouldNotContain` "FILE M1.hs"
        it "reports a failing control separately from a timeout" $
            checkAudit "exit 124" "Exited (ExitFailure 124)" (ExitFailure 3) $ \err ->
                err `shouldNotContain` "TimedOut"
        it "scores a fast passing suite" $
            checkAudit "true" "Exited ExitSuccess" ExitSuccess $ \_ -> do
                (_, alive, _, _) <- readCounts "counts"
                alive `shouldSatisfy` (> 0)
        it "counts a test failure on changed source as a kill" $
            checkAudit "cmp -s M1.hs original" "Exited ExitSuccess" ExitSuccess $ \err -> do
                err `shouldContain` "[1/1] M1.hs  "
                err `shouldContain` "Killed"
                err `shouldNotContain` "TimedOut"
                (killed, _, _, _) <- readCounts "counts"
                killed `shouldSatisfy` (> 0)
        it "identifies the timed-out mutant and leaves the file pending" $
            checkAudit "cmp -s M1.hs original || sleep 2" "Exited ExitSuccess" (ExitFailure 3) $ \err -> do
                err `shouldContain` "Audit mutant: M1.hs #1 TimedOut"
                err `shouldNotContain` "Killed"
        it "rejects unsupported modes and missing or invalid deadlines" $
            forM_ [[], ["--timeout", "0"], ["--timeout", "-1"],
                   ["--timeout", "1", "--jobs", "2"], ["--timeout", "1", "--workers", "2"],
                   ["--timeout", "1", "--exec"], ["--timeout", "1", "--dry-run"]] $ \args ->
                case parseOpts ("." : "--audit" : args) of
                    Left msg -> msg `shouldContain` "--audit requires"
                    Right _ -> expectationFailure ("accepted " ++ show args)

    describe "project cancellation" $ do
        it "stops the baseline build and its descendants on SIGTERM" $
            checkCancellation BaselineBuild
        it "restores the mutant and leaves it pending on SIGTERM" $
            checkCancellation MutantTest
        it "stops the single active shard and removes its checkout on SIGTERM" $
            checkCancellation ShardBuild
    it "finds first changed lines and terminates when sources have no line diff" $ do
        let check firstDiff a b expected =
                firstDiff a b `shouldBe` expected
        forM_ [Orchestrator.firstDiff, Project.firstDiff] $ \firstDiff -> do
            check firstDiff "" "" Nothing
            check firstDiff "same\nlines" "same\nlines" Nothing
            check firstDiff "old\nvalue" "new\nvalue"
                (Just (1, "old", "new"))
            check firstDiff "first\nold\nlast" "first\nnew\nlast"
                (Just (2, "old", "new"))
            check firstDiff "only line" "only line\nadded"
                (Just (2, "", "added"))
            check firstDiff "first line\nremoved" "first line"
                (Just (2, "removed", ""))

    it "evaluates every pending file and reports kill and escape counts" $
        withSystemTempDirectory "mutaskell-proj" $ \root -> do
            makeProject root 3
            let resF = root </> "result.txt"
            runProjectRestoring (projectOpts root resF)
            (killed, alive, skipped, total) <- readCounts resF
            total `shouldSatisfy` (> 0)
            killed `shouldSatisfy` (> 0)   -- M1 mutants that touch the sentinel
            alive `shouldSatisfy` (> 0)    -- M2/M3 mutants, and untouched sentinels
            skipped `shouldBe` 0           -- the build command cannot fail
            killed + alive + skipped `shouldBe` total

    it "does not apply the per-mutant timeout to the baseline test command" $
        checkDeadline "sleep 2" Nothing ExitSuccess $ \_ -> do
            (killed, _, _, _) <- readCounts "counts"
            killed `shouldSatisfy` (> 0)

    it "passes test arguments to the project test command" $
        withSystemTempDirectory "mutaskell-proj" $ \root -> do
            makeProject root 1
            let opts = (projectOpts root (root </> "result.txt"))
                    { optTestCmd = Just testArgsCheckCmd
                    , optTestArgs = ["space value", "marker", "O'Brien"]
                    , optMaxMutants = Just 1
                    , optTimeout = Just 30
                    , optWorkers = 1
                    , optJobs = 1
                    , optTimeBudget = Just 1800
                    }
            (result, _) <- catchOutputStr
                (try (runProjectRestoring opts) :: IO (Either ExitCode ()))
            result `shouldBe` Right ()

    it "runs the project worker with local Cabal settings but without Git or build state" $
        withSystemTempDirectory "mutaskell-proj" $ \root -> do
            makeProject root 1
            writeFile (root </> "cabal.project.local") "tests: True\n"
            forM_ [".git", "dist-newstyle", ".stack-work", ".mutants"] $ \dir ->
                createDirectoryIfMissing True (root </> dir)
            bin <- findMucheckBin
            case bin of
                Nothing -> pendingWith "mutaskell binary not built (run cabal build all)"
                Just exe -> do
                    let args =
                            [ root
                            , "--build-cmd", "grep -q 'tests: True' cabal.project.local && "
                                ++ "test ! -e .git && test ! -e dist-newstyle && "
                                ++ "test ! -e .stack-work && test ! -e .mutants"
                            , "--test-cmd", testArgsCheckCmd
                            , "--test-args", "space value"
                            , "--test-args", "marker"
                            , "--test-args", "O'Brien"
                            , "--max-mutants", "1"
                            , "--workers", "1"
                            , "--jobs", "2"
                            , "--timeout", "30"
                            , "--time-budget", "1800"
                            ]
                    (ec, out, errOut) <- readProcessWithExitCode exe args ""
                    ec `shouldBe` ExitSuccess
                    out `shouldContain` "parallel: 1 job(s)"
                    out `shouldContain` "Baseline OK."
                    (out ++ errOut) `shouldNotContain` "worker(s) failed"

    it "counts a mutant-only timeout as a kill in ordinary --exec mode" $
        withSystemTempDirectory "mutaskell-exec" $ \root -> do
            makeProject root 1
            writeFile (root </> "original") (sampleModule "M1")
            binary <- findMucheckBin
            case binary of
                Nothing -> pendingWith "build mutaskell before running CLI tests"
                Just exe -> withCurrentDirectory root $ do
                    (ec, _, err) <- readProcessWithExitCode exe
                        [ "M1.hs", "--exec", "--workers", "1", "--timeout", "1"
                        , "--max-mutants", "1", "--build-cmd", "true"
                        , "--test-cmd", "cmp -s M1.hs original || sleep 2" ] ""
                    ec `shouldBe` ExitSuccess
                    err `shouldContain` "Killed"
                    readFile' "M1.hs" `shouldReturn` sampleModule "M1"

    it "passes test arguments to the orchestrator test command" $
        withSystemTempDirectory "mutaskell-orch" $ \root -> do
            let file = root </> "M1.hs"
                opts = defaultOpts
                    { optFile = file
                    , optBuildCmd = Just "true"
                    , optTestCmd = Just testArgsCheckCmd
                    , optTestArgs = ["space value", "marker", "O'Brien"]
                    , optMaxMutants = Just 1
                    , optTimeout = Just 30
                    , optWorkers = 1
                    }
            writeFile file (sampleModule "M1")
            (result, _) <- catchOutputStr $ withCurrentDirectory root
                (try (Orchestrator.runOrchestrator opts) :: IO (Either ExitCode ()))
            result `shouldBe` Right ()

    it "reads project coverage once across multiple source files" $
        withSystemTempDirectory "mutaskell-proj" $ \root -> do
            makeProject root 3
            writeFile (root </> "coverage.tix") "Tix []"
            before <- tixReadCount
            runProjectRestoring $ (projectOpts root (root </> "result.txt"))
                { optTix = "coverage.tix" }
            after <- tixReadCount
            after - before `shouldBe` 1

    it "clears progress on a completed run" $
        withSystemTempDirectory "mutaskell-proj" $ \root -> do
            makeProject root 3
            let resF = root </> "result.txt"
            runProjectRestoring (projectOpts root resF)
            exists <- doesFileExist (root </> stateDir </> "progress")
            exists `shouldBe` False

    it "produces identical mutant counts and gate evaluations on a second run in an unchanged tree" $
        withSystemTempDirectory "mutaskell-proj" $ \root -> do
            makeProject root 3
            let resF1 = root </> "result1.txt"
                resF2 = root </> "result2.txt"
                opts1 = (projectOpts root resF1) { optMinMsi = Just 10 }
                opts2 = (projectOpts root resF2) { optMinMsi = Just 10 }
            res1 <- try (runProjectRestoring opts1) :: IO (Either ExitCode ())
            res1 `shouldBe` Right ()
            counts1 <- readCounts resF1
            res2 <- try (runProjectRestoring opts2) :: IO (Either ExitCode ())
            res2 `shouldBe` Right ()
            counts2 <- readCounts resF2
            counts2 `shouldBe` counts1

    it "preserves progress on an interrupted run and skips completed files on resume" $
        withSystemTempDirectory "mutaskell-proj" $ \root -> do
            makeProject root 3
            let resF1 = root </> "result1.txt"
                resF2 = root </> "result2.txt"
                opts1 = (projectOpts root resF1) { optMaxMutants = Just 1 }
                opts2 = projectOpts root resF2
            runProjectRestoring opts1
            (_, _, _, total1) <- readCounts resF1
            total1 `shouldBe` 1
            done1 <- lines <$> strictRead (root </> stateDir </> "progress")
            length done1 `shouldBe` 1

            -- Second run resumes and evaluates remaining files
            runProjectRestoring opts2
            (_, _, _, total2) <- readCounts resF2
            total2 `shouldSatisfy` (> 0)
            -- Once all files are complete, progress is cleared
            exists <- doesFileExist (root </> stateDir </> "progress")
            exists `shouldBe` False

    it "prints nothing to do without emitting a summary when all discovered files are already done" $
        withSystemTempDirectory "mutaskell-proj" $ \root -> do
            makeProject root 3
            createDirectoryIfMissing True (root </> stateDir)
            writeFile (root </> stateDir </> "progress") "M1.hs\nM2.hs\nM3.hs\n"
            writeFile (root </> stateDir </> "survivors.txt") "stale survivor\n"
            let resF = root </> "result.txt"
                opts = (projectOpts root resF) { optMinMsi = Just 50 }
            (_, out) <- catchOutputStr (runProjectRestoring opts)
            out `shouldSatisfy` ("All 3 discovered file(s) already done (per .mutaskell/progress). Nothing to do." `isInfixOf`)
            out `shouldNotSatisfy` ("==== Project mutation summary ====" `isInfixOf`)
            -- The early exit still starts from an empty report.
            survivors <- strictRead (root </> stateDir </> "survivors.txt")
            survivors `shouldBe` ""

    it "reports surviving mutants and fails under --fail-on-escaped" $
        withSystemTempDirectory "mutaskell-proj" $ \root -> do
            makeProject root 2
            let resF = root </> "result.txt"
                opts = (projectOpts root resF) { optFailOnEscape = True }
            ec <- try (runProjectRestoring opts)
            ec `shouldBe` Left (ExitFailure 4)
            (killed, alive, skipped, total) <- readCounts resF
            alive `shouldSatisfy` (> 0)
            killed + alive + skipped `shouldBe` total
            survivors <- strictRead (root </> stateDir </> "survivors.txt")
            survivors `shouldSatisfy`
                containsAll ["    - ", "    + "]
            -- A second identical run rewrites the report instead of appending.
            ec2 <- try (runProjectRestoring opts)
            ec2 `shouldBe` Left (ExitFailure 4)
            survivors2 <- strictRead (root </> stateDir </> "survivors.txt")
            sort (lines survivors2) `shouldBe` sort (lines survivors)

    it "mutates only files under a scope subdirectory while running commands from project root" $
        withSystemTempDirectory "mutaskell-proj" $ \root -> do
            writeFile (root </> "cabal.project") "packages: .\n"
            let srcDir = root </> "src"
                otherDir = root </> "other"
            createDirectoryIfMissing True srcDir
            createDirectoryIfMissing True otherDir
            writeFile (srcDir </> "M1.hs") (sampleModule "M1")
            writeFile (otherDir </> "M2.hs") (sampleModule "M2")
            let resF = root </> "result.txt"
                opts = (projectOpts root resF)
                    { optFile = srcDir
                    , optTestCmd = Just "grep -q 'x + 1' src/M1.hs"
                    }
            (_, out) <- catchOutputStr (runProjectRestoring opts)
            out `shouldSatisfy` (("Project mode on " ++ srcDir) `isInfixOf`)
            out `shouldSatisfy` (("root:  " ++ root) `isInfixOf`)
            (killed, alive, skipped, total) <- readCounts resF
            total `shouldSatisfy` (> 0)
            -- Only M1.hs mutants evaluated (11 mutants), not M2.hs
            total `shouldBe` 11

    it "mutates only files changed relative to --git-diff-base" $
        withSystemTempDirectory "mutaskell-proj" $ \root -> do
            makeProject root 2
            withCurrentDirectory root $ do
                callProcess "git" ["init", "-q"]
                callProcess "git" ["config", "user.email", "test@example.com"]
                callProcess "git" ["config", "user.name", "test"]
                callProcess "git" ["add", "."]
                callProcess "git" ["commit", "-qm", "base"]
                writeFile "M1.hs" (sampleModule "M1" ++ "\n-- modified\n")
            let resF = root </> "result.txt"
                opts = (projectOpts root resF)
                    { optGitDiffBase = Just "HEAD"
                    }
            runProjectRestoring opts
            (_, _, _, total) <- readCounts resF
            total `shouldBe` 11

    it "only counts mutants for files modified relative to --git-diff-base in dry-run" $
        withSystemTempDirectory "mutaskell-proj" $ \root -> do
            makeProject root 2
            withCurrentDirectory root $ do
                callProcess "git" ["init", "-q"]
                callProcess "git" ["config", "user.email", "test@example.com"]
                callProcess "git" ["config", "user.name", "test"]
                callProcess "git" ["add", "."]
                callProcess "git" ["commit", "-qm", "base"]
                writeFile "M1.hs" (sampleModule "M1" ++ "\n-- modified\n")
            let opts = defaultOpts
                    { optFile = root
                    , optDryRun = True
                    , optGitDiffBase = Just "HEAD"
                    }
            (_, out) <- catchOutputStr (runProjectDryRunRestoring opts)
            out `shouldSatisfy` ("Discovered 1 source file(s)." `isInfixOf`)
            out `shouldSatisfy` ("Total generated mutants (sampled per file): 11" `isInfixOf`)

    it "discovers 0 files and exits cleanly on clean working tree relative to --git-diff-base" $
        withSystemTempDirectory "mutaskell-proj" $ \root -> do
            makeProject root 2
            withCurrentDirectory root $ do
                callProcess "git" ["init", "-q"]
                callProcess "git" ["config", "user.email", "test@example.com"]
                callProcess "git" ["config", "user.name", "test"]
                callProcess "git" ["add", "."]
                callProcess "git" ["commit", "-qm", "base"]
            let resF = root </> "result.txt"
                opts = (projectOpts root resF)
                    { optGitDiffBase = Just "HEAD"
                    }
            (ec, _) <- catchOutputStr (try (runProjectRestoring opts) :: IO (Either ExitCode ()))
            case ec of
                Left ExitSuccess -> return ()
                Right ()         -> return ()
                Left other       -> expectationFailure ("expected ExitSuccess, got " ++ show other)
            (killed, alive, skipped, total) <- readCounts resF
            (killed, alive, skipped, total) `shouldBe` (0, 0, 0, 0)

    it "finds mutants on changed lines in both project dry-run and evaluation" $
        withSystemTempDirectory "mutaskell-proj" $ \root -> do
            makeProject root 2
            withCurrentDirectory root $ do
                callProcess "git" ["init", "-q"]
                callProcess "git" ["config", "user.email", "test@example.com"]
                callProcess "git" ["config", "user.name", "test"]
                callProcess "git" ["add", "."]
                callProcess "git" ["commit", "-qm", "base"]
                -- Modify only line 4 of M1.hs (f x = x + 10 instead of x + 1)
                writeFile "M1.hs" $ unlines
                    [ "module M1 where"
                    , ""
                    , "f :: Int -> Int"
                    , "f x = x + 10"
                    , ""
                    , "g :: Int -> Int"
                    , "g x = x * 2"
                    , ""
                    , "h :: Int -> Bool"
                    , "h x = x > 0"
                    ]
            let resF = root </> "result.txt"
                opts = (projectOpts root resF)
                    { optGitDiffBase  = Just "HEAD"
                    , optGitDiffLines = True
                    , optTestCmd      = Just "true"
                    }
            (_, dryRunOut) <- catchOutputStr (runProjectDryRunRestoring opts)
            dryRunTotal dryRunOut `shouldSatisfy` (> 0)
            runProjectRestoring opts
            (_, _, _, total) <- readCounts resF
            total `shouldSatisfy` (> 0)

    it "suppresses mutants on lines preceded by disable-next-line in dry-run" $
        withSystemTempDirectory "mutaskell-proj" $ \root -> do
            writeFile (root </> "cabal.project") "packages: .\n"
            writeFile (root </> "M1.hs") (fullyAnnotatedModule "M1")
            let opts = defaultOpts { optFile = root, optDryRun = True }
            (_, out) <- catchOutputStr (runProjectDryRunRestoring opts)
            dryRunTotal out `shouldBe` 0

    it "suppresses only the named mutator for disable-next-line literal-values in dry-run" $
        withSystemTempDirectory "mutaskell-proj" $ \root -> do
            writeFile (root </> "cabal.project") "packages: .\n"
            writeFile (root </> "M1.hs") (sampleModule "M1")
            let opts = defaultOpts { optFile = root, optDryRun = True }
            (_, baselineOut) <- catchOutputStr (runProjectDryRunRestoring opts)
            writeFile (root </> "M1.hs") (literalAnnotatedModule "M1")
            (_, annotatedOut) <- catchOutputStr (runProjectDryRunRestoring opts)
            let baseline = dryRunTotal baselineOut
                annotated = dryRunTotal annotatedOut
            baseline `shouldSatisfy` (> 0)
            annotated `shouldSatisfy` (> 0)
            annotated `shouldSatisfy` (< baseline)

    it "suppresses every mutator for disable-next-line * in dry-run" $
        withSystemTempDirectory "mutaskell-proj" $ \root -> do
            writeFile (root </> "cabal.project") "packages: .\n"
            writeFile (root </> "M1.hs") (wildcardAnnotatedModule "M1")
            let opts = defaultOpts { optFile = root, optDryRun = True }
            (_, out) <- catchOutputStr (runProjectDryRunRestoring opts)
            dryRunTotal out `shouldBe` 0

    it "suppresses mutants on lines matching ignore_source_lines in dry-run" $
        withSystemTempDirectory "mutaskell-proj" $ \root -> do
            writeFile (root </> "cabal.project") "packages: .\n"
            writeFile (root </> "M1.hs") (ignoredLineModule "M1")
            let opts = defaultOpts
                    { optFile = root
                    , optDryRun = True
                    , optIgnoreLines = ["IGNORE"]
                    }
            (_, out) <- catchOutputStr (runProjectDryRunRestoring opts)
            dryRunTotal out `shouldBe` 0

    it "does not evaluate mutants suppressed by disable-next-line" $
        withSystemTempDirectory "mutaskell-proj" $ \root -> do
            writeFile (root </> "cabal.project") "packages: .\n"
            writeFile (root </> "M1.hs") (fullyAnnotatedModule "M1")
            let resF = root </> "result.txt"
                opts = (projectOpts root resF) { optTestCmd = Just "true" }
            runProjectRestoring opts
            (killed, alive, skipped, total) <- readCounts resF
            (killed, alive, skipped, total) `shouldBe` (0, 0, 0, 0)

    it "does not evaluate mutants on lines matching ignore_source_lines" $
        withSystemTempDirectory "mutaskell-proj" $ \root -> do
            writeFile (root </> "cabal.project") "packages: .\n"
            writeFile (root </> "M1.hs") (ignoredLineModule "M1")
            let resF = root </> "result.txt"
                opts = (projectOpts root resF)
                    { optTestCmd = Just "true"
                    , optIgnoreLines = ["IGNORE"]
                    }
            runProjectRestoring opts
            (killed, alive, skipped, total) <- readCounts resF
            (killed, alive, skipped, total) `shouldBe` (0, 0, 0, 0)

    it "fails with an explicit error when no project root marker exists above the scope" $
        withSystemTempDirectory "mutaskell-proj" $ \dir -> do
            let sub = dir </> "sub"
            createDirectoryIfMissing True sub
            writeFile (sub </> "M1.hs") (sampleModule "M1")
            let opts = defaultOpts { optFile = sub }
            (err, out) <- catchOutputStr (try (runProjectRestoring opts) :: IO (Either ExitCode ()))
            case err of
                Left (ExitFailure 3) -> return ()
                other                -> expectationFailure ("expected ExitFailure 3, got " ++ show other)
            out `shouldSatisfy` ("cabal.project" `isInfixOf`)
            out `shouldSatisfy` ("*.cabal" `isInfixOf`)
            out `shouldSatisfy` ("stack.yaml" `isInfixOf`)

    describe "discoverSourcesWithStats" $ do
        it "discovers each buildable source file once across overlapping roots" $
            withSystemTempDirectory "mutaskell-disc" $ \root -> do
                writeCabalProject root
                writeFiles root
                    [ ("src/A.hs", "module A where")
                    , ("src/Deep/B.hs", "module Deep.B where")
                    , ("app/Main.hs", "module Main where")
                    , ("test/Spec.hs", "module Spec where")
                    ]
                files <- withCurrentDirectory root (discoverSourcesWithStats defaultOpts)
                fst files `shouldBe`
                    ["app/Main.hs", "src/A.hs", "src/Deep/B.hs"]

        it "prunes roots contained in another root and walks each directory once" $
            withSystemTempDirectory "mutaskell-disc" $ \root -> do
                writeCabalProject root
                writeFiles root
                    [ ("src/A.hs", "module A where")
                    , ("src/Deep/B.hs", "module Deep.B where")
                    , ("app/Main.hs", "module Main where")
                    , ("test/Spec.hs", "module Spec where")
                    ]
                files <- withCurrentDirectory root (discoverSourcesWithStats defaultOpts)
                -- The package dir ("." ) subsumes the declared src/ and app/
                -- roots, so only one root is walked and no directory is listed
                -- twice.
                dsRoots (snd files) `shouldBe` 1
                dsFiles (snd files) `shouldBe` 3

        it "finds sources outside the declared source dirs via the package dir" $
            withSystemTempDirectory "mutaskell-disc" $ \root -> do
                writeFile (root </> "pkgs.cabal") $ unlines
                    [ "cabal-version: 2.4"
                    , "name: pkgs"
                    , "version: 0.1"
                    , ""
                    , "library"
                    , "    hs-source-dirs: sub/src"
                    , "    exposed-modules: A"
                    ]
                writeFiles root
                    [ ("sub/src/A.hs", "module A where")
                    , ("other/Orphan.hs", "module Orphan where")
                    ]
                files <- withCurrentDirectory root (discoverSourcesWithStats defaultOpts)
                fst files `shouldBe` ["other/Orphan.hs", "sub/src/A.hs"]

        it "does not discover sources inside hidden directories" $
            withSystemTempDirectory "mutaskell-disc" $ \root -> do
                writeCabalProject root
                writeFiles root
                    [ ("src/A.hs", "module A where")
                    , (".mutants/Orphan.hs", "module Orphan where")
                    , (".mutaskell/State.hs", "module State where")
                    , (".cache/nested/Deep.hs", "module Deep where")
                    , ("src/.generated/Generated.hs", "module Generated where")
                    ]
                files <- withCurrentDirectory root (discoverSourcesWithStats defaultOpts)
                fst files `shouldBe` ["src/A.hs"]

        it "excludes nested exclude_dirs paths as path prefixes" $
            withSystemTempDirectory "mutaskell-disc" $ \root -> do
                writeCabalProject root
                writeFiles root
                    [ ("src/A.hs", "module A where")
                    , ("src/sub/B.hs", "module B where")
                    , ("src/subway/C.hs", "module C where")
                    , ("app/Main.hs", "module Main where")
                    , ("app/gen/G.hs", "module G where")
                    ]
                files <- withCurrentDirectory root
                    (discoverSourcesWithStats defaultOpts
                        { optExcludeDirs = ["src/sub", "./app/gen/"] })
                fst files `shouldBe` ["app/Main.hs", "src/A.hs", "src/subway/C.hs"]

        it "excludes single-name exclude_dirs at any depth, with or without a trailing slash" $
            withSystemTempDirectory "mutaskell-disc" $ \root -> do
                writeCabalProject root
                writeFiles root
                    [ ("src/A.hs", "module A where")
                    , ("src/generated/G.hs", "module G where")
                    , ("vendor/V.hs", "module V where")
                    ]
                files <- withCurrentDirectory root
                    (discoverSourcesWithStats defaultOpts
                        { optExcludeDirs = ["generated", "vendor/"] })
                fst files `shouldBe` ["src/A.hs"]

        it "discovers only files within the scope directory" $
            withSystemTempDirectory "mutaskell-disc" $ \root -> do
                writeCabalProject root
                writeFiles root
                    [ ("src/A.hs", "module A where")
                    , ("src/Deep/B.hs", "module Deep.B where")
                    , ("app/Main.hs", "module Main where")
                    , ("test/Spec.hs", "module Spec where")
                    ]
                files <- withCurrentDirectory root (discoverSourcesWithStats defaultOpts { optFile = "src" })
                fst files `shouldBe` ["src/A.hs", "src/Deep/B.hs"]

    describe "findProjectRoot" $ do
        it "finds root containing cabal.project" $
            withSystemTempDirectory "proj-root" $ \root -> do
                writeFile (root </> "cabal.project") ""
                let sub = root </> "a" </> "b"
                createDirectoryIfMissing True sub
                res <- findProjectRoot sub
                res `shouldBe` Just root

        it "finds root containing *.cabal" $
            withSystemTempDirectory "proj-root" $ \root -> do
                writeFile (root </> "mypkg.cabal") ""
                let sub = root </> "src"
                createDirectoryIfMissing True sub
                res <- findProjectRoot sub
                res `shouldBe` Just root

        it "finds root containing stack.yaml" $
            withSystemTempDirectory "proj-root" $ \root -> do
                writeFile (root </> "stack.yaml") ""
                let sub = root </> "src"
                createDirectoryIfMissing True sub
                res <- findProjectRoot sub
                res `shouldBe` Just root

        it "returns Nothing when no marker exists" $
            withSystemTempDirectory "proj-root" $ \root -> do
                let sub = root </> "nested"
                createDirectoryIfMissing True sub
                res <- findProjectRoot sub
                res `shouldBe` Nothing

    describe "restrictToShard" $
        it "keeps the shard's files in discovery order, ignoring shard order" $
            withSystemTempDirectory "mutaskell-shard" $ \dir -> do
                let listF = dir </> "shard"
                writeFile listF "src/B.hs\nsrc/A.hs\nunheard/of.hs\n"
                got <- restrictToShard defaultOpts { optOnlyFiles = Just listF }
                           ["src/A.hs", "src/B.hs", "src/C.hs"]
                got `shouldBe` ["src/A.hs", "src/B.hs"]

    describe "distribute" $ do
        it "keeps every file exactly once, round-robin, in file order" $ do
            sort (concat (distribute 3 [1 .. 7 :: Int])) `shouldBe` [1 .. 7]
            distribute 2 [1 .. 5 :: Int] `shouldBe` [[1, 3, 5], [2, 4]]
            distribute 3 [1 .. 7 :: Int] `shouldBe` [[1, 4, 7], [2, 5], [3, 6]]
        it "yields n empty buckets for an empty list" $
            distribute 3 ([] :: [Int]) `shouldBe` [[], [], []]
        it "yields no buckets for a non-positive worker count" $
            distribute 0 [1 :: Int .. 5] `shouldBe` []

    describe "filterDiff" $ do
        it "returns all files when optGitDiffBase is Nothing" $ do
            files <- filterDiff defaultOpts ["A.hs", "B.hs"]
            files `shouldBe` ["A.hs", "B.hs"]

        it "returns only modified files when optGitDiffBase is set" $
            withSystemTempDirectory "mutaskell-proj" $ \root -> do
                withCurrentDirectory root $ do
                    callProcess "git" ["init", "-q"]
                    callProcess "git" ["config", "user.email", "test@example.com"]
                    callProcess "git" ["config", "user.name", "test"]
                    writeFile "A.hs" "module A where\n"
                    writeFile "B.hs" "module B where\n"
                    callProcess "git" ["add", "."]
                    callProcess "git" ["commit", "-qm", "base"]
                    writeFile "A.hs" "module A where\n-- change\n"
                    let opts = defaultOpts { optGitDiffBase = Just "HEAD" }
                    kept <- filterDiff opts ["A.hs", "B.hs"]
                    kept `shouldBe` ["A.hs"]
  where
    -- Strict read: project mode rewrites run-state files, so a lazy handle
    -- against them must not outlive this helper.
    strictRead p = readFile p >>= \s -> length s `seq` return s
    containsAll needles hay = all (`isInfixOf` hay) needles
    dryRunTotal out =
        case [n | l <- lines out, Just n <- [readTotal l]] of
            (n:_) -> n
            _     -> error ("no dry-run total in: " ++ out)
      where
        readTotal l =
            case stripPrefix "Total generated mutants (sampled per file): " l of
                Just rest -> case reads rest of
                    [(n, "")] -> Just (n :: Int)
                    _         -> Nothing
                Nothing -> Nothing
