{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Subprocess-based parallel mutant evaluation.
-- hint is not thread-safe; each worker is a separate process.
module App.Worker
  ( runWithWorkers
  , evalOneWorker
  , workerSerialize
  , workerDeserialize
  , Workload(..)
  , WorkloadBase(..)
  , mutantWorkload
  , encodeWorkload
  , decodeWorkload
  , decodeWorkloadFile
  , evalWorkload
  , runWorkloadMode
  , runWorkloadLoopMode
  ) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.MVar (modifyMVar, modifyMVar_, newMVar)
import Control.Concurrent.QSem (newQSem, waitQSem, signalQSem)
import Control.Exception (IOException, SomeException, bracket_, finally, try)
import Control.Monad (forM, forM_, unless, when)
import Data.Aeson (encode, decode, eitherDecode, object, (.=), withObject, (.:), (.:?), Value)
import Data.Aeson.Types (parseEither, parseMaybe, Parser, (.!=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import System.Directory (getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO (BufferMode(..), Handle, hClose, hFlush, hGetLine, hPutStrLn, hSetBuffering, stdout)
import System.IO.Temp (createTempDirectory)
import System.Process (CreateProcess(..), ProcessHandle, StdStream(..), createProcess, proc, terminateProcess, waitForProcess)
import Trace.Hpc.Util (fromHpcPos)

import Test.Mutaskell.AnalysisSummary (MAnalysisSummary)
import Test.Mutaskell.Config (MuVar(..), parseMuVar, showMuVar)
import Test.Mutaskell.Interpreter (MutantSummary(..), evaluateMutants, summaryFromMutantSummaries)
import Test.Mutaskell.Interpreter.ReusedSession (SessionPolicy(..), evaluateMutantsWithPolicy)
import Test.Mutaskell.TestAdapter (Mutant(..), Summary(..), toRun)
import Test.Mutaskell.TestAdapter.AssertCheckAdapter (AssertCheckRun(..))
import Test.Mutaskell.Tix (Span, toSpan)
import Test.Mutaskell.Utils.Common (hash)

-- | One long-lived worker child and its stdin/stdout pipes.
data WorkerChild = WorkerChild
  { wcIn   :: Handle
  , wcOut  :: Handle
  , wcProc :: ProcessHandle
  }

-- | Spawn a persistent worker child speaking the loop protocol on its
-- stdin/stdout.  The child's stderr is inherited, as with single-shot
-- workers, so diagnostics stay visible.
spawnWorker :: FilePath -> FilePath -> IO WorkerChild
spawnWorker exe target = do
  (mIn, mOut, _, ph) <- createProcess (proc exe [target, "--run-mutant-workload-loop"])
      { std_in = CreatePipe, std_out = CreatePipe, std_err = Inherit }
  case (mIn, mOut) of
    (Just hin, Just hout) -> do
      hSetBuffering hin LineBuffering
      hSetBuffering hout LineBuffering
      return (WorkerChild hin hout ph)
    _ -> do
      _ <- try (waitForProcess ph) :: IO (Either SomeException ExitCode)
      fail "worker: failed to create child pipes"

-- | Close a child's stdin (the loop exits on EOF) and reap it.  Best-effort:
-- cleanup must never replace a real result with a cleanup error.
reapWorker :: WorkerChild -> IO ()
reapWorker c = do
  _ <- try (hClose (wcIn c)) :: IO (Either IOException ())
  _ <- try (terminateProcess (wcProc c)) :: IO (Either SomeException ())
  _ <- try (waitForProcess (wcProc c)) :: IO (Either SomeException ExitCode)
  _ <- try (hClose (wcOut c)) :: IO (Either IOException ())
  return ()

-- | Read ack lines from a worker until the line for this request,
-- @ok\\t<token>@.  Debug chatter on the child's stdout (e.g. @MuDEBUG@
-- traces, including a stray bare @ok@ from test output) is skipped,
-- never mistaken for this request's ack.
readAck :: Handle -> String -> IO ()
readAck hout expected = do
  line <- hGetLine hout
  unless (line == expected) (readAck hout expected)

-- | Run mutant evaluation using a pool of N persistent worker subprocesses.
-- Each child receives, per mutant, a
-- @workloadPath\\tresultPath\\ttoken@ line on its stdin (tab-separated, so
-- paths containing spaces survive), evaluates the transported 'Workload'
-- (the parent's already-selected mutant plus the effective settings),
-- writes its 'MutantSummary' to the result file and acks @ok\\ttoken@ on
-- stdout.  No candidate generation happens in a
-- child.  hint is not thread-safe; process-level isolation provides safety,
-- and the pool amortises process boot across mutants.  A child that dies or
-- closes its pipe degrades that mutant to the usual @worker:@ 'MSumError'
-- classification and is replaced lazily by the next acquire.  The parent
-- never evaluates mutants itself, so it never loads hint.
runWithWorkers :: Int -> WorkloadBase -> [Mutant] -> (MutantSummary -> IO ()) -> IO (MAnalysisSummary, [MutantSummary])
runWithWorkers numWorkers wbase mutants callback = do
  exe    <- getExecutablePath
  tmpDir <- getTemporaryDirectory
  -- Per-run IPC directory: concurrent runs never share workload/result
  -- paths, so one run cannot read, overwrite or delete another's files.
  runDir <- createTempDirectory tmpDir "mucheck-pool-XXXXXX"
  let n = max 1 numWorkers
  registry <- newIORef []
  pool <- newMVar []
  stopping <- newIORef False
  threadDones <- newIORef []
  ackCounter <- newIORef (0 :: Int)
  let spawn = do
        child <- spawnWorker exe (wbTarget wbase)
        atomicModifyIORef' registry (\cs -> (child:cs, ()))
        return child
      acquire = do
        mChild <- modifyMVar pool $ \case
          (c:rest) -> return (rest, Just c)
          []       -> return ([], Nothing)
        maybe spawn return mChild
      release c = modifyMVar_ pool (\idle -> return (c:idle))
      shutdown = do
        writeIORef stopping True
        children <- readIORef registry
        forM_ children reapWorker
        -- Pool threads are not the main thread, so an interrupt does not stop
        -- them. Wait for them to finish before the sweep. A thread that
        -- passed the stopping check just before this point may still spawn a
        -- child, so reap the registry again after the join.
        dones <- readIORef threadDones
        mapM_ takeMVar dones
        lateChildren <- readIORef registry
        forM_ lateChildren reapWorker
        -- A child stopped by shutdown may never run its own cleanup for the
        -- mutant it held. Remove this run's IPC files after the children are
        -- reaped so no writer can recreate them, then the per-run directory
        -- itself. Removal is best-effort.
        forM_ mutants $ \mutant -> do
          let mid = hash (_mutant mutant)
          removeQuiet (runDir </> ("mucheck-workload-" ++ mid ++ ".json"))
          removeQuiet (runDir </> ("mucheck-worker-" ++ mid ++ ".txt"))
        removeQuietDir runDir
      evalPooled child mutant = do
        token <- atomicModifyIORef' ackCounter (\c -> let c' = c + 1 in (c', show c'))
        let mid        = hash (_mutant mutant)
            wlFile     = runDir </> ("mucheck-workload-" ++ mid ++ ".json")
            resultFile = runDir </> ("mucheck-worker-" ++ mid ++ ".txt")
            runIt = do
              eWrite <- try (BL.writeFile wlFile (encodeWorkload (mutantWorkload wbase mutant)))
                          :: IO (Either IOException ())
              case eWrite of
                Left ioerr -> return (MSumError mutant ("worker: workload write error: " ++ show ioerr) [], True)
                Right () -> do
                  eSend <- try (hPutStrLn (wcIn child) (wlFile ++ "\t" ++ resultFile ++ "\t" ++ token) >> hFlush (wcIn child))
                             :: IO (Either IOException ())
                  case eSend of
                    Left ioerr ->
                      return (MSumError mutant ("worker: subprocess pipe closed: " ++ show ioerr) [], False)
                    Right () -> do
                      eAck <- try (readAck (wcOut child) ("ok\t" ++ token)) :: IO (Either IOException ())
                      case eAck of
                        Left ioerr ->
                          return (MSumError mutant ("worker: subprocess died during evaluation: " ++ show ioerr) [], False)
                        Right () -> do
                          eContent <- try (BS.readFile resultFile) :: IO (Either IOException BS.ByteString)
                          case eContent of
                            Left ioerr ->
                              return (MSumError mutant ("worker: read error: " ++ show (ioerr :: IOException)) [], False)
                            Right content ->
                              return (workerDeserialize mutant (BL.fromStrict content), True)
        runIt `finally` (removeQuiet wlFile >> removeQuiet resultFile)
      run = do
        sem <- newQSem n
        -- Pre-spawn the pool so the first mutants do not serialise on boot.
        initial <- mapM (const spawn) [1 .. min n (length mutants)]
        modifyMVar_ pool (\_ -> return initial)
        resultVars <- forM mutants $ \mutant -> do
          var <- newEmptyMVar
          done <- newEmptyMVar
          atomicModifyIORef' threadDones (\ds -> (done:ds, ()))
          let body = do
                -- Any failure before publication (spawn/acquire or
                -- evaluation) becomes a classified error for this mutant.
                -- The parent blocks on @var@, so exactly one 'putMVar'
                -- must happen even when this thread would otherwise die.
                eOutcome <- try (do
                  stop <- readIORef stopping
                  if stop
                    then return (MSumError mutant "worker: interrupted before evaluation" [], Nothing)
                    else do
                      child <- acquire
                      eResult <- try (evalPooled child mutant) :: IO (Either SomeException (MutantSummary, Bool))
                      (result, healthy) <- case eResult of
                        Left ex -> do
                          reapWorker child
                          return (MSumError mutant ("worker: evaluation error: " ++ show ex) [], False)
                        Right r -> return r
                      return (result, Just (child, healthy)))
                  :: IO (Either SomeException (MutantSummary, Maybe (WorkerChild, Bool)))
                (result, mChild) <- case eOutcome of
                  Left ex -> return (MSumError mutant ("worker: " ++ show ex) [], Nothing)
                  Right r -> return r
                _ <- try (case mChild of
                  Nothing -> return ()
                  Just (child, healthy) -> if healthy then release child else reapWorker child)
                  :: IO (Either SomeException ())
                putMVar var result
                -- Callback runs after publication: a throwing callback
                -- cannot strand the parent waiting on this mutant.
                _ <- try (callback result) :: IO (Either SomeException ())
                return ()
          _ <- forkIO $ bracket_ (waitQSem sem) (signalQSem sem) body
            `finally` putMVar done ()
          return var
        summaries <- mapM takeMVar resultVars
        return (summaryFromMutantSummaries summaries, summaries)
  run `finally` shutdown

-- | Evaluate a single mutant by spawning a fresh mutaskell subprocess with a
-- workload document for it.
evalOneWorker :: FilePath -> FilePath -> WorkloadBase -> Mutant -> IO MutantSummary
evalOneWorker exe tmpDir wbase mutant = do
  -- Same per-run directory mechanism as the pool, scoped to this call.
  runDir <- createTempDirectory tmpDir "mucheck-single-XXXXXX"
  let mid        = hash (_mutant mutant)
      wlFile     = runDir </> ("mucheck-workload-" ++ mid ++ ".json")
      resultFile = runDir </> ("mucheck-worker-" ++ mid ++ ".txt")
      childArgs  = [ wbTarget wbase, "--run-mutant-workload", wlFile
                   , "--worker-output", resultFile ]
      runWorker = do
        eWrite <- try (BL.writeFile wlFile (encodeWorkload (mutantWorkload wbase mutant)))
                    :: IO (Either IOException ())
        case eWrite of
          Left ioerr -> return $ MSumError mutant ("worker: workload write error: " ++ show ioerr) []
          Right () -> do
            (_, _, _, ph) <- createProcess (proc exe childArgs)
            ec <- waitForProcess ph
            case ec of
              ExitSuccess -> do
                eContent <- try (BS.readFile resultFile) :: IO (Either IOException BS.ByteString)
                case eContent of
                  Left  ioerr ->
                    return $ MSumError mutant ("worker: read error: " ++ show (ioerr :: IOException)) []
                  Right content -> return $ workerDeserialize mutant (BL.fromStrict content)
              ExitFailure code ->
                return $ MSumError mutant ("worker: subprocess exited with code " ++ show code) []
  runWorker `finally` (removeQuiet wlFile >> removeQuiet resultFile >> removeQuietDir runDir)

-- | Remove a file, swallowing IO errors. Cleanup is best-effort: a failed
-- unlink must not replace the worker's real result with an error.
removeQuiet :: FilePath -> IO ()
removeQuiet p = do
    _ <- try (removeFile p) :: IO (Either IOException ())
    return ()

-- | Remove a directory recursively, swallowing errors for the same reason
-- as 'removeQuiet'.
removeQuietDir :: FilePath -> IO ()
removeQuietDir p = do
    _ <- try (removeDirectoryRecursive p) :: IO (Either SomeException ())
    return ()

-- | Serialize a 'MutantSummary' to a self-contained JSON object.  A single
-- extra newline inside a diff or test output cannot corrupt the deserialiser
-- since JSON handles embedded newlines safely.  Does not serialize the
-- 'Mutant' body; the parent already holds that.
workerSerialize :: MutantSummary -> BL.ByteString
workerSerialize ms = encode $ object
    [ "version"   .= (1 :: Int)
    , "result"    .= tag
    , "error"     .= err
    , "summaries" .= logPaths
    ]
  where
    (tag, err, logS) = case ms of
      MSumKilled  _ l   -> ("killed"  :: String, "" :: String, l)
      MSumAlive   _ l   -> ("alive",   "",  l)
      MSumError   _ e l -> ("error",   e,   l)
      MSumSkipped _ l   -> ("skipped", "",  l)
      MSumOther   _ l   -> ("other",   "",  l)
    logPaths = [p | Summary p <- logS]

-- | Deserialize a 'MutantSummary' from the JSON worker IPC format.
-- Uses the supplied 'Mutant' (which the parent already holds) for the body.
workerDeserialize :: Mutant -> BL.ByteString -> MutantSummary
workerDeserialize mutant txt =
  case decode txt >>= parseMaybe parseResult of
    Nothing -> MSumError mutant "worker: JSON parse/schema error in result file" []
    Just ms -> ms
  where
    parseResult = withObject "WorkerResult" $ \o -> do
      _ <- (o .:? "version" :: Parser (Maybe Int))
      result    <- o .: "result"
      err       <- o .: "error"
      summaries <- o .: "summaries"
      let logS = map Summary summaries
      return $ case (result :: String) of
        "killed"  -> MSumKilled  mutant logS
        "alive"   -> MSumAlive   mutant logS
        "error"   -> MSumError   mutant err logS
        "skipped" -> MSumSkipped mutant logS
        _         -> MSumOther   mutant logS

-- | Version of the workload transport format. Bumped on incompatible changes
-- so an old child rejects a document it cannot interpret.
workloadVersion :: Int
workloadVersion = 1

-- | The evaluation settings every worker child shares. The parent resolves
-- them once; each child receives them inside its per-mutant 'Workload'.
data WorkloadBase = WorkloadBase
  { wbTarget      :: FilePath     -- ^ original source file the mutants came from
  , wbTests       :: [String]     -- ^ fully-built test strings to run
  , wbTimeout     :: Maybe Int    -- ^ per-mutant timeout in microseconds
  , wbKeepMutants :: Maybe FilePath -- ^ keep-dir for mutant files (Nothing = temp, deleted)
  , wbTestArgs    :: [String]     -- ^ extra args forwarded to test invocations
  , wbReuseSession :: Bool        -- ^ opt-in: load mutant once per mutant in the child
  } deriving (Eq, Show)

-- | The complete input for one worker child: the parent's already-selected
-- mutant plus the effective evaluation settings. Carrying the mutant itself
-- is what lets the child skip candidate generation entirely.
data Workload = Workload
  { wTarget      :: FilePath     -- ^ original source file the mutant came from
  , wMutant      :: Mutant       -- ^ the exact mutant the parent selected
  , wTests       :: [String]     -- ^ fully-built test strings to run
  , wTimeout     :: Maybe Int    -- ^ per-mutant timeout in microseconds
  , wKeepMutants :: Maybe FilePath
  , wTestArgs    :: [String]
  , wReuseSession :: Bool
  } deriving (Eq, Show)

-- | Build the per-mutant workload a child evaluates from the shared
-- settings and the parent's selected mutant.
mutantWorkload :: WorkloadBase -> Mutant -> Workload
mutantWorkload base' m = Workload
  { wTarget      = wbTarget base'
  , wMutant      = m
  , wTests       = wbTests base'
  , wTimeout     = wbTimeout base'
  , wKeepMutants = wbKeepMutants base'
  , wTestArgs    = wbTestArgs base'
  , wReuseSession = wbReuseSession base'
  }

-- | Serialize a 'Workload' to the JSON transport format.  aeson emits UTF-8,
-- and the file transfer below moves the raw bytes, so a mutant containing
-- non-ASCII characters reaches the child unchanged regardless of locale.
encodeWorkload :: Workload -> BL.ByteString
encodeWorkload w = encode $ object
    [ "version"    .= workloadVersion
    , "target"     .= wTarget w
    , "mutant"     .= _mutant m
    , "mutator"    .= showMuVar (_mtype m)
    , "span"       .= spanCoords (_mspan m)
    , "tests"      .= wTests w
    , "timeout"    .= wTimeout w
    , "keepMutants".= wKeepMutants w
    , "testArgs"   .= wTestArgs w
    , "reuseSession" .= wReuseSession w
    ]
  where m = wMutant w

-- | The four span coordinates, as written to and read back from JSON.
spanCoords :: Span -> [Int]
spanCoords sp = let (l1, c1, l2, c2) = fromHpcPos sp in [l1, c1, l2, c2]

-- | Deserialize a 'Workload' from the JSON transport format.
-- Malformed or missing data is reported as a classified error carrying the
-- @worker:@ prefix used for all child-side failures.
decodeWorkload :: BL.ByteString -> Either String Workload
decodeWorkload txt = do
    val <- either (\e -> Left ("worker: workload JSON parse error: " ++ e)) Right
             (eitherDecode txt :: Either String Value)
    case parseEither parseWorkload val of
        Left err -> Left ("worker: workload schema error: " ++ err)
        Right wl -> Right wl
  where
    parseWorkload = withObject "Workload" $ \o -> do
        ver <- o .: "version" :: Parser Int
        when (ver /= workloadVersion) $
            fail ("unsupported transport version " ++ show ver)
        msrc    <- o .: "mutant"
        mutName <- o .: "mutator"
        mtype   <- case parseMuVar mutName of
            Just mv -> pure mv
            Nothing -> fail ("unknown mutator name: " ++ mutName)
        coords  <- o .: "span" :: Parser [Int]
        sp      <- case coords of
            [l1, c1, l2, c2] -> pure (toSpan (l1, c1, l2, c2))
            _                -> fail ("expected 4 span coordinates, got " ++ show coords)
        target  <- o .: "target"
        tests   <- o .: "tests"
        mtimeout    <- o .:? "timeout"
        mKeepMutants<- o .:? "keepMutants"
        testArgs    <- o .:? "testArgs" .!= []
        reuseSession <- o .:? "reuseSession" .!= False
        pure $ Workload
            { wTarget      = target
            , wMutant      = Mutant{_mutant = msrc, _mtype = mtype, _mspan = sp}
            , wTests       = tests
            , wTimeout     = mtimeout
            , wKeepMutants = mKeepMutants
            , wTestArgs    = testArgs
            , wReuseSession = reuseSession
            }

-- | Read and decode a workload file. A missing or unreadable file is a
-- classified error, matching the child's other failure modes.  The file is
-- read as raw bytes, so decoding sees the exact bytes the parent wrote.
decodeWorkloadFile :: FilePath -> IO (Either String Workload)
decodeWorkloadFile path = do
    result <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
    return $ case result of
        Left err -> Left ("worker: cannot read workload: " ++ show err)
        Right s  -> decodeWorkload (BL.fromStrict s)

-- | Placeholder mutant for results produced before a workload could be read.
-- The parent re-attaches the real mutant when deserialising the result.
workloadErrorMutant :: Mutant
workloadErrorMutant = Mutant
    { _mutant = ""
    , _mtype  = MutateOther "workload"
    , _mspan  = toSpan (0, 0, 0, 0)
    }

-- | Evaluate a transported workload in this process and classify the result.
--
-- This is the child-side evaluation. The mutant arrives fully formed, so no
-- candidate generation runs here: the child writes the mutant file, runs the
-- transported tests against it, and summarises, exactly as the serial path
-- does for a single mutant.
evalWorkload :: Workload -> IO MutantSummary
evalWorkload wl = do
    let modFile = toRun (wTarget wl) :: AssertCheckRun
    (_, summaries) <-
        if wReuseSession wl
            then evaluateMutantsWithPolicy LoadOncePerMutant
                     1 (wTimeout wl) (wKeepMutants wl) (wTestArgs wl)
                     Nothing modFile [wMutant wl] (wTests wl)
            else evaluateMutants
                     1                       -- serial within the child; parallelism is the parent's job
                     (wTimeout wl)
                     (wKeepMutants wl)
                     (wTestArgs wl)
                     Nothing
                     modFile
                     [wMutant wl]
                     (wTests wl)
    return $ case summaries of
        (s:_) -> s
        []    -> MSumError (wMutant wl) "worker: evaluation produced no summary" []

-- | Child entry point: evaluate the workload document at the given path and
-- write the result JSON to the worker-output file, if one was requested.
runWorkloadMode :: FilePath -> Maybe FilePath -> IO ()
runWorkloadMode workloadPath mOut = do
    eWl <- decodeWorkloadFile workloadPath
    summary <- case eWl of
        Left err -> return $ MSumError workloadErrorMutant err []
        Right wl -> evalWorkload wl
    case mOut of
        Nothing -> return ()
        Just f  -> BL.writeFile f (workerSerialize summary)

-- | Persistent worker-child entry point: read
-- @workloadPath\\tresultPath\\ttoken@ lines from stdin until EOF (tab is
-- the only separator, so paths containing spaces survive), evaluate each
-- transported workload exactly as the single-shot mode does, write its
-- result file, and ack with an @ok\\ttoken@ line on stdout (which the
-- parent reads; any other stdout chatter is skipped by the parent).
-- Single-shot 'runWorkloadMode' is unchanged.
runWorkloadLoopMode :: IO ()
runWorkloadLoopMode = do
    hSetBuffering stdout LineBuffering
    loop
  where
    loop = do
        eLine <- try getLine :: IO (Either IOException String)
        case eLine of
            Left _ -> return ()
            Right line -> case splitTabs line of
                [workloadPath, resultPath, token] -> do
                    eWl <- decodeWorkloadFile workloadPath
                    summary <- case eWl of
                        Left err -> return $ MSumError workloadErrorMutant err []
                        Right wl -> evalWorkload wl
                    BL.writeFile resultPath (workerSerialize summary)
                    putStrLn ("ok\t" ++ token)
                    hFlush stdout
                    loop
                _ -> return ()

-- | Split on tab only. Unlike 'words', spaces inside a field (for example
-- a 'TMPDIR' containing a space) are preserved.
splitTabs :: String -> [String]
splitTabs s = case break (== '\t') s of
    (field, '\t' : rest) -> field : splitTabs rest
    (field, _)           -> [field]
