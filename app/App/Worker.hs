{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Subprocess-based parallel mutant evaluation.
-- hint is not thread-safe; each worker is a separate process.
module App.Worker
  ( runWithWorkers
  , runWithWorkerExecutable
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

import Control.Concurrent (forkIOWithUnmask, killThread, newEmptyMVar, newMVar, putMVar, readMVar, withMVar)
import Control.Exception (IOException, SomeAsyncException, SomeException, bracket, finally, fromException, throwIO, try, tryJust, uninterruptibleMask_)
import Control.Monad (forM, forM_, unless, void, when)
import Data.Aeson (encode, decode, eitherDecode, object, (.=), withObject, (.:), (.:?), Value)
import Data.Aeson.Types (parseEither, parseMaybe, Parser, (.!=))
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy as BL
import Data.IORef (atomicModifyIORef', newIORef)
import GHC.IO.Handle (hDuplicateTo)
import System.Directory (getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.Environment (getEnvironment, getExecutablePath)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO (Handle, IOMode(ReadMode), hClose, hFlush, hGetLine, hPutStrLn, stderr, stdin, stdout, withFile)
import System.IO.Error (tryIOError)
import System.IO.Temp (createTempDirectory)
import System.Posix.IO (FdOption(CloseOnExec), dup, fdToHandle, setFdOption, stdInput, stdOutput)
import System.Posix.Signals (sigKILL, signalProcessGroup)
import System.Process (CreateProcess(..), ProcessHandle, StdStream(..), createProcess, getPid, proc, waitForProcess)
import Trace.Hpc.Util (fromHpcPos)

import Test.Mutaskell.AnalysisSummary (MAnalysisSummary)
import Test.Mutaskell.Config (MuVar(..), parseMuVar, showMuVar)
import Test.Mutaskell.Interpreter (MutantSummary(..), evaluateMutants, summaryFromMutantSummaries)
import Test.Mutaskell.Interpreter.ReusedSession (SessionPolicy(..), evaluateMutantsWithPolicy)
import Test.Mutaskell.TestAdapter (Mutant(..), Summary(..), toRun)
import Test.Mutaskell.TestAdapter.AssertCheckAdapter (AssertCheckRun(..))
import Test.Mutaskell.Tix (Span, toSpan)

type Child = (Maybe Handle, Maybe Handle, Maybe Handle, ProcessHandle)

spawnWorker :: FilePath -> CreateProcess -> IO Child
spawnWorker dir command = do
  environ <- getEnvironment
  createProcess command
    { env = Just (("TMPDIR", dir) : filter ((/= "TMPDIR") . fst) environ)
    , close_fds = True, create_group = True }

-- Tests can catch SIGTERM. Stop the child before flushing or closing its pipes.
reapWorker :: Child -> IO ()
reapWorker (hin, hout, _, ph) = uninterruptibleMask_ $ do
  pid <- getPid ph
  forM_ pid $ \p -> void (tryIOError (signalProcessGroup sigKILL p))
  void (waitForProcess ph)
  forM_ [hin, hout] $ mapM_ (tryIOError . hClose)

-- The parent owns only threads. Each thread owns its current child, including
-- any replacement, until the child has been reaped.
runThreads :: Int -> IO () -> IO ()
runThreads 0 _ = pure ()
runThreads n work = bracket start stop $ \(_, done) -> do
  runThreads (n - 1) work
  readMVar done >>= either throwIO pure
  where
    start = do
      done <- newEmptyMVar
      tid <- forkIOWithUnmask $ \unmask -> do
        outcome <- try (unmask work) :: IO (Either SomeException ())
        putMVar done outcome
      pure (tid, done)
    stop (tid, done) = uninterruptibleMask_ $ killThread tid >> void (readMVar done)

-- | Evaluate the selected mutants in a bounded pool of interpreter processes.
runWithWorkers :: Int -> WorkloadBase -> [Mutant] -> (MutantSummary -> IO ()) -> IO (MAnalysisSummary, [MutantSummary])
runWithWorkers numWorkers wbase mutants callback = do
  exe    <- getExecutablePath
  runWithWorkerExecutable exe numWorkers wbase mutants callback

-- | Run the pool with an explicit path to the worker binary.
runWithWorkerExecutable :: FilePath -> Int -> WorkloadBase -> [Mutant] -> (MutantSummary -> IO ()) -> IO (MAnalysisSummary, [MutantSummary])
runWithWorkerExecutable exe numWorkers wbase mutants callback = do
  tmpDir <- getTemporaryDirectory
  jobs <- forM (zip [1 :: Int ..] mutants) $ \(i, m) -> do
    result <- newEmptyMVar
    pure (show i, m, result)
  queue <- newIORef jobs
  progress <- newMVar ()
  let next = atomicModifyIORef' queue $ \case
        [] -> ([], Nothing)
        j:js -> (js, Just j)
      publish (_, _, var) result = do
        putMVar var result
        withMVar progress $ \_ -> void $ tryJust synchronous (callback result)
      synchronous e = case fromException e :: Maybe SomeAsyncException of
        Just _ -> Nothing
        Nothing -> Just e
      command = (proc exe [wbTarget wbase, "--run-mutant-workload-loop"])
        { std_in = CreatePipe, std_out = CreatePipe }
      worker root = next >>= \case
        Nothing -> pure ()
        Just job -> runChild root job >> worker root
      runChild root job@(_, m, _) =
        bracket (createTempDirectory root "child") removeQuietDir $ \dir ->
          bracket (tryIOError (spawnWorker dir command)) (mapM_ reapWorker) $ \case
            Left err -> publish job (MSumError m ("worker: " ++ show err) [])
            Right (Just hin, Just hout, _, _) -> serve dir hin hout job
            Right _ -> fail "worker: missing child pipes"
      serve dir hin hout job@(token, m, _) = do
        (result, healthy) <- evalPooled dir hin hout token m
        publish job result
        when healthy $ next >>= mapM_ (serve dir hin hout)
      evalPooled runDir hin hout token mutant = do
        let wlFile     = runDir </> ("mucheck-workload-" ++ token ++ ".json")
            resultFile = runDir </> ("mucheck-worker-" ++ token ++ ".txt")
            runIt = do
              eWrite <- try (BL.writeFile wlFile (encodeWorkload (mutantWorkload wbase mutant)))
                          :: IO (Either IOException ())
              case eWrite of
                Left ioerr -> return (MSumError mutant ("worker: workload write error: " ++ show ioerr) [], True)
                Right () -> do
                  eSend <- try (BL.hPut hin (encode (wlFile, resultFile, token) <> "\n") >> hFlush hin)
                             :: IO (Either IOException ())
                  case eSend of
                    Left ioerr ->
                      return (MSumError mutant ("worker: subprocess pipe closed: " ++ show ioerr) [], False)
                    Right () -> do
                      eAck <- tryIOError $ do
                        ack <- hGetLine hout
                        unless (ack == "ok\t" ++ token) (fail "invalid worker acknowledgement")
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
  bracket (createTempDirectory tmpDir "mucheck-pool-") removeQuietDir $ \root ->
    runThreads (min (max 1 numWorkers) (length jobs)) (worker root)
  summaries <- mapM (\(_, _, result) -> readMVar result) jobs
  pure (summaryFromMutantSummaries summaries, summaries)

-- | Evaluate a single mutant by spawning a fresh mutaskell subprocess with a
-- workload document for it.
evalOneWorker :: FilePath -> FilePath -> WorkloadBase -> Mutant -> IO MutantSummary
evalOneWorker exe tmpDir wbase mutant =
  bracket (createTempDirectory tmpDir "mucheck-single-") removeQuietDir evalIn
 where
  evalIn runDir = do
    let wlFile = runDir </> "workload.json"
        resultFile = runDir </> "result.json"
        childArgs = [ wbTarget wbase, "--run-mutant-workload", wlFile
                    , "--worker-output", resultFile ]
    eWrite <- tryIOError (BL.writeFile wlFile (encodeWorkload (mutantWorkload wbase mutant)))
    case eWrite of
      Left err -> pure $ MSumError mutant ("worker: workload write error: " ++ show err) []
      Right () -> do
        ec <- bracket (spawnWorker runDir (proc exe childArgs)) reapWorker $
                \(_, _, _, ph) -> waitForProcess ph
        case ec of
          ExitSuccess -> do
            content <- tryIOError (BS.readFile resultFile)
            pure $ case content of
              Left err -> MSumError mutant ("worker: read error: " ++ show err) []
              Right bytes -> workerDeserialize mutant (BL.fromStrict bytes)
          ExitFailure code ->
            pure $ MSumError mutant ("worker: subprocess exited with code " ++ show code) []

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
    _ <- tryIOError (removeDirectoryRecursive p)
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

-- | Keep both protocol pipes private, including when tests launch programs.
runWorkloadLoopMode :: IO ()
runWorkloadLoopMode =
  bracket (privatePipe stdInput) hClose $ \requests ->
  bracket (privatePipe stdOutput) hClose $ \acks -> do
    withFile "/dev/null" ReadMode (`hDuplicateTo` stdin)
    hDuplicateTo stderr stdout
    loop requests acks
  where
    privatePipe fd = do
        copy <- dup fd
        setFdOption copy CloseOnExec True
        fdToHandle copy
    loop :: Handle -> Handle -> IO ()
    loop requests acks = do
        eLine <- tryIOError (BS.hGetLine requests)
        case eLine of
            Left _ -> return ()
            Right line -> case decode (BL.fromStrict line) of
                Just (workloadPath, resultPath, token) -> do
                    runWorkloadMode workloadPath (Just resultPath)
                    hPutStrLn acks ("ok\t" ++ token)
                    hFlush acks
                    loop requests acks
                Nothing -> fail "worker: invalid request"
