{-# LANGUAGE TypeFamilies, TypeOperators, PolyKinds, DataKinds,
             NamedFieldPuns, ApplicativeDo, MultiParamTypeClasses #-}

module Main (main) where

import Control.Applicative ((<|>), (<**>))
import Control.Concurrent (getNumCapabilities, threadDelay)
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Concurrent.Async (race_)
import Control.DeepSeq (rnf)
import Control.Exception hiding (Handler)
import Control.Monad (forM_, guard, when)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Maybe (MaybeT(..), runMaybeT)
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Encoding.Internal as JSON (pairStr)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Builder as ByteString.Builder
import qualified Data.ByteString.Lazy as ByteString.Lazy
import qualified Data.Streaming.Network
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.IORef (IORef, atomicWriteIORef, newIORef, readIORef)
import Data.List (stripPrefix)
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import Data.Word (Word8, Word64)
import GHC.Clock (getMonotonicTime)
import Foreign.C.Types (CChar, CInt(..), CSize(..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek)
import Network.HTTP.Types (status404)
import qualified Network.Socket
import Network.Wai (responseLBS)
import Network.Wai.Handler.Warp (defaultSettings, run, runSettingsSocket)
import qualified Options.Applicative as Opt
import Prometheus (register)
import Prometheus.Metric.GHC (ghcMetrics)
import Servant ((:<|>)(..), Proxy(..), StreamGet, SourceIO, Tagged(..), serveDirectoryFileServer)
import Servant.API ((:>), Capture, CaptureAll, FromHttpApiData(..), Get, NewlineFraming, PlainText, QueryParam, Raw)
import Servant.HTML.Blaze (HTML)
import Servant.Prometheus (meters, monitorServant)
import Servant.Prometheus.Export (MetricsApi, serveMetrics)
import Servant.Server (Application, Server, err400, serve)
import Servant.Types.SourceT (SourceT(..), StepT(..), source)
import System.FilePath ((</>))
import qualified System.FilePath as FilePath
import System.IO (hPutStrLn, readFile, stderr)
import System.Exit (exitFailure)
import System.IO.Error (isDoesNotExistError)
import Text.Read (readMaybe)
import qualified Text.Blaze.Html5 as H
import qualified Text.Blaze.Html5.Attributes as H.A

data Config =
  Config {
    configBindTarget :: BindTarget,
    configHackagePath :: FilePath,
    configFrontEndPath :: FilePath,
    configFontsPath :: Maybe FilePath, -- See Note [Fonts]
    configCheckMemory :: Bool, -- See Note [Startup]
    configSearchMatchLimit :: Word64 -- See Note [Search limits]
  }

type HackageSearchAPI =
    MetricsApi
  :<|>
    "rg" :> Capture "pattern" String
         :> QueryParam "limits" ClientLimits -- See Note [Search limits]
         :> QueryParam "files" FileFilter    -- See Note [File filter]
         :> StreamGet NewlineFraming PlainText (SourceIO Text)
  :<|>
    "viewfile" :> CaptureAll "segments" String :> Get '[HTML] H.Html
  :<|>
    "static" :> "fonts" :> Raw -- See Note [Fonts]
  :<|>
    Raw -- front-end

hackageSearchAPI :: Proxy HackageSearchAPI
hackageSearchAPI = Proxy

------------------------- Rust core (backend/core) -----------------------------

data CorpusObj
data SearchObj

-- The corpus is allocated once and lives as long as the process.
newtype Corpus = Corpus (Ptr CorpusObj)

foreign import ccall unsafe "hs_corpus_new"
  c_corpus_new :: IO (Ptr CorpusObj)

foreign import ccall safe "hs_corpus_update"
  c_corpus_update :: Ptr CorpusObj -> Ptr CChar -> CSize -> Ptr CChar -> CSize -> IO CSize

foreign import ccall safe "hs_corpus_memory_needed"
  c_corpus_memory_needed :: Ptr CChar -> CSize -> Ptr CChar -> CSize -> IO Word64

foreign import ccall unsafe "hs_corpus_stats"
  c_corpus_stats :: Ptr CorpusObj -> Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> IO ()

foreign import ccall safe "hs_search_new"
  c_search_new :: Ptr CorpusObj -> Ptr CChar -> CSize -> CInt -> Word64 -> Word64 -> Word64 -> IO (Ptr SearchObj)

-- safe: dropping the last reference to an outdated snapshot frees its memory
foreign import ccall safe "hs_search_free"
  c_search_free :: Ptr SearchObj -> IO ()

foreign import ccall safe "hs_search_next"
  c_search_next :: Ptr SearchObj -> Ptr (Ptr Word8) -> Ptr CSize -> Ptr Word64 -> IO CInt

foreign import ccall unsafe "hs_search_truncated"
  c_search_truncated :: Ptr SearchObj -> IO CInt

withUtf8 :: String -> (Ptr CChar -> CSize -> IO a) -> IO a
withUtf8 s k =
  ByteString.useAsCStringLen (Text.encodeUtf8 (Text.pack s)) $ \(ptr, len) ->
  k ptr (fromIntegral len)

newCorpus :: IO Corpus
newCorpus = fmap Corpus c_corpus_new

-- Returns the number of packages that failed to load.
updateCorpus :: Corpus -> FilePath -> [String] -> IO Int
updateCorpus (Corpus corpus) packages_dir package_ids =
  withUtf8 packages_dir $ \dir_ptr dir_len ->
  withUtf8 (unlines package_ids) $ \ids_ptr ids_len ->
  fmap fromIntegral (c_corpus_update corpus dir_ptr dir_len ids_ptr ids_len)

-- An estimate of the memory needed for a corpus with the given packages, in
-- bytes. It doesn't read the files, only their sizes.
corpusMemoryNeeded :: FilePath -> [String] -> IO Word64
corpusMemoryNeeded packages_dir package_ids =
  withUtf8 packages_dir $ \dir_ptr dir_len ->
  withUtf8 (unlines package_ids) $ \ids_ptr ids_len ->
  c_corpus_memory_needed dir_ptr dir_len ids_ptr ids_len

data CorpusStats = CorpusStats { stats_packages, stats_files, stats_bytes :: !Word64 }

corpusStats :: Corpus -> IO CorpusStats
corpusStats (Corpus corpus) =
  alloca $ \p_packages ->
  alloca $ \p_files ->
  alloca $ \p_bytes -> do
    c_corpus_stats corpus p_packages p_files p_bytes
    CorpusStats <$> peek p_packages <*> peek p_files <*> peek p_bytes

data SearchStep
  = SearchFile !Text !Int !Int  -- JSON-encoded result, its size in bytes, matches
  | SearchPackage !Text         -- JSON-encoded package summary, see
                                --   Note [Package summaries] in backend/core/src/lib.rs
  | SearchPending               -- See Note [Search budget] in backend/core/src/lib.rs
  | SearchDone !(Maybe Text)    -- the limit by which the search is truncated, if any,
                                --   see Note [Match limits] in backend/core/src/lib.rs
  | SearchError !Text

-- The semaphore limits how many searches run in Rust at once.
-- See Note [Search limits]
withSearch :: QSem -> Corpus -> String -> FileFilter -> MatchLimits -> (IO SearchStep -> IO a) -> IO a
withSearch slots (Corpus corpus) search_pattern file_filter MatchLimits{fileMatchLimit, packageMatchLimit, searchMatchLimit} k =
  bracket
    (withSlot (withUtf8 search_pattern $ \ptr len ->
      c_search_new corpus ptr len (fileFilterCode file_filter) fileMatchLimit packageMatchLimit searchMatchLimit))
    c_search_free $ \search ->
  alloca $ \p_out ->
  alloca $ \p_out_len ->
  alloca $ \p_matches -> do
    let read_out = do
          out <- peek p_out
          out_len <- peek p_out_len
          -- copy: the buffer is only valid until the next call
          bs <- ByteString.packCStringLen (castCChar out, fromIntegral out_len)
          return (Text.decodeUtf8 bs, ByteString.length bs)
        next = do
          r <- withSlot (c_search_next search p_out p_out_len p_matches)
          case r of
            0 -> SearchDone . truncatedBy <$> c_search_truncated search
            1 -> do
              (file_json, size) <- read_out
              SearchFile file_json size . fromIntegral <$> peek p_matches
            2 -> return SearchPending
            4 -> SearchPackage . fst <$> read_out
            _ -> SearchError . fst <$> read_out
    k next
  where
    truncatedBy :: CInt -> Maybe Text
    truncatedBy limit = Text.pack <$> case limit of
      1 -> Just "file"
      2 -> Just "package"
      3 -> Just "search"
      _ -> Nothing
    withSlot :: IO b -> IO b
    withSlot = bracket_ (waitQSem slots) (signalQSem slots)
    castCChar :: Ptr Word8 -> Ptr CChar
    castCChar = castPtr
    -- See hs_search_new in backend/core/src/lib.rs
    fileFilterCode :: FileFilter -> CInt
    fileFilterCode FilesAll = 0
    fileFilterCode FilesHaskell = 1
    fileFilterCode FilesCabal = 2

--------------------------------------------------------------------------------

data SearchEnv = SearchEnv
  { envCorpus :: Corpus
  , envReady :: IORef Bool  -- whether the corpus has been loaded, see Note [Startup]
  , envSlots :: QSem        -- See Note [Search limits]
  , envSearchMatchLimit :: Word64 -- See Note [Search limits]
  }

-- See Note [Match limits] in backend/core/src/lib.rs
data MatchLimits = MatchLimits
  { fileMatchLimit :: Word64
  , packageMatchLimit :: Word64
  , searchMatchLimit :: Word64
  }

-- The file and package match limits, as in ?limits=N,M. See Note [Search limits]
data ClientLimits = ClientLimits Word64 Word64

instance FromHttpApiData ClientLimits where
  parseQueryParam t
    | [n, m] <- Text.splitOn (Text.pack ",") t
    , Right file_limit <- parseQueryParam n
    , Right package_limit <- parseQueryParam m
    = Right (ClientLimits file_limit package_limit)
    | otherwise = Left (Text.pack "expected limits=N,M (per file, per package)")

-- The files to search, as in ?files=hs, ?files=cabal or ?files=all.
-- See Note [File filter]
data FileFilter = FilesHaskell | FilesCabal | FilesAll

instance FromHttpApiData FileFilter where
  parseQueryParam t
    | t == Text.pack "hs" = Right FilesHaskell
    | t == Text.pack "cabal" = Right FilesCabal
    | t == Text.pack "all" = Right FilesAll
    | otherwise = Left (Text.pack "expected files=hs, files=cabal or files=all")

{- Note [File filter]
~~~~~~~~~~~~~~~~~~~~~
With ?files=hs, a search only goes through Haskell modules (.hs, .hs-boot,
.lhs and .lhs-boot files), with ?files=cabal, through
.cabal files, and with ?files=all, through all text files, which is the
default for compatibility with clients from before the parameter existed. The
front end always passes it, and searches Haskell modules by default. See
Note [File filter] in backend/core/src/lib.rs
-}

searchCorpus :: SearchEnv -> String -> Maybe ClientLimits -> Maybe FileFilter -> SourceT IO Text
searchCorpus SearchEnv{envCorpus, envReady, envSlots, envSearchMatchLimit} search_pattern client_limits file_filter
  | length search_pattern > maxPatternLength = -- See Note [Search limits]
      source [jsonEncodeErr (Text.pack ("The query is longer than " ++ show maxPatternLength ++ " characters"))]
  | otherwise =
      SourceT $ \k -> do
        ready <- readIORef envReady -- See Note [Startup]
        if ready
          then withSearch envSlots envCorpus search_pattern (fromMaybe FilesAll file_filter) limits
                 (\next -> searchResults next >>= k)
          else k (Yield still_loading Stop)
  where
    ClientLimits file_limit package_limit =
      fromMaybe (ClientLimits defaultFileMatchLimit defaultPackageMatchLimit) client_limits
    limits = MatchLimits
      { fileMatchLimit = file_limit
      , packageMatchLimit = package_limit
      , searchMatchLimit = envSearchMatchLimit
      }
    still_loading = jsonEncodeErr (Text.pack "The search index is still loading, please try again in a minute")

-- Stream the results of a search, followed by a summary or an error.
searchResults :: IO SearchStep -> IO (StepT IO Text)
searchResults next = do
  start <- getMonotonicTime
  let time_limit = fromIntegral searchTimeLimit
      timed_out = jsonEncodeErr (Text.pack ("The search took longer than " ++ show searchTimeLimit ++ " seconds"))
      go sent total = Effect $ do
        elapsed <- secondsSince start
        if elapsed >= time_limit then return (Yield timed_out Stop) else do
          step <- next
          case step of
            SearchPending -> return (go sent total)
            SearchDone truncated -> return (Yield (jsonEncodeSummary total truncated) Stop)
            SearchError err -> return (Yield (jsonEncodeErr err) Stop)
            SearchPackage summary_json -> return (Yield summary_json (go sent total))
            SearchFile file_json size matches -> do
              let sent' = sent + size
              elapsed' <- secondsSince start
              -- See Note [Rate limiting]; don't sleep past the time limit.
              sleepSeconds (min (throttle elapsed' sent') (time_limit - elapsed'))
              return (Yield file_json (go sent' (total + matches)))
  return (go 0 0)

-- See Note [Search limits]
maxPatternLength, searchTimeLimit :: Int
maxPatternLength = 1000 -- characters
searchTimeLimit = 120   -- seconds

-- See Note [Search limits]
defaultFileMatchLimit, defaultPackageMatchLimit, defaultSearchMatchLimit :: Word64
defaultFileMatchLimit = 100
defaultPackageMatchLimit = 500
defaultSearchMatchLimit = 50000

{- Note [Search limits]
~~~~~~~~~~~~~~~~~~~~~~~
The query comes from untrusted users, so a search is bounded in several ways:

  * Queries longer than 'maxPatternLength' are rejected outright.
  * The regex engine runs in time linear in the input (no backtracking), and
    its compiled size and lazy DFA cache are limited (see build_matcher in
    backend/core/src/lib.rs), so a pattern can't blow up memory either.
  * Linear can still be slow, and a rate-limited search with many results
    can run for a long time. A search is stopped with an error after
    'searchTimeLimit' seconds, including the time spent waiting on the rate
    limiter, see Note [Rate limiting].
  * A file and a package stop being searched once they have more matches
    than the client asks for with ?limits=N,M ('defaultFileMatchLimit' and
    'defaultPackageMatchLimit' if not given), and once the whole search has
    more than --search-match-limit
    ('defaultSearchMatchLimit' if not given), which takes precedence, every
    package after that is only searched up to its first matching line. See
    Note [Match limits] in backend/core/src/lib.rs.
  * Safe foreign calls don't occupy a capability, so -N doesn't bound how many
    searches scan the corpus at once. A semaphore with one slot per capability
    does. A slot is held for one step of the search (see Note [Search budget]
    in backend/core/src/lib.rs), not for the whole request, because a request
    spends most of its time waiting on the rate limiter or the client, and
    shouldn't block others meanwhile.
-}

-- Bytes of results sent without delay, then the rate (in bytes per second) at
-- which the rest is sent. See Note [Rate limiting]
rateLimitBurst, rateLimitRate :: Int
rateLimitBurst = megabytes 10
rateLimitRate = megabytes 1

megabytes :: Int -> Int
megabytes n = n * 1000 * 1000

-- Input: seconds since the search started, bytes sent including the next result
-- Output: seconds to wait before sending it (negative if it's overdue)
throttle :: Double -> Int -> Double
throttle elapsed sent = due - elapsed
  where
    due = fromIntegral (max 0 (sent - rateLimitBurst)) / fromIntegral rateLimitRate

secondsSince :: Double -> IO Double
secondsSince start = subtract start <$> getMonotonicTime

-- Does nothing if the duration is not positive.
sleepSeconds :: Double -> IO ()
sleepSeconds t = when (t > 0) (threadDelay (round (to_micro t)))

{- Note [Rate limiting]
~~~~~~~~~~~~~~~~~~~~~~~
If the user query matches many files, then processing the request and producing
the results will be very CPU-intensive. And that's bad for several reasons:

  1. There's no point producing results faster than the front-end can handle them
  2. We don't want to expose a denial-of-service attack surface
  3. The user can't possibly read the results that fast anyway

We mitigate the issue by limiting how fast results are sent: the first
'rateLimitBurst' bytes (about 10 MB) go out as fast as the search produces
them, and the rest at 'rateLimitRate' (1 MB/s, i.e. another 10 MB every 10 s).
The size of a result is the length of its JSON encoding. The delay is measured
against the time since the search started, so time spent searching counts
towards it.
-}

hackageSearchServer :: Config -> SearchEnv -> Server HackageSearchAPI
hackageSearchServer config env =
  serveMetrics :<|> searchH :<|> viewfileH :<|> fontsH :<|> frontendH
  where
    searchH q client_limits file_filter = return (searchCorpus env q client_limits file_filter)
    viewfileH q = do
      mResult <- liftIO (viewFile config q)
      case mResult of
        Nothing -> throwError err400
        Just r -> return r
    fontsH = maybe notFound serveDirectoryFileServer (configFontsPath config)
    notFound = Tagged (\_ respond -> respond (responseLBS status404 [] ByteString.Lazy.empty))
    frontendH = serveDirectoryFileServer (configFrontEndPath config)

{- Note [Fonts]
~~~~~~~~~~~~~~~
The front end loads its fonts from /static/fonts/, which nginx serves in
production (see service.nix), so the requests never reach this server. To see
the same fonts when running it locally, pass `--fonts result/fonts`; without
it, they are not found.
-}

packagesPath :: Config -> FilePath
packagesPath config = configHackagePath config </> "packages"

readManifest :: Config -> IO [String]
readManifest config = do
  s <-
    retryIf isDoesNotExistError (3, to_micro 1) $ -- See Note [Manifest update]
    System.IO.readFile (configHackagePath config </> "manifest")
  let package_ids = lines s
  evaluate (rnf package_ids)
  return package_ids

{- Note [Manifest update]
~~~~~~~~~~~~~~~~~~~~~~~~~
The downloader updates the manifest in three steps:
  1. create the new manifest
  2. delete the old manifest
  3. move the newly created manifest to the old path

Step 3 is atomic, so we are always guaranteed to read a complete, valid
manifest.  However, we may try to read in a time frame after step 2 and before
step 3, when the manifest is missing. The solution is to wait a little and try
to read it again.

It's nigh impossible that step 3 will take as long as several seconds, so we
give up aftewards and assume that the manifest is missing for another reason.
-}

to_micro :: Num a => a -> a
to_micro = (*) 1000000

retryIf :: Exception e => (e -> Bool) -> (Int, Int) -> IO a -> IO a
retryIf p (n, d) act = go n
  where
    go 0 = act
    go k =
      handleJust
        (\e -> if p e then Just () else Nothing)
        (\() -> do threadDelay d; go (k-1))
        act

{- Note [Corpus refresh]
~~~~~~~~~~~~~~~~~~~~~~~~
The contents of all packages listed in the manifest are kept in memory by the
Rust core. A background thread loads the corpus when the server starts (see
Note [Startup]), then polls the manifest and updates the corpus whenever the
downloader changes it. Only new packages are read from disk on an
update; see Note [Corpus snapshots] in backend/core/src/lib.rs.

Searches that are in progress during an update continue to use the old
snapshot until they finish.

The watcher runs alongside the server via 'race_', so if it dies (which only
happens on a bug: I/O errors are caught and logged), the exception propagates
to 'main' and the process exits instead of silently serving a stale corpus.
systemd then restarts the service.
-}

manifestPollInterval :: Int
manifestPollInterval = to_micro 60

-- Returns the package ids the corpus is in sync with, or Nothing if the manifest
-- couldn't be read.
refreshCorpus :: Config -> Corpus -> [String] -> IO (Maybe [String])
refreshCorpus config corpus loaded_ids =
  handle on_error $ fmap Just $ do
    package_ids <- readManifest config
    if package_ids == loaded_ids then return loaded_ids else do
      logMsg ("Loading packages (" ++ show (length package_ids) ++ " in the manifest)")
      failures <- updateCorpus corpus (packagesPath config) package_ids
      CorpusStats{stats_packages, stats_files, stats_bytes} <- corpusStats corpus
      logMsg ("Corpus updated: " ++ show stats_packages ++ " packages, " ++
              show stats_files ++ " files, " ++
              show (stats_bytes `quot` (1024*1024)) ++ " MiB" ++
              (if failures > 0 then ", " ++ show failures ++ " failed to load" else ""))
      return package_ids
  where
    on_error :: IOException -> IO (Maybe [String])
    on_error e = do
      logMsg ("Could not read the manifest: " ++ show e)
      return Nothing

watchManifest :: Config -> SearchEnv -> IO ()
watchManifest config SearchEnv{envCorpus, envReady} = go []
  where
    go loaded_ids = do
      m_package_ids <- refreshCorpus config envCorpus loaded_ids
      loaded_ids' <- case m_package_ids of
        Nothing -> return loaded_ids
        Just package_ids -> do
          atomicWriteIORef envReady True
          return package_ids
      threadDelay manifestPollInterval
      go loaded_ids'

{- Note [Startup]
~~~~~~~~~~~~~~~~~
Loading the corpus into memory takes a while (seconds when the files are in
the page cache, longer from a cold disk), so the server creates its socket
right away and loads the corpus in the background. Until the first load
finishes, searches respond with an error asking to try again.

A consequence is that if loading fails, e.g. runs out of memory, the server
has already started, so a deploy isn't rolled back; systemd restarts the
server instead.

With --check-memory, the server tries to fail to start in that case instead,
so that deploy-rs rolls back to the previous version. Before creating the
socket, 'checkMemory' estimates the memory needed from the sizes of the files
to load (without reading them), and exits if it exceeds the memory available,
as reported by the kernel (MemAvailable) and the service's cgroup
(memory.max), whichever is lower. The old server process is already stopped
by then: systemd stops it before starting the new one, so its memory counts as
available.

The check has to be quick: the service unit (managed outside this repository)
expects the socket to exist 5 seconds after the start. It only reads file
sizes, in parallel, which takes well under that when the file metadata is
cached, but not necessarily otherwise. That's why it's off by default (and
the unit doesn't pass the flag).
-}

-- Runtime overhead on top of the corpus and the result cache.
memoryHeadroom :: Word64
memoryHeadroom = 256 * 1024 * 1024

-- Exits if there isn't enough memory to load the corpus. See Note [Startup]
checkMemory :: Config -> IO ()
checkMemory config = do
  package_ids <- readManifest config `catch` \e -> do
    logMsg ("Could not read the manifest: " ++ show (e :: IOException))
    return []
  needed <- (+ memoryHeadroom) <$> corpusMemoryNeeded (packagesPath config) package_ids
  m_available <- availableMemory
  logMsg ("Memory needed: " ++ showMiB needed ++ ", available: " ++ maybe "unknown" showMiB m_available)
  case m_available of
    Just available | needed > available -> do
      logMsg "Not enough memory to load the corpus"
      exitFailure
    _ -> return ()
  where
    showMiB n = show (n `quot` (1024 * 1024)) ++ " MiB"

-- The lower of the kernel's estimate of available memory and the headroom
-- under the cgroup's memory limit, if either is known.
availableMemory :: IO (Maybe Word64)
availableMemory = do
  system <- tryRead (memAvailable <$> readSmallFile "/proc/meminfo")
  cgroup <- tryRead cgroupHeadroom
  return $ case catMaybes [system, cgroup] of
    [] -> Nothing
    xs -> Just (minimum xs)
  where
    tryRead :: IO (Maybe Word64) -> IO (Maybe Word64)
    tryRead act = act `catch` \e -> const (return Nothing) (e :: IOException)

-- Parses the MemAvailable line of /proc/meminfo, e.g. "MemAvailable: 123 kB".
memAvailable :: String -> Maybe Word64
memAvailable s =
  listToMaybe
    [ kb * 1024
    | ["MemAvailable:", n, "kB"] <- map words (lines s)
    , Just kb <- [readMaybe n] ]

-- memory.max minus memory.current for our cgroup (v2), unless unlimited.
cgroupHeadroom :: IO (Maybe Word64)
cgroupHeadroom = do
  self <- readSmallFile "/proc/self/cgroup"
  case [ path | Just path <- map (stripPrefix "0::") (lines self) ] of
    [path] -> do
      let dir = "/sys/fs/cgroup" ++ path
      limit <- readMaybe <$> readSmallFile (dir </> "memory.max")    -- "max" if unlimited
      current <- readMaybe <$> readSmallFile (dir </> "memory.current")
      return $ do
        l <- limit
        c <- current
        Just (if c >= l then 0 else l - c)
    _ -> return Nothing

readSmallFile :: FilePath -> IO String
readSmallFile path = do
  s <- System.IO.readFile path
  _ <- evaluate (length s)
  return s

logMsg :: String -> IO ()
logMsg = hPutStrLn stderr

jsonEncodeErr :: Text -> Text
jsonEncodeErr err =
  jsonEncodingToText $
  JSON.pairs $
    JSON.pairStr "type" (JSON.toEncoding "error") <>
    JSON.pairStr "message" (JSON.toEncoding err)

jsonEncodeSummary :: Int -> Maybe Text -> Text
jsonEncodeSummary matches truncated =
  jsonEncodingToText $
  JSON.pairs $
    JSON.pairStr "type" (JSON.toEncoding "summary") <>
    JSON.pairStr "matches" (JSON.toEncoding matches) <>
    foldMap (JSON.pairStr "truncated" . JSON.toEncoding) truncated

jsonEncodingToText :: JSON.Encoding -> Text
jsonEncodingToText =
      Text.decodeUtf8 .
      ByteString.Lazy.toStrict .
      ByteString.Builder.toLazyByteString .
      JSON.fromEncoding

configOptP :: Opt.Parser Config
configOptP = do
  configBindTarget <-
    BindOnPort <$> Opt.option Opt.auto (Opt.long "port" <> Opt.metavar "NNNN")
      <|>
    BindOnUnixSocket <$> Opt.strOption (Opt.long "unix" <> Opt.metavar "PATH")
  configHackagePath <- Opt.strOption (Opt.long "hackage" <> Opt.metavar "PATH")
  configFrontEndPath <- Opt.strOption (Opt.long "frontend" <> Opt.metavar "PATH")
  configFontsPath <- Opt.optional $ Opt.strOption (Opt.long "fonts" <> Opt.metavar "PATH")
  configCheckMemory <- Opt.switch (Opt.long "check-memory" <>
    Opt.help "Exit before serving if there isn't enough memory for the corpus")
  configSearchMatchLimit <- Opt.option Opt.auto (Opt.long "search-match-limit" <> Opt.metavar "N" <>
    Opt.value defaultSearchMatchLimit <> Opt.showDefault <>
    Opt.help "Once a search has more matches than this, show only the first in each further package")
  pure Config{configBindTarget, configHackagePath, configFrontEndPath, configFontsPath, configCheckMemory, configSearchMatchLimit}

main :: IO ()
main = do
  register ghcMetrics
  config@Config{configBindTarget, configCheckMemory, configSearchMatchLimit} <-
    Opt.execParser $
      Opt.info (configOptP <**> Opt.helper)
        (Opt.fullDesc <> Opt.header "Hackage Search")
  when configCheckMemory (checkMemory config) -- See Note [Startup]
  corpus <- newCorpus
  ready <- newIORef False
  slots <- newQSem =<< getNumCapabilities -- See Note [Search limits]
  let env = SearchEnv{envCorpus = corpus, envReady = ready, envSlots = slots,
                      envSearchMatchLimit = configSearchMatchLimit}
  mtrs <- register $ meters hackageSearchAPI
  race_ (watchManifest config env) $ -- See Note [Corpus refresh]
    runServer configBindTarget . monitorServant mtrs . serve hackageSearchAPI $
      hackageSearchServer config env

data BindTarget
  = BindOnPort Int
  | BindOnUnixSocket FilePath

runServer :: BindTarget -> Application -> IO ()
runServer (BindOnPort port) = run port
runServer (BindOnUnixSocket path) = \app ->
  Network.Socket.withSocketsDo $
  bracket
    (Data.Streaming.Network.bindPath path)
    Network.Socket.close
    (\socket -> runSettingsSocket defaultSettings socket app)

viewFile :: Config -> [String] -> IO (Maybe H.Html)
viewFile config userstring = runMaybeT $ do
  userfilepath <- MaybeT (return (validateFilePath userstring))
  let filepath = packagesPath config </> userfilepath
  contents <- MaybeT (readFileIfExists filepath)
  let html = renderFile userfilepath contents
  MaybeT (return (Just html))

readFileIfExists :: FilePath -> IO (Maybe String)
readFileIfExists path =
  handleJust
    (\e -> if isDoesNotExistError e then Just () else Nothing)
    (\() -> return Nothing)
    (fmap Just (System.IO.readFile path))

-- (hopefully) prevents access outside packagesPath
validateFilePath :: [String] -> Maybe FilePath
validateFilePath path_pieces = do
    mapM_ (\p -> guard (isValidPathPiece p)) path_pieces
    let path = FilePath.joinPath path_pieces
    guard (FilePath.isValid path && FilePath.isRelative path)
    Just path
  where
    isValidPathPiece p
      | [r] <- FilePath.splitPath p,
        r /= ".",
        r /= ".."
      = True
      | otherwise = False

renderFile :: FilePath -> String -> H.Html
renderFile userfilepath s = H.docTypeHtml $ do
  H.head $ do
    H.title (H.toHtml ("Hackage Search: " ++ userfilepath))
    H.meta H.! H.A.name (H.stringValue "viewport") H.! H.A.content (H.stringValue "width=device-width, initial-scale=1")
    H.style (H.preEscapedToHtml cssStyle)
  H.body $ do
    H.pre $ H.table $ do
      forM_ (zip lineNumbers (lines s)) $ \(lineNumber, line) -> do
        let lineNumberId = H.preEscapedStringValue ("line-" ++ lineNumber)
        H.tr H.! H.A.id lineNumberId $ do
          H.td (H.toHtml lineNumber)
          H.td (H.toHtml line)
  where
    cssStyle =
      "body{background:#fdf6e3}\
      \body,pre{margin:0}\
      \pre{overflow-x:auto}\
      \table{border-collapse:collapse;border-right:1px solid #efe9d7}\
      \td:first-child{user-select:none;\
                     \background:#eee;\
                     \color:#888;\
                     \text-align:right;\
                     \padding:3px}\
      \td{padding-left:10px}\
      \:target{background:#e3301b;color:white;\
                \scroll-margin-top:calc(50vh - 1em)}"

lineNumbers :: [String]
lineNumbers = map show [1 :: Word ..]
