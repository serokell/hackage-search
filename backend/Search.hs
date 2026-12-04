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
import Data.Word (Word8, Word64)
import GHC.Clock (getMonotonicTime)
import Foreign.C.Types (CChar, CInt(..), CSize(..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek)
import qualified Network.Socket
import Network.Wai.Handler.Warp (defaultSettings, run, runSettingsSocket)
import qualified Options.Applicative as Opt
import Prometheus (register)
import Prometheus.Metric.GHC (ghcMetrics)
import Servant ((:<|>)(..), Proxy(..), StreamGet, SourceIO, serveDirectoryFileServer)
import Servant.API ((:>), Capture, CaptureAll, Get, NewlineFraming, PlainText, Raw)
import Servant.HTML.Blaze (HTML)
import Servant.Prometheus (meters, monitorServant)
import Servant.Prometheus.Export (MetricsApi, serveMetrics)
import Servant.Server (Application, Server, err400, serve)
import Servant.Types.SourceT (SourceT(..), StepT(..), source)
import System.FilePath ((</>))
import qualified System.FilePath as FilePath
import System.IO (hPutStrLn, readFile, stderr)
import System.IO.Error (isDoesNotExistError)
import qualified Text.Blaze.Html5 as H
import qualified Text.Blaze.Html5.Attributes as H.A

data Config =
  Config {
    configBindTarget :: BindTarget,
    configHackagePath :: FilePath,
    configFrontEndPath :: FilePath
  }

type HackageSearchAPI =
    MetricsApi
  :<|>
    "rg" :> Capture "pattern" String :> StreamGet NewlineFraming PlainText (SourceIO Text)
  :<|>
    "viewfile" :> CaptureAll "segments" String :> Get '[HTML] H.Html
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

foreign import ccall unsafe "hs_corpus_stats"
  c_corpus_stats :: Ptr CorpusObj -> Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> IO ()

foreign import ccall safe "hs_search_new"
  c_search_new :: Ptr CorpusObj -> Ptr CChar -> CSize -> IO (Ptr SearchObj)

-- safe: dropping the last reference to an outdated snapshot frees its memory
foreign import ccall safe "hs_search_free"
  c_search_free :: Ptr SearchObj -> IO ()

foreign import ccall safe "hs_search_next"
  c_search_next :: Ptr SearchObj -> Ptr (Ptr Word8) -> Ptr CSize -> Ptr Word64 -> IO CInt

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
  | SearchPending               -- See Note [Search budget] in backend/core/src/lib.rs
  | SearchDone
  | SearchError !Text

-- The semaphore limits how many searches run in Rust at once.
-- See Note [Search limits]
withSearch :: QSem -> Corpus -> String -> (IO SearchStep -> IO a) -> IO a
withSearch slots (Corpus corpus) search_pattern k =
  bracket
    (withSlot (withUtf8 search_pattern (c_search_new corpus)))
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
            0 -> return SearchDone
            1 -> do
              (file_json, size) <- read_out
              SearchFile file_json size . fromIntegral <$> peek p_matches
            2 -> return SearchPending
            _ -> SearchError . fst <$> read_out
    k next
  where
    withSlot :: IO b -> IO b
    withSlot = bracket_ (waitQSem slots) (signalQSem slots)
    castCChar :: Ptr Word8 -> Ptr CChar
    castCChar = castPtr

--------------------------------------------------------------------------------

searchCorpus :: QSem -> Corpus -> String -> SourceT IO Text
searchCorpus slots corpus search_pattern
  | length search_pattern > maxPatternLength = -- See Note [Search limits]
      source [jsonEncodeErr (Text.pack ("The query is longer than " ++ show maxPatternLength ++ " characters"))]
  | otherwise =
  SourceT $ \k ->
  withSearch slots corpus search_pattern $ \next -> do
  start <- getMonotonicTime
  let time_limit = fromIntegral searchTimeLimit
      timed_out = jsonEncodeErr (Text.pack ("The search took longer than " ++ show searchTimeLimit ++ " seconds"))
      go sent total = Effect $ do
        elapsed <- secondsSince start
        if elapsed >= time_limit then return (Yield timed_out Stop) else do
          step <- next
          case step of
            SearchPending -> return (go sent total)
            SearchDone -> return (Yield (jsonEncodeSummary total) Stop)
            SearchError err -> return (Yield (jsonEncodeErr err) Stop)
            SearchFile file_json size matches -> do
              let sent' = sent + size
              elapsed' <- secondsSince start
              -- See Note [Rate limiting]; don't sleep past the time limit.
              sleepSeconds (min (throttle elapsed' sent') (time_limit - elapsed'))
              return (Yield file_json (go sent' (total + matches)))
  k (go 0 0)

-- See Note [Search limits]
maxPatternLength, searchTimeLimit :: Int
maxPatternLength = 1000 -- characters
searchTimeLimit = 120   -- seconds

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

hackageSearchServer :: Config -> QSem -> Corpus -> Server HackageSearchAPI
hackageSearchServer config slots corpus =
  serveMetrics :<|> searchH :<|> viewfileH :<|> frontendH
  where
    searchH q = return (searchCorpus slots corpus q)
    viewfileH q = do
      mResult <- liftIO (viewFile config q)
      case mResult of
        Nothing -> throwError err400
        Just r -> return r
    frontendH = serveDirectoryFileServer (configFrontEndPath config)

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
Rust core. The corpus is loaded before the server starts accepting requests,
and then a background thread polls the manifest and updates the corpus
whenever the downloader changes it. Only new packages are read from disk on an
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

-- Returns the package ids the corpus is in sync with.
refreshCorpus :: Config -> Corpus -> [String] -> IO [String]
refreshCorpus config corpus loaded_ids =
  handle on_error $ do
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
    on_error :: IOException -> IO [String]
    on_error e = do
      logMsg ("Could not read the manifest: " ++ show e)
      return loaded_ids

watchManifest :: Config -> Corpus -> [String] -> IO ()
watchManifest config corpus loaded_ids = do
  threadDelay manifestPollInterval
  loaded_ids' <- refreshCorpus config corpus loaded_ids
  watchManifest config corpus loaded_ids'

logMsg :: String -> IO ()
logMsg = hPutStrLn stderr

jsonEncodeErr :: Text -> Text
jsonEncodeErr err =
  jsonEncodingToText $
  JSON.pairs $
    JSON.pairStr "type" (JSON.toEncoding "error") <>
    JSON.pairStr "message" (JSON.toEncoding err)

jsonEncodeSummary :: Int -> Text
jsonEncodeSummary matches =
  jsonEncodingToText $
  JSON.pairs $
    JSON.pairStr "type" (JSON.toEncoding "summary") <>
    JSON.pairStr "matches" (JSON.toEncoding matches)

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
  pure Config{configBindTarget, configHackagePath, configFrontEndPath}

main :: IO ()
main = do
  register ghcMetrics
  config@Config{configBindTarget} <-
    Opt.execParser $
      Opt.info (configOptP <**> Opt.helper)
        (Opt.fullDesc <> Opt.header "Hackage Search")
  corpus <- newCorpus
  loaded_ids <- refreshCorpus config corpus []  -- See Note [Corpus refresh]
  slots <- newQSem =<< getNumCapabilities -- See Note [Search limits]
  mtrs <- register $ meters hackageSearchAPI
  race_ (watchManifest config corpus loaded_ids) $
    runServer configBindTarget . monitorServant mtrs . serve hackageSearchAPI $
      hackageSearchServer config slots corpus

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
      \:target{background:#e3301b;color:white}"

lineNumbers :: [String]
lineNumbers = map show [1 :: Word ..]
