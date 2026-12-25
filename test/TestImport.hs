{-

Copyright (C) 2013 Iustin Pop

This program is free software: you can redistribute it and/or modify
it under the terms of the GNU Affero General Public License as published by
the Free Software Foundation, either version 3 of the License, or
(at your option) any later version.

This program is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU Affero General Public License for more details.

You should have received a copy of the GNU Affero General Public License
along with this program.  If not, see <http://www.gnu.org/licenses/>.

-}

{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns      #-}

module TestImport
    ( module TestImport
    , module X
    , module TS
    ) where

import           Application                    (appMiddlewares, makeFoundation,
                                                 shutdownApp,
                                                 makeLogFn, makeLogWare)
import           ClassyPrelude                  as X hiding (Handler, delete,
                                                      deleteBy)
import           Database.Persist               as X hiding (get)
import           Database.Persist.Sql           (SqlPersistM,
                                                 runSqlPersistMPool)
import           Exif                           (EExif, Exif (..), LensInfo (..),
                                                 ExifTime (..),
                                                 unknownLens)
import           Exif.EquivalentFocalLength     (EquivalentFocalLength,
                                                 equivalentFocalLength)
import           Exif.Exposure                  (ApertureStop, IsoStop,
                                                 ShutterStop, apertureStop,
                                                 isoStop, shutterStop)
import           Exif.MegapixelCount            (MegapixelQuery,
                                                 parseMegapixelQuery)
import           Foundation                     as X
import           Model                          as X
import           Repository                     (File (..), Image (..),
                                                 InodeInfo (..), MediaType (..),
                                                 PicDir (..), RepoDirs,
                                                 RepoStatus (..),
                                                 Repository (..),
                                                 buildGroupExif, buildTimeSort,
                                                 computeImagesStats,
                                                 computeRepoStats, dayYear,
                                                 epochDate, folderDaySpan,
                                                 mkImage,
                                                 repoDirs, repoGlobalExif,
                                                 setRepoDirs, setRepoExif,
                                                 startupRepository)
import           Repository.Build               (addDirToRepo,
                                                 buildFolderFromInodes,
                                                 coverCandidates,
                                                 finishFolder, folderHint,
                                                 hintMinPics)
import           Repository.Scan                (launchScanFileSystem, scanAll,
                                                 waitForScan)
import           Repository.State               (Ctx, getRepo,
                                                 initContext)
import           Test.Hspec                     as X
import           Test.Hspec.Expectations.Lifted as THL (shouldSatisfy)
import           Test.Hspec.QuickCheck          as X
import           Test.QuickCheck                (Gen, arbitrary, choose,
                                                 elements, frequency, oneof,
                                                 vectorOf)
import           Types                          as X
import           Yesod.Auth                     as X
import           Yesod.Core                     (ToContent (..))
import           Yesod.Core.Unsafe              (fakeHandlerGetLogger)
import           Yesod.Default.Config2          (loadYamlSettings,
                                                 makeYesodLogger, useEnv)
import           Yesod.Test                     as X
import           Yesod.Test.Internal.SIO        (getSIO, putSIO)
import           Utils.Notices                  (Notice, noticesJson)
import           Utils.Timestamp                (Timestamp (..))

import qualified Control.Exception              as E
import           Data.Aeson                     (Object, Value (..))
import qualified Data.Aeson.KeyMap              as KeyMap
import qualified Data.ByteString                as BS
import qualified Data.ByteString.Char8          as BS8
import qualified Data.Char                      as Char
import           Data.Bits                      (xor)
import qualified Data.Store
import           Data.Default
import           Data.Either
import qualified Data.Map                       as Map
import qualified Data.Set                       as Set
import qualified Data.Text                      as Text
import           Data.Text.Arbitrary            ()
import           Data.Text.Short                (ShortText)
import           Data.Time                      (LocalTime (..),
                                                 ZonedTime (..),
                                                 midnight,
                                                 utc)
import qualified Data.Text.Short                as TS
import           Formatting
import           Network.Wai.Test               (SResponse (..))
import           Data.Time.Clock.POSIX          (POSIXTime)
import qualified System.Posix.Files             as Files
import           System.Posix.Types             (FileOffset)
import           Control.Concurrent.STM.TSem    (waitTSem)
import           GHC.Conc                       (BlockReason (..),
                                                 ThreadId, ThreadStatus (..),
                                                 threadStatus, yield)
import           Settings                       (AppSettings (..),
                                                 newRenderToolLimits,
                                                 newScanToolLimits)
import           System.Directory               (createDirectory,
                                                 createDirectoryIfMissing,
                                                 findExecutable,
                                                 removeDirectoryRecursive)
import           System.FilePath                (takeDirectory)
import           System.IO.Temp
import           System.Log.FastLogger          (defaultBufSize,
                                                 newStdoutLoggerSet,
                                                 rmLoggerSet)
import           System.Process.Typed           (ExitCode (..), proc,
                                                 readProcess)
import           Data.ByteString.Builder        (toLazyByteString)
import           Yesod.Core.Types               (Content (..),
                                                 ErrorResponse (..),
                                                 HandlerContents (..),
                                                 HandlerData (..),
                                                 HandlerFor (..),
                                                 YesodRequest (..),
                                                 loggerSet)
import           Text.HTML.DOM                  (parseLBS)
import           Text.XML.Cursor                (attribute, fromDocument)

-- Helper functions for running tests.

runDB :: SqlPersistM a -> YesodExample App a
runDB query = do
    pool <- fmap appConnPool getTestYesod
    liftIO $ runSqlPersistMPool query pool

runHandler :: Handler a -> YesodExample App a
runHandler handler = do
    app <- getTestYesod
    fakeHandlerGetLogger appLogger app handler

-- | Runs a handler outside of a request, as 'runHandler', so as an
-- anonymous user (without access to storage paths, see
-- 'hasAccessToStoragePaths'), but with the given GET parameters.
--
-- It returns how the handler stopped early (e.g. with a redirect or
-- an error), if it did.
--
-- This skips the authorization of the route (see 'isAuthorized'): the
-- tests aren't built with the @public-site@ flag, so all routes need
-- logging in, but on a public site anonymous users can reach most of
-- them, and only the handlers' own checks apply.
runAnonymousHandler :: [(Text, Text)] -> Handler a
                    -> YesodExample App (Either HandlerContents a)
runAnonymousHandler params handler =
  runHandler . withGetParams $ try handler
  where withGetParams h = HandlerFor $ \hd ->
          let req = handlerRequest hd
          in unHandlerFor h hd { handlerRequest = req { reqGetParams = params } }

-- | Whether a handler run by 'runAnonymousHandler' was refused (403),
-- with a message containing the given text.
isPermissionDenied :: Text -> Either HandlerContents a -> Bool
isPermissionDenied txt (Left (HCError (PermissionDenied msg))) =
  txt `isInfixOf` msg
isPermissionDenied _ _ = False

-- | The page rendered by a handler run by 'runAnonymousHandler',
-- failing if it stopped early.
anonymousPage :: (ToContent c) => [(Text, Text)] -> Handler c
              -> YesodExample App Text
anonymousPage params handler =
  runAnonymousHandler params handler >>= \case
    Right c  -> liftIO . contentText $ toContent c
    Left err -> liftIO . throwIO . userError $ "Handler failed: " <> show err
  where contentText (ContentBuilder b _)    =
          return . decodeUtf8 . toStrict $ toLazyByteString b
        contentText (ContentDontEvaluate c) = contentText c
        contentText _                       =
          throwIO $ userError "Handler returned a stream or a file"

{-# ANN ignoringIOErrors ("HLint: ignore Evaluate"::String) #-}
-- | Adapted from temporary's code.
ignoringIOErrors :: IO () -> IO ()
ignoringIOErrors ioe =
  ioe `E.catch` (\e -> const (return ()) (e :: IOException))

-- | Loads the test settings.
loadSettings :: IO AppSettings
loadSettings =
  loadYamlSettings
    ["config/test-settings.yml"]
    []
    useEnv

-- | Creates needed dir paths in the config.
updateConfig :: FilePath -> AppSettings -> IO Config
updateConfig tempDir (appConfig -> config) = do
  let inTemp = (tempDir </>)
      rawDir = inTemp "raw"
      jpgDir = inTemp "jpg"
      cache  = inTemp "cache"
  createDirectory rawDir
  createDirectory jpgDir
  createDirectory cache
  return config { cfgCacheDir = cache
                , cfgSourceDirs = [rawDir]
                , cfgOutputDirs = [jpgDir]
                }

-- | Updates settings with valid config.
updateSettings :: FilePath -> AppSettings -> IO AppSettings
updateSettings tempDir settings = do
  config <- updateConfig tempDir settings
  return settings { appConfig = config }

-- Simple, plain temp dir definitions.

-- | Creates and returns a temporary directory.
setTempDir :: IO FilePath
setTempDir = do
  rootTempDir <- getCanonicalTemporaryDirectory
  createTempDirectory rootTempDir "corydalis-test"

-- | Cleans up a temporary directory.
cleanupTempDir :: FilePath -> IO ()
cleanupTempDir  = ignoringIOErrors . removeDirectoryRecursive

withTempDir :: SpecWith FilePath -> Spec
withTempDir = around (bracket setTempDir cleanupTempDir)

-- Config spec definitions.

-- | Builds and returns a valid config.
openTempConfig :: AppSettings -> IO (FilePath, Config)
openTempConfig settings = do
  tempDir <- setTempDir
  config <- updateConfig tempDir settings
  return (tempDir, config)

-- | Runs an action with a temporary context.
withConfig' :: (Config -> IO ()) -> IO ()
withConfig' action = do
  settings <- loadSettings
  bracket (openTempConfig settings) (cleanupTempDir . fst) (action . snd)

-- | Spec definition for with context.
withConfig :: SpecWith Config -> Spec
withConfig = around withConfig'

-- Context spec definitions.

-- | Runs an action with the application's log function (see
-- 'makeLogFn'), logging to standard output, as the application does.
withTestLogFn :: AppSettings -> (LogFn -> IO a) -> IO a
withTestLogFn settings action =
  bracket (newStdoutLoggerSet defaultBufSize >>= makeYesodLogger)
          -- Removing the logger set also flushes it.
          (rmLoggerSet . loggerSet)
          (action . makeLogFn (appLogLevel settings))

-- | Creates a context, with the configured tool limits.
newTestContext :: AppSettings -> Config -> LogFn -> STM Ctx
newTestContext settings config logfn = do
  renderTools <- newRenderToolLimits settings
  scanTools <- newScanToolLimits settings
  initContext config logfn renderTools scanTools (appSearchCacheSize settings)

-- | Builds and returns a valid context.
openTempContext :: AppSettings -> LogFn -> IO (FilePath, Ctx)
openTempContext settings logfn = do
  tempDir <- setTempDir
  config <- updateConfig tempDir settings
  ctx <- atomically $ newTestContext settings config logfn
  launchScanFileSystem ctx
  _ <- waitForScan ctx
  return (tempDir, ctx)

-- | Runs an action with a temporary context.
withContext' :: (Ctx -> IO ()) -> IO ()
withContext' action = do
  settings <- loadSettings
  withTestLogFn settings $ \logfn ->
    bracket (openTempContext settings logfn) (cleanupTempDir . fst) (action . snd)

-- | Spec definition for with context.
withContext :: SpecWith Ctx -> Spec
withContext = around withContext'

openUnscannedContext :: AppSettings -> LogFn -> IO (FilePath, Ctx)
openUnscannedContext settings logfn = do
  tempDir <- setTempDir
  config <- updateConfig tempDir settings
  ctx <- atomically $ newTestContext settings config logfn
  return (tempDir, ctx)

withUnscannedContext' :: (Ctx -> IO ()) -> IO ()
withUnscannedContext' action = do
  settings <- loadSettings
  withTestLogFn settings $ \logfn ->
    bracket (openUnscannedContext settings logfn) (cleanupTempDir . fst) (action . snd)

withUnscannedContext :: SpecWith Ctx -> Spec
withUnscannedContext = around withUnscannedContext'

-- App spec definitions.

-- | Builds and returns a valid app.
--
-- The initial scan of the (empty) repository is run to completion first:
-- the app otherwise starts it on the first request that needs the
-- repository, and doesn't wait for it, so the pages would show the
-- repository in whatever state the scan reached (starting, scanning,
-- finished), and the scan could overwrite changes made by the tests
-- (e.g. 'injectImages'). Tests that need another state set it
-- explicitly.
openTempApp :: IO (FilePath, TestApp App)
openTempApp = openTempAppWith id

-- | Builds and returns a valid app, with changed settings.
openTempAppWith :: (AppSettings -> AppSettings) -> IO (FilePath, TestApp App)
openTempAppWith change = openTempAppChanged change id

-- | Builds and returns a valid app, with changed settings, and changed
-- once built (e.g. its time zone's warning, which comes from the
-- environment).
openTempAppChanged :: (AppSettings -> AppSettings) -> (App -> App)
                   -> IO (FilePath, TestApp App)
openTempAppChanged change changeApp = do
  tempDir <- setTempDir
  settings <- change <$> (loadSettings >>= updateSettings tempDir)
  foundation <- changeApp <$> makeFoundation settings
  let ctx = appContext foundation
  _ <- scanAll ctx
  repo <- waitForScan ctx
  case repoStatus repo of
    RepoFinished {} -> return ()
    status          -> E.throwIO . userError $ "The initial scan failed: " ++ show status
  logWare <- liftIO $ makeLogWare foundation
  return (tempDir, (foundation, logWare . appMiddlewares settings))

-- | Stops a temporary app (releasing its lock on the cache directory,
-- see 'shutdownApp'), and removes its directory.
closeTempApp :: (FilePath, TestApp App) -> IO ()
closeTempApp (tempDir, (foundation, _)) = do
  shutdownApp foundation
  cleanupTempDir tempDir

-- | Runs an action with a temporary app.
withApp' :: (TestApp App -> IO ())  -> IO ()
withApp' action = bracket openTempApp closeTempApp (action . snd)

-- | Spec definition for with app.
withApp :: SpecWith (TestApp App) -> Spec
withApp = around withApp'

-- | Spec definition for with app, with changed settings.
withAppSettings :: (AppSettings -> AppSettings) -> SpecWith (TestApp App)
                -> Spec
withAppSettings change =
  around $ bracket (openTempAppWith change) closeTempApp . (. snd)

-- | Spec definition for with app, changed once built (see
-- 'openTempAppChanged').
withAppChanged :: (App -> App) -> SpecWith (TestApp App) -> Spec
withAppChanged changeApp =
  around $ bracket (openTempAppChanged id changeApp) closeTempApp . (. snd)

-- | Spec definition for with app, whose scans build no previews.
--
-- A scan builds the previews of all the pictures it finds, running
-- ImageMagick for each preview size; the test pictures are empty
-- files, so each of these runs fails, and the next scan tries again.
-- For tests that scan folders of many pictures (e.g. 'manyFiles'),
-- this takes most of their time, and they don't look at the previews.
-- Only the automatic sizes are emptied: the pictures' grids then offer
-- no choice of preview sizes, and previews are still built when
-- requested. It isn't the default, as some tests check the previews a
-- scan builds, or the sizes the grids offer.
withAppWithoutPreviews :: SpecWith (TestApp App) -> Spec
withAppWithoutPreviews =
  withAppSettings $ \settings ->
    let config = appConfig settings
    in settings { appConfig = config { cfgAutoImageSizes = Set.empty } }

-- Helper test functions

-- | Fails the test if exiftool is not installed.
--
-- Corydalis cannot work without exiftool, so the tests require it too,
-- rather than being skipped and silently giving less coverage.
requireExifTool :: IO ()
requireExifTool =
  findExecutable "exiftool" >>=
    maybe (expectationFailure "exiftool is required for running the tests")
          (const (return ()))

-- | Fails the test if ImageMagick's convert is not installed.
--
-- As for exiftool, previews cannot be built without it, so the tests
-- for building them are not skipped.
requireConvert :: IO ()
requireConvert =
  findExecutable "convert" >>=
    maybe (expectationFailure "ImageMagick (convert) is required for running the tests")
          (const (return ()))

-- | Fails the test if ImageMagick can't write and read back a HEIC
-- image.
--
-- The tests create HEIC images, which needs libheif's HEVC encoder as
-- well as its decoder; on recent Debian and Ubuntu releases, these are
-- separate packages. (@convert -list format@ shows HEIC as readable
-- even without the decoder, so this tries both.)
requireHeic :: IO ()
requireHeic = X.withSystemTempDirectory "heic" $ \dir -> do
  let path = "heic:" ++ dir </> "test.heic"
      run args = (\(code, _, _) -> code == ExitSuccess) <$>
                   readProcess (proc "convert" args)
  written <- run ["-size", "64x64", "xc:red", path]
  readBack <- if written then run [path, "info:"] else return False
  unless readBack $
    expectationFailure "ImageMagick must write and read HEIC images for running the tests \
                       \(on recent Debian/Ubuntu releases: libheif-plugin-libde265 and \
                       \libheif-plugin-x265)"

-- | Fails the test if ffmpeg is not installed.
--
-- Corydalis works without it, but the tests for extracting movie frames
-- need it, and are not skipped.
requireFfmpeg :: IO ()
requireFfmpeg =
  findExecutable "ffmpeg" >>=
    maybe (expectationFailure "ffmpeg is required for running the tests")
          (const (return ()))

-- | Authenticate as a user. This relies on the `auth-dummy-login: true` flag
-- being set in test-settings.yaml, which enables dummy authentication in
-- Foundation.hs
authenticateAs :: Entity User -> YesodExample App ()
authenticateAs (Entity _ u) = do
    -- Needed in order to get a CSRF token.
    get $ AuthR LoginR
    token <- pageCsrfToken
    request $ do
        setMethod "POST"
        addPostParam "ident" $ userName u
        setUrl $ AuthR $ PluginR "dummy" []
        addCsrfHeader token

-- | Returns the redirect target of the last response, as given (an
-- absolute URL; 'getLocation' only handles paths).
responseLocation :: YesodExample App (Maybe ByteString)
responseLocation = withResponse $ \response ->
  return $ lookup "Location" $ simpleHeaders response

-- | Tool limits for the tests (see 'ToolLimits'), the same as the
-- application's.
testToolLimits :: IO ToolLimits
testToolLimits = atomically $ newToolLimits defaultToolSlots defaultRenderToolTimeout

-- | Waits until the given thread is blocked for the given reason,
-- failing if it finishes first. There is a last resort time limit, in
-- case it never blocks.
waitUntilBlocked :: BlockReason -> ThreadId -> IO ()
waitUntilBlocked reason tid =
  timeout lastResort loop >>=
    maybe (expectationFailure "The thread never blocked") return
  where loop = do
          status <- threadStatus tid
          case status of
            ThreadBlocked r | r == reason -> return ()
            ThreadFinished -> expectationFailure "The thread didn't block"
            ThreadDied -> expectationFailure "The thread didn't block"
            _ -> yield >> loop

-- | Waits until the given thread is blocked in STM, e.g. waiting for a
-- tool slot (see 'withToolSlot'), failing if it finishes first. There
-- is a last resort time limit, in case it never blocks.
waitUntilBlockedInSTM :: ThreadId -> IO ()
waitUntilBlockedInSTM = waitUntilBlocked BlockedOnSTM

-- | Counts the free slots of the given tool limits, taking them all.
takeFreeSlots :: ToolLimits -> IO Int
takeFreeSlots tools = go 0
  where go n = do
          taken <- atomically $
            (waitTSem (tlSlots tools) >> return True) `orElse` return False
          if taken then go (n + 1 :: Int) else return n

-- | Returns the CSRF token from the meta tag of the last page, as the
-- frontend code does.
pageCsrfToken :: YesodExample App Text
pageCsrfToken = do
  metas <- htmlQuery "meta[name=csrf-token]"
  case concatMap (attribute "content" . fromDocument . parseLBS) metas of
    [token] -> return token
    found   -> liftIO $ E.throwIO $ userError $
                 "Expected one csrf-token meta tag, got: " ++ show found

-- | Checks the notices of the last page (see "Utils.Notices"), as its
-- script gets them.
checkPageNotices :: HasCallStack => [Notice] -> YesodExample App ()
checkPageNotices expected = do
  containers <- htmlQuery "#toast-container"
  case concatMap (attribute "data-notices" . fromDocument . parseLBS) containers of
    [notices] -> liftIO $ notices `shouldBe` noticesJson expected
    found     -> liftIO $ E.throwIO $ userError $
                   "Expected one toast container, got: " ++ show found

-- | Checks what the search boxes of the last page are filled with:
-- the text of each box that has one, the empty text included.
checkSearchBoxes :: HasCallStack => [Text] -> YesodExample App ()
checkSearchBoxes expected = do
  boxes <- htmlQuery "form[action$=/search] input[name=q]"
  liftIO $ concatMap (attribute "value" . fromDocument . parseLBS) boxes
    `shouldBe` expected

-- | Asks for a part of a page, as a script does (see
-- 'Handler.Utils.partReply').
requestPart :: Route App -> [(Text, Text)] -> YesodExample App ()
requestPart route params = request $ do
  setUrl (route, params)
  addRequestHeader ("Accept", "application/json")

-- | Gets a part of a page, as a script does, and returns the fields of
-- the reply. The part's HTML then takes the place of the reply's body,
-- so that the checks of a page's HTML apply to it: inside an element, as
-- it will be in the page, since a query finds only what is inside of the
-- outermost one.
getPart :: HasCallStack => Route App -> [(Text, Text)]
        -> YesodExample App Object
getPart route params = do
  requestPart route params
  statusIs 200
  fields <- requireJSONResponse
  html <- case KeyMap.lookup "html" fields of
    Just (String html) -> return html
    _ -> liftIO . E.throwIO . userError $
           "The reply has no HTML: " ++ show fields
  let body = fromStrict . encodeUtf8 $ "<main>" <> html <> "</main>"
      showPart r = r { simpleBody = body }
  state <- getSIO
  putSIO state { yedResponse = showPart <$> yedResponse state }
  return fields

-- | Sends the CSRF token as a header, as the frontend code does.
addCsrfHeader :: Text -> RequestBuilder App ()
addCsrfHeader = addRequestHeader . (,) "X-XSRF-TOKEN" . encodeUtf8

-- | Performs a request, sending the CSRF token from the last page.
performWithToken :: ByteString -> Route App -> YesodExample App ()
performWithToken method route = do
  token <- pageCsrfToken
  request $ do
    setMethod method
    setUrl route
    addCsrfHeader token

-- | Create a user.
createUser :: Text -> YesodExample App (Entity User)
createUser ident =
    runDB $ insertEntity User
        { userName = ident
        , userPassword = Nothing
        , userDeleted = False
        , userGeneration = 0
        }

login :: YesodExample App ()
login = checkLoginIs 200 HomeR

checkLoginSuccessful :: Route App -> YesodExample App ()
checkLoginSuccessful = checkLoginIs 200

checkLoginIs :: Int -> Route App -> YesodExample App ()
checkLoginIs result route = do
      userEntity <- createUser "foo"
      authenticateAs userEntity

      get route
      statusIs result

checkRouteIs :: Route App -> Int -> YesodExample App ()
checkRouteIs route result = do
     get route
     statusIs result

checkRouteIsWithParams :: Route App -> [(Text, Text)] -> Int -> YesodExample App ()
checkRouteIsWithParams route params result = do
     request $ do
       setMethod "GET"
       setUrl route
       mapM_ (uncurry addGetParam) params
     statusIs result

checkRoute :: Route App -> YesodExample App ()
checkRoute = (`checkRouteIs` 200)

checkNotFound :: Route App -> YesodExample App ()
checkNotFound = (`checkRouteIs` 404)

-- | Checks where the previous and next buttons of the page lead (see
-- 'Handler.Widgets.prevNextLinks'), within the given selector: each
-- to the address that ends as given, or nowhere, as a disabled
-- button. The two are told apart by their carets.
prevNextLeadTo :: Text -> Maybe Text -> Maybe Text -> YesodExample App ()
prevNextLeadTo buttons toPrevious toNext = do
  leads "left" toPrevious
  leads "right" toNext
  where
    leads :: Text -> Maybe Text -> YesodExample App ()
    leads side (Just address) =
      htmlCount (buttons <> " a[href$=" <> address <> "] .fa-caret-" <> side) 1
    leads side Nothing =
      htmlCount (buttons <> " button[disabled] .fa-caret-" <> side) 1

checkRedirect :: YesodExample App ()
checkRedirect = do
    redir <- followRedirect
    redir `THL.shouldSatisfy` isRight

followRedirectOK :: YesodExample App ()
followRedirectOK = do
    statusIs 303
    checkRedirect
    statusIs 200

-- Picture mocking functions
mkSym :: Text -> SymbolizedItem
mkSym = mkSymbolizedItem

mkInode :: FilePath -> InodeInfo
mkInode name = InodeInfo
  { inodeName = name
  , inodeDirs = []
  , inodeIsDir = False
  , inodeMTime = Timestamp 0
  , inodeCTime = Timestamp 0
  , inodeSize = 0
  }

touchFile :: FilePath -> IO ()
touchFile path = do
  createDirectoryIfMissing True (takeDirectory path)
  BS8.writeFile path ""

simpleFile :: Text -> File
simpleFile filename =
  File { fileName = TS.fromText filename, fileCTime = Timestamp 0, fileMTime = Timestamp 0, fileSize = 0, fileParent = mkSym "test", fileDirs = mkSym "", fileExif = def }

-- | Generates a picture that only hos untracked (orphaned) elements.
simpleUntrackedImage :: Config -> Text -> Text -> Image
simpleUntrackedImage config (TS.fromText -> parent) name =
  let untracked = simpleFile (sformat (stext % ".other") name)
  in mkImage config (ImageName (TS.fromText name)) parent Nothing Nothing []
             Nothing [] [untracked] Nothing MediaImage def

-- | A simple unprocessed (raw) image, whose raw file has the given exif
-- information (as changes to the default one).
--
-- The exif information is set on the raw file, since the image's own
-- is derived from its files (by 'mkImage', and again when
-- 'injectImages' adds more images to the same folder), so a direct
-- change would be lost.
exifImage :: Config -> Text -> Text -> (Exif -> Exif) -> Image
exifImage config parent name change =
  let raw = File { fileName = TS.fromText (name <> ".nef"), fileCTime = Timestamp 0
                 , fileMTime = Timestamp 0, fileSize = 0, fileParent = mkSym parent
                 , fileDirs = mkSym "", fileExif = change def }
  in mkImage config (ImageName (TS.fromText name)) (TS.fromText parent)
             (Just raw) Nothing [] Nothing [] [] Nothing MediaImage def

-- | An exif time with its zone, as the file of a camera that writes
-- one gives it.
zonedExifTime :: ZonedTime -> ExifTime
zonedExifTime (ZonedTime local zone) = ExifTime local (Just zone)

-- | The exif time of midnight (UTC) on the given date.
exifDate :: Integer -> Int -> Int -> ExifTime
exifDate y m d = zonedExifTime (ZonedTime (LocalTime (fromGregorian y m d) midnight) utc)

simpleRawImage :: Config -> Image
simpleRawImage config =
  let f = File { fileName = "a.nef", fileCTime = Timestamp 0, fileMTime = Timestamp 0, fileSize = 0, fileParent = mkSym "test", fileDirs = mkSym "", fileExif = def }
  in mkImage config "a" "test" (Just f) Nothing []
             Nothing [] [] Nothing MediaImage def

mkRepository :: RepoDirs -> Repository
mkRepository dirs =
  setRepoExif (repoGlobalExif dirs) . setRepoDirs dirs $
    startupRepository { repoStats = computeRepoStats dirs }

-- | The directories of a folder named "f", built as a scan does, from
-- the files (name and size) of its source and output directories,
-- without exif.
compositeDirs :: Config -> [[(FilePath, FileOffset)]] -> [[(FilePath, FileOffset)]] -> [PicDir]
compositeDirs = compositeDirsWith Map.empty

-- | As 'compositeDirs', with the exif of the files named in the cache.
compositeDirsWith :: Map Text EExif -> Config -> [[(FilePath, FileOffset)]] -> [[(FilePath, FileOffset)]] -> [PicDir]
compositeDirsWith cache config srcs outs =
  let mk isSrc i files =
        buildFolderFromInodes config "f"
          ((if isSrc then "/src" else "/out") <> show (i :: Int) <> "/f") isSrc
          (map (\(n, size) -> (mkInode n) { inodeSize = size }) files) cache Unreviewed
  in zipWith (mk True) [1..] srcs ++ zipWith (mk False) [1..] outs

-- | The finished folder "f" (see 'compositeDirs').
compositeFolder :: Config -> [[(FilePath, FileOffset)]] -> [[(FilePath, FileOffset)]] -> PicDir
compositeFolder = compositeFolderWith Map.empty

-- | The finished folder "f" (see 'compositeDirsWith').
compositeFolderWith :: Map Text EExif -> Config -> [[(FilePath, FileOffset)]] -> [[(FilePath, FileOffset)]] -> PicDir
compositeFolderWith cache config srcs outs =
  finishFolder $ foldl' (flip (addDirToRepo config)) Map.empty (compositeDirsWith cache config srcs outs) Map.! "f"

-- | A finished folder "f" whose files have different exif: images
-- merged from a raw, a sidecar and JPEGs in two output directories, a
-- master movie with another movie, a composite image with dated
-- components, and an untracked file.
mixedExifFolder :: Config -> PicDir
mixedExifFolder config =
  let dated y m d f = Right (f (datedExif y m d))
      cache = Map.fromList
        [ ("a.nef", dated 2024 6 2 $ \e -> e { exifCamera = Just (mkSym "NefCam")
                                             , exifCity = Just (mkSym "C1") })
        , ("a.xmp", Right def { exifPeople = Set.fromList [mkSym "P"] })
        , ("a.jpg", dated 2024 6 3 $ \e -> e { exifCity = Just (mkSym "C2")
                                             , exifKeywords = Set.fromList [mkSym "K1"] })
        , ("a.jpeg", Right def { exifKeywords = Set.fromList [mkSym "K2"]
                               , exifCamera = Just (mkSym "JpegCam") })
        , ("b.mov", dated 2024 6 4 id)
        , ("b.mp4", dated 2024 6 5 id)
        , ("d_01.nef", dated 2024 6 1 $ \e -> e { exifCamera = Just (mkSym "Cam") })
        , ("d_02.nef", dated 2024 6 6 id)
        , ("d_01-02.jpg", Right def { exifPeople = Set.fromList [mkSym "Q"] })
        ]
  in compositeFolderWith cache config
       [[("a.nef", 10), ("a.xmp", 1), ("b.mov", 70), ("d_01.nef", 10), ("d_02.nef", 10), ("notes.txt", 1)]]
       [[("a.jpg", 5), ("b.mp4", 60), ("d_01-02.jpg", 50)], [("a.jpeg", 5)]]

-- | A finished folder of the given name, scanned from a source
-- directory with the given files, each with its exif.
scannedFolder :: Config -> ShortText -> [(FilePath, Exif)] -> PicDir
scannedFolder config name files =
  let folder = TS.toString name
  in finishFolder $
       buildFolderFromInodes config folder ("/src/" <> folder) True
         (map (mkInode . fst) files)
         (Map.fromList [ (pack file, Right exif) | (file, exif) <- files ]) Unreviewed

-- | The exif of a picture of the given camera (its model and serial
-- number) and lens.
pictureExif :: Text -> Text -> LensInfo -> Exif
pictureExif model serial lens =
  def { exifModel = Just (mkSym model), exifSerial = Just (mkSym serial)
      , exifCamera = Just (mkSym (model <> " (#" <> serial <> ")"))
      , exifLens = lens }

-- | The lens specification of 'movieExif'.
zoomSpec :: Text
zoomSpec = "24-70mm f/2.8 E VR"

-- | The exif of a movie of the camera "Model X", as an older camera
-- writes it: without its serial number, and the lens only by its
-- specification.
movieExif :: Exif
movieExif =
  def { exifModel = Just (mkSym "Model X"), exifCamera = Just (mkSym "Model X")
      , exifLens = unknownLens { liName = mkSym zoomSpec, liSpec = mkSym zoomSpec } }

-- | A keyword as someone may spell it and still have it read: each
-- letter in either case; each dash as any run of spaces, dashes and
-- underscores, an empty one too; such a run now and then between two
-- letters as well; and white space around it.
genKeywordSpelling :: Text -> Gen Text
genKeywordSpelling keyword = do
  pieces <- forM (Text.unpack keyword) $ \c ->
    if c == '-'
      then separators
      else do
        letter <- elements [c, Char.toUpper c]
        gap <- frequency [(5, pure ""), (1, separators)]
        pure (letter : gap)
  leading <- elements ["", " ", "\t "]
  trailing <- elements ["", " ", " \t"]
  pure . Text.pack $ leading <> concat pieces <> trailing
  where
    separators = do
      n <- choose (0, 2 :: Int)
      vectorOf n (elements " -_")

-- | A keyword misspelled by one letter, in any of its spellings: one
-- of its letters dropped, or a letter added before or after one.
genNearMiss :: Text -> Gen Text
genNearMiss keyword = do
  spelling <- genKeywordSpelling keyword
  i <- elements [ i | (i, c) <- zip [0 ..] (Text.unpack spelling), Char.isAlpha c ]
  let (start, rest) = Text.splitAt i spelling
  elements [ start <> Text.drop 1 rest
           , start <> "x" <> rest
           , start <> Text.take 1 rest <> "x" <> Text.drop 1 rest ]

-- | Any text, or one of the given keywords in one of its spellings,
-- so that a property about reading keywords tries both the texts
-- that name something and the others.
genKeywordOrText :: [Text] -> Gen Text
genKeywordOrText keywords =
  oneof [arbitrary, elements keywords >>= genKeywordSpelling]

-- | A text with its white space, dashes and underscores exchanged,
-- dropped or added: the texts that a reader of keywords must read as
-- it reads the given one.
respelledKeyword :: Text -> [Text]
respelledKeyword spelled =
  [ Text.replace "-" "_" spelled, Text.replace "-" " " spelled
  , Text.replace "_" "-" spelled, Text.replace " " "" spelled
  , "\t" <> Text.replace " " "\n" spelled <> " " ]

-- | Create a minimal PicDir for testing
createTestPicDir :: ShortText -> PicDir
createTestPicDir name =
  PicDir { pdName = name
         , pdMainPath = "/test/" <> name
         , pdSecPaths = []
         , pdImages = Map.empty
         , pdTimeSort = Set.empty
         , pdUntracked = []
         , pdYear = dayYear epochDate
         , pdEndYear = dayYear epochDate
         , pdDate = epochDate
         , pdExif = def
         , pdStats = def
         , pdCoverCandidates = []
         , pdEvent = Unreviewed
         , pdEventErrors = []
         }

-- | A path as the pages show it, quoted for a shell, in HTML: in single
-- quotes, each single quote in it written as @'\\''@. Written out here
-- independently of the pages' code (@quoteMarkup@), to check it.
quotedPathHtml :: FilePath -> String
quotedPathHtml path =
  "<span class=\"shell-quoted\">&#39;" <> concatMap escape path <> "&#39;</span>"
  where escape '\'' = "&#39;\\&#39;&#39;"
        escape '<'  = "&lt;"
        escape '>'  = "&gt;"
        escape '&'  = "&amp;"
        escape '"'  = "&quot;"
        escape c    = [c]

-- | Creates a folder with (empty) files in the first output directory,
-- and rescans the repository. Returns the directory of the folder.
addScannedFolder :: ShortText -> [FilePath] -> YesodExample App FilePath
addScannedFolder name files = do
  liftIO requireExifTool
  ctx <- appContext <$> getTestYesod
  -- Folders are two levels below the base directory; the name of the
  -- intermediate level is not used.
  let dir = fromMaybe (error "No output directory")
              (headMay (cfgOutputDirs (ctxConfig ctx))) </> "2020" </>
              TS.toString name
  liftIO $ do
    -- Wait for the initial scan, so that it doesn't miss the new folder.
    _ <- waitForScan ctx
    createDirectoryIfMissing True dir
    mapM_ (\f -> writeFile (dir </> f) ("" :: ByteString)) files
    _ <- launchScanFileSystem ctx
    repo <- waitForScan ctx
    case repoStatus repo of
      RepoError err -> expectationFailure $ "The scan failed: " ++ unpack err
      _             -> return ()
  return dir

-- | The files of a folder that looks like an event by its number of
-- pictures (their names make no ranges: @pic-1@ to @pic-9@ would be
-- parts of a @pic@ composite, making fewer pictures). Each scan of them
-- tries to build their previews, unless the test runs with
-- 'withAppWithoutPreviews'.
manyFiles :: [FilePath]
manyFiles = [ "img" <> show (1000 + i) <> ".jpg" | i <- [1 .. hintMinPics] ]

-- | Checks that a folder looks like an event, so that a test of what
-- hides it can fail.
shouldLookLikeEvent :: ShortText -> YesodExample App ()
shouldLookLikeEvent name = do
  ctx <- appContext <$> getTestYesod
  repo <- liftIO $ waitForScan ctx
  liftIO $ (folderHint <$> Map.lookup name (repoDirs repo)) `shouldBe` Just (Just ManyPictures)

-- | Adds a folder with an image and the given @corydalis.yaml@.
addEventFolder :: ShortText -> ByteString -> YesodExample App FilePath
addEventFolder name = addEventFolderWith name ["a.jpg"]

-- | Adds a folder with the given files and @corydalis.yaml@.
addEventFolderWith :: ShortText -> [FilePath] -> ByteString -> YesodExample App FilePath
addEventFolderWith name files yaml = do
  dir <- addScannedFolder name files
  ctx <- appContext <$> getTestYesod
  liftIO $ do
    BS.writeFile (dir </> "corydalis.yaml") yaml
    launchScanFileSystem ctx
    void $ waitForScan ctx
  return dir

-- | The exif warning of 'problemImage', i.e. its problem.
problemWarning :: (IsString a) => a
problemWarning = "Bad format in /srv/pictures/a.nef"

-- | An image with a problem (see 'problemWarning') in its file, and so
-- in its own exif: the 'simpleRawImage', folder @test@ and name @a@.
problemImage :: Config -> Image
problemImage config =
  let img = simpleRawImage config
      warn exif = exif { exifWarning = Set.singleton problemWarning }
  in img { imgExif = warn (imgExif img)
         , imgRawPath = (\f -> f { fileExif = warn (fileExif f) }) <$> imgRawPath img }

-- | Injects the 'problemImage', once the initial scan (which would
-- replace it) is done.
injectProblemImage :: YesodExample App ()
injectProblemImage = do
  ctx <- appContext <$> getTestYesod
  _ <- liftIO $ waitForScan ctx
  injectImages [problemImage (ctxConfig ctx)]

-- | Inject images into the repository through the context
injectImages :: [Image] -> YesodExample App ()
injectImages images = do
  app <- getTestYesod
  liftIO $ atomically $ do
    let ctx = appContext app
    repo <- readTVar (ctxRepo ctx)
    let newDirs = foldl' addImageToRepo (repoDirs repo) images
        newStats = computeRepoStats newDirs
        newExif = repoGlobalExif newDirs
        newRepo = setRepoExif newExif . setRepoDirs newDirs $
                    repo { repoStats = newStats
                         , repoSerial = repoSerial repo + 1
                         }
    writeTVar (ctxRepo ctx) newRepo

-- | Changes a folder of the repository, and finishes it again.
changeFolder :: ShortText -> (PicDir -> PicDir) -> YesodExample App ()
changeFolder name change = changeFolders (Map.adjust (finishFolder . change) name)

-- | Changes the (finished) folders of the repository.
changeFolders :: (RepoDirs -> RepoDirs) -> YesodExample App ()
changeFolders change = do
  app <- getTestYesod
  liftIO . atomically $ modifyTVar' (ctxRepo (appContext app)) $ \repo ->
    let dirs = change (repoDirs repo)
    in setRepoExif (repoGlobalExif dirs) . setRepoDirs dirs $
         repo { repoStats = computeRepoStats dirs
              , repoSerial = repoSerial repo + 1
              }

-- | A folder's declaration of an event of the given kind.
declaredEvent :: EventKind -> EventCuration
declaredEvent kind =
  Tagged "/pictures/a folder/corydalis.yaml"
    Event { eventKind = kind, eventName = "An outing", eventPeople = [] }

-- | A folder's declaration that it is no event.
declaredDayToDay :: EventCuration
declaredDayToDay = DayToDay "/pictures/a folder/corydalis.yaml"

-- | Helper to add a single image to a test folder in RepoDirs
addImageToRepo :: RepoDirs -> Image -> RepoDirs
addImageToRepo dirs img =
  let folderName = imgParent img
      existingDir = Map.findWithDefault (createTestPicDir folderName) folderName dirs
      updatedImages = Map.insert (imgName img) img (pdImages existingDir)
  in Map.insert folderName (finishFolder existingDir { pdImages = updatedImages }) dirs

-- Various test utils
shouldBeLeftWithMessage :: (Show a) => Either Text a -> Text -> Expectation
shouldBeLeftWithMessage actual expected  = case actual of
  Left msg -> unless (expected `Text.isInfixOf` msg) $
    expectationFailure ("Expected Left with message: " ++ show expected ++ ", but got: " ++ show msg)
  Right val ->
    expectationFailure ("Expected Left with message: " ++ show expected ++ ", but got Right: " ++ show val)

-- * Helpers for the repository and preview tests

-- | A folder of the given images, with the values derived from them
-- (the cover candidates included), but the date and the year of
-- 'createTestPicDir' (a test sets its own); its end year is that of
-- its latest dated picture, as 'finishFolder' sets it, else the year
-- of 'createTestPicDir'. The searches by year expect the folder's
-- year to be no later than its pictures', and its end year to be its
-- year when no picture has a date: a test that sets the year keeps to
-- both.
picDirWith :: ShortText -> [Image] -> PicDir
picDirWith name images =
  let imgMap = Map.fromList [(imgName i, i) | i <- images]
      dir = (createTestPicDir name)
              { pdImages = imgMap
              , pdTimeSort = buildTimeSort imgMap
              , pdStats = computeImagesStats imgMap
              , pdExif = buildGroupExif imgMap
              , pdCoverCandidates = coverCandidates imgMap
              }
  in dir { pdEndYear = dayYear (snd (folderDaySpan dir)) }

fileSized :: Text -> FileOffset -> File
fileSized name sz = (simpleFile name) { fileSize = sz }

-- | Uses unanchored copy and range regexes (as in older sample
-- settings), which also match across directory names: these check that
-- only the file name is matched.
withUnanchoredNameRegexes :: Config -> Config
withUnanchoredNameRegexes config =
  config
    { cfgRangeRegex = fromMaybe (error "Invalid range regex") $
        mkRegex "(.*_)([0-9]+)-([0-9]+)"
    , cfgCopyRegex = fromMaybe (error "Invalid copy regex") $
        mkRegex "(.*)(-([0-9]|Edit))"
    }

-- | The names by which the field @on@ reads a month. Each month has
-- its number, its long name and its short name of three letters. May
-- has one name for both.
monthSpellings :: [(Int, [Text])]
monthSpellings = zip [1 ..]
  [ ["january", "jan"], ["february", "feb"], ["march", "mar"]
  , ["april", "apr"], ["may"], ["june", "jun"], ["july", "jul"]
  , ["august", "aug"], ["september", "sep"], ["october", "oct"]
  , ["november", "nov"], ["december", "dec"] ]

datedExif :: Integer -> Int -> Int -> Exif
datedExif y m d =
  def { exifCreateDate = Just (zonedExifTime (ZonedTime (LocalTime (fromGregorian y m d) midnight) utc)) }

sourceDir :: Ctx -> FilePath
sourceDir ctx =
  fromMaybe (error "No source directory") (headMay $ cfgSourceDirs $ ctxConfig ctx)

outputDir :: Ctx -> FilePath
outputDir ctx =
  fromMaybe (error "No output directory") (headMay $ cfgOutputDirs $ ctxConfig ctx)

jpegFile :: Ctx -> File
jpegFile ctx =
  (simpleFile "a.jpg")
    { fileParent = mkSym (pack $ outputDir ctx)
    }

insertJpeg :: Ctx -> File -> IO (Repository, Image)
insertJpeg ctx jpeg = do
  repo <- getRepo ctx
  let config = ctxConfig ctx
      img = mkImage config "a" "folder" Nothing Nothing [jpeg] Nothing [] [] Nothing MediaImage def
      dirs = addImageToRepo (repoDirs repo) img
      repo' = setRepoExif (repoGlobalExif dirs) . setRepoDirs dirs $
                repo { repoStats = computeRepoStats dirs }
  atomically $ writeTVar (ctxRepo ctx) repo'
  return (repo', img)

autoSizeList :: Ctx -> [Int]
autoSizeList = Set.toList . cfgAutoImageSizes . ctxConfig

-- | A time limit for tests that could block if they fail, so that they
-- fail instead of blocking the test suite: only a last resort, not how
-- the tests synchronise.
lastResort :: Int
lastResort = 30 * 1000000

-- | Runs convert to create a test image, without the application's
-- policy, which doesn't allow e.g. creating images from a colour.
convertTestImage :: [String] -> IO ()
convertTestImage args = do
  (code, _, err) <- readProcess (proc "convert" args)
  unless (code == ExitSuccess) $
    expectationFailure ("Failed to create test image: " ++ show err)

-- | Writes a real JPEG image, using ImageMagick.
writeRealJpeg :: FilePath -> IO ()
writeRealJpeg path = convertTestImage ["-size", "8x8", "xc:white", "jpeg:" ++ path]

-- | Writes a real JPEG image, whose exif says when it was taken
-- (@YYYY:MM:DD HH:MM:SS@), using ImageMagick and exiftool.
writeDatedJpeg :: FilePath -> String -> IO ()
writeDatedJpeg path time = do
  writeRealJpeg path
  writeTags path ["-DateTimeOriginal=" ++ time]

-- | Writes tags to a real file, given as options of exiftool.
writeTags :: FilePath -> [String] -> IO ()
writeTags path tags = do
  (code, _, err) <- readProcess $
    proc "exiftool" (["-q", "-overwrite_original"] ++ tags ++ [path])
  unless (code == ExitSuccess) $
    expectationFailure ("Failed to tag test file: " ++ show err)

-- | Writes a short movie, using ffmpeg.
writeMovie :: FilePath -> IO ()
writeMovie path = do
  (code, _, err) <- readProcess (proc "ffmpeg" ["-nostdin", "-loglevel", "error",
                                                "-f", "lavfi",
                                                "-i", "testsrc=duration=1:size=64x64:rate=1",
                                                "-c:v", "mpeg4", path])
  unless (code == ExitSuccess) $
    expectationFailure ("Failed to create test movie: " ++ show err)

-- | Writes a non-empty file, creating its directory if needed.
writeNonEmpty :: FilePath -> IO ()
writeNonEmpty path = do
  createDirectoryIfMissing True (takeDirectory path)
  writeFile path ("x" :: ByteString)

-- | Changes the format version of an encoded cache (the repository
-- cache, or a binary exif cache). The version comes after a four-byte
-- marker and its own length (an 'Int', eight bytes here), and is a
-- (20-byte) hash, so changing one of its bytes gives another version.
-- Fails if the length isn't there, so that a change to the layout
-- doesn't leave the tests corrupting something else.
otherCacheVersion :: BS.ByteString -> BS.ByteString
otherCacheVersion encoded =
  let (prefix, rest) = BS.splitAt 12 encoded
  in case BS.uncons rest of
       Just (b, rest') | BS.drop 4 prefix == versionLength ->
         prefix <> BS.cons (b `xor` 1) rest'
       _ -> error "otherCacheVersion: no format version where expected"
  where versionLength = Data.Store.encode (20 :: Int)

-- | Sets a file's access and modification times; its status-change
-- time becomes now (later than the times set in the past).
setTimes :: FilePath -> POSIXTime -> IO ()
setTimes path t = Files.setFileTimesHiRes path t t

-- | The step of an exposure setting that a test gives, which must have
-- one (see "Exif.Exposure").
exposureStep :: (Show v) => String -> (v -> Maybe a) -> v -> a
exposureStep what step v =
  fromMaybe (error ("no " ++ what ++ " step for " ++ show v)) (step v)

-- | The shutter speed of a time in seconds.
shutterAt :: Double -> ShutterStop
shutterAt = exposureStep "shutter speed" shutterStop

-- | The aperture of an f-number.
apertureAt :: Double -> ApertureStop
apertureAt = exposureStep "aperture" apertureStop

-- | The ISO step of an ISO speed.
isoAt :: Integer -> IsoStop
isoAt = exposureStep "ISO" isoStop

-- | The focal length in the 35 mm equivalent of a number of
-- millimetres.
focalAt :: Double -> EquivalentFocalLength
focalAt = exposureStep "focal length" equivalentFocalLength

-- | A megapixel count as typed in a search.
mpTyped :: Text -> MegapixelQuery
mpTyped t = either (error . unpack) id (parseMegapixelQuery t)
