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

{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Handler.FlaggedImagesSpec (spec) where

import           Control.Concurrent.STM.TSem (signalTSem, waitTSem)
import           Control.Exception         (AsyncException (..))
import qualified Control.Exception
import qualified Data.ByteString           as BS
import qualified Data.ByteString.Lazy      as BSL
import qualified Data.Text.Short           as TS
import           Network.HTTP.Types.Header
import           Network.Wai               (Middleware, responseToStream)
import           Network.Wai.Test          (simpleBody)
import           System.Directory          (removeFile)
import           System.Log.FastLogger     (fromLogStr)
import           System.Posix.Files        (createSymbolicLink)
import           System.Process.Typed      (proc, readProcessStdout_)

import           Repository                (Flags (..), Image (..),
                                            fileFullPath)
import           Settings                  (AppSettings (..))
import           TestImport

-- | Sends a flag request (PUT to flag, DELETE to remove the flag),
-- accepting the given content type, with the CSRF token of the last
-- page.
flagRequest :: ByteString -> ByteString -> Route App -> YesodExample App ()
flagRequest method kind route = do
  token <- pageCsrfToken
  request $ do
    setMethod method
    setUrl route
    addRequestHeader (hAccept, kind)
    addCsrfHeader token

deleteWithType :: ByteString -> YesodExample App ()
deleteWithType kind = do
  loginAndCheckFlagged
  flagRequest "DELETE" kind $ ImageFlagR "a" "b"

-- | Sends what a browser would for a form trying to override the method:
-- a POST with the method in the first field (as methodOverridePost
-- required), followed by the CSRF token.
postForm :: ByteString -> Maybe Text -> YesodExample App ()
postForm method token = request $ do
  setMethod "POST"
  setUrl $ ImageFlagR "a" "b"
  addRequestHeader (hReferer, "http://localhost:3000/")
  addRequestHeader (hAccept, "text/html")
  addRequestHeader (hContentType, "application/x-www-form-urlencoded")
  setRequestBody $ fromStrict $ "_method=" <> method <>
    maybe "" (("&_token=" <>) . encodeUtf8) token

loginAndCheckFlagged :: YesodExample App ()
loginAndCheckFlagged = do
  login
  checkRoute FlaggedImagesR
  bodyContains "0 flagged images"

-- | The user that 'login' logs in.
loggedInUser :: YesodExample App (Entity User)
loggedInUser = runDB (getBy $ UniqueUser "foo") >>=
  maybe (error "Not logged in") return

-- | The folder of the pictures that the tests download.
trip :: ShortText
trip = "2020-01-01-trip"

-- | Logs in, with three pictures in a folder: @a@ is flagged by the
-- user and by another one, @b@ by the other one only, and @c@ by nobody.
-- Returns the directory of the pictures.
flaggedPictures :: YesodExample App FilePath
flaggedPictures = do
  dir <- addScannedFolder trip ["a.jpg", "b.jpg", "c.jpg"]
  liftIO . forM_ ["a", "b", "c"] $ \name ->
    writeFile (dir </> name <> ".jpg") $ "picture " <> encodeUtf8 (pack name)
  login
  Entity me _ <- loggedInUser
  Entity bar _ <- createUser "bar"
  runDB $ insertMany_ [ FlaggedImage trip "a" me, FlaggedImage trip "a" bar
                      , FlaggedImage trip "b" bar ]
  return dir

-- | Downloads the flagged images, as the page's button does.
download :: FlagScope -> YesodExample App ()
download scope = do
  checkRoute FlaggedImagesR
  performWithToken "POST" $ FlaggedArchiveR scope

-- | Checks that the reply is a zip with these files.
zipShouldHave :: HasCallStack => [(Text, ByteString)] -> YesodExample App ()
zipShouldHave files = do
  statusIs 200
  zipped <- maybe "" simpleBody <$> getResponse
  liftIO . withSystemTempDirectory "corydalis-zip" $ \dir -> do
    let path = dir </> "test.zip"
        runUnzip args = toStrict <$> readProcessStdout_ (proc "unzip" args)
    BSL.writeFile path zipped
    names <- lines . decodeUtf8 <$> runUnzip ["-Z1", path]
    names `shouldBe` map fst files
    forM_ files $ \(name, content) ->
      runUnzip ["-p", path, unpack name] `shouldReturn` content

-- | Checks that a download was refused, with the flagged images page and
-- a text that has the reason.
refusedWith :: HasCallStack => Int -> String -> YesodExample App ()
refusedWith code reason = do
  statusIs code
  bodyContains reason
  htmlCount "#imagelist" 1

-- | How 'breakOff' ends a download: whether there was a free place for
-- another one at that moment.
newtype BrokenOff = BrokenOff Bool
  deriving (Eq, Show)

instance Exception BrokenOff

-- | Whether another download could start now.
hasFreeSlot :: MonadIO m => App -> m Bool
hasFreeSlot app = atomically $
  (True <$ (waitTSem slots >> signalTSem slots)) `orElse` return False
  where slots = appDownloads app

-- | Breaks off the zip downloads at their first piece, as when the
-- browser goes away.
breakOff :: App -> Middleware
breakOff app next req respond = next req $ \response -> do
  let (_, headers, withBody) = responseToStream response
      stop _ = hasFreeSlot app >>= throwIO . BrokenOff
  when (lookup hContentType headers == Just "application/zip") $
    withBody $ \body -> body stop (return ())
  respond response

-- | Changes the picture @a@ before a zip download is sent, but after
-- the pictures were checked.
changePicture :: (FilePath -> IO ()) -> App -> Middleware
changePicture change app next req respond = next req $ \response -> do
  let (_, headers, _) = responseToStream response
  when (lookup hContentType headers == Just "application/zip") . change $
    outputDir (appContext app) </> "2020" </> TS.toString trip </> "a.jpg"
  respond response

-- | Runs a test with a middleware, and with the given action on what is
-- logged, and checks the ends of the messages about the download.
loggingDownload
  :: (App -> Middleware) -> (ByteString -> IO ()) -> [ByteString]
  -> (TestApp App -> IO ()) -> TestApp App -> IO ()
loggingDownload change onLog ends run (app, middleware) = do
  logged <- newIORef []
  let logfn _ msg = modifyIORef logged (fromLogStr msg :) >> onLog (fromLogStr msg)
      logging = app { appContext = (appContext app) { ctxLogger = logfn } }
  run (logging, change app . middleware)
  messages <- mapMaybe (stripPrefix start) <$> readIORef logged
  -- Without the reason of a failure.
  map (BS.takeWhile (/= 58)) messages `shouldBe` ends
  where start = "The download of 1 flagged image (9B) by user \"foo\" "

-- | The downloads of the flagged images as one zip file.
downloadSpec :: Spec
downloadSpec = describe "downloading the flagged images" $ do
  withApp $ do
    it "has one's own, or those of all users, each once" $ do
      _ <- flaggedPictures
      download MyFlags
      zipShouldHave [("2020-01-01-trip/a.jpg", "picture a")]
      assertHeader "Content-Type" "application/zip"
      assertHeader "Content-Disposition" "attachment; filename=\"flagged-images.zip\""
      assertHeader "X-Accel-Buffering" "no"
      download AllFlags
      zipShouldHave [ ("2020-01-01-trip/a.jpg", "picture a")
                    , ("2020-01-01-trip/b.jpg", "picture b") ]
    it "says on the page what the downloads have" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      let picture name size = (exifImage config "trip" name id)
            { imgJpegPath = [fileSized (name <> ".jpg") size] }
      injectImages [ picture "a" 5000000, picture "b" 2000001
                   , exifImage config "trip" "raw" id ]
      login
      Entity me _ <- loggedInUser
      Entity bar _ <- createUser "bar"
      runDB $ insertMany_ [ FlaggedImage "trip" "a" me, FlaggedImage "trip" "b" bar
                          , FlaggedImage "trip" "raw" bar, FlaggedImage "trip" "gone" bar ]
      checkRoute FlaggedImagesR
      htmlCount ".flagged-download" 2
      htmlCount ".flagged-download button[disabled]" 0
      let mine = "form[action$=/archive/mine]"
          everyone = "form[action$=/archive/all]"
      htmlAnyContain mine "Download my flagged images"
      htmlAnyContain mine "with 1 image, 5MiB"
      htmlAnyContain everyone "Download all flagged images"
      htmlAnyContain everyone "with 2 images, 7MiB"
      htmlAnyContain everyone "2 more can't be downloaded: they have"
      htmlNoneContain mine "more can't be downloaded"
    it "is refused if there is nothing to download" $ do
      login
      Entity me _ <- loggedInUser
      runDB . insert_ $ FlaggedImage "a" "gone" me
      checkRoute FlaggedImagesR
      htmlCount ".flagged-download button[disabled]" 2
      performWithToken "POST" $ FlaggedArchiveR MyFlags
      refusedWith 409 "None of the flagged images can be downloaded"
    it "is refused if a picture is gone, naming it" $ do
      dir <- flaggedPictures
      liftIO . removeFile $ dir </> "b.jpg"
      download AllFlags
      refusedWith 409 "2020-01-01-trip/b.jpg: The file is no longer there"
      -- The others can still be downloaded.
      download MyFlags
      zipShouldHave [("2020-01-01-trip/a.jpg", "picture a")]
      liftIO . removeFile $ dir </> "a.jpg"
      download AllFlags
      refusedWith 409 "In all, 2 images can"
    it "is refused if a zip can't hold a picture's name" $ do
      let folder = "2020-01-01 AC\\DC"
      _ <- addScannedFolder folder ["a.jpg"]
      login
      Entity me _ <- loggedInUser
      runDB . insert_ $ FlaggedImage folder "a" me
      download MyFlags
      refusedWith 409 "A zip file can"
    it "needs the CSRF token" $ do
      _ <- flaggedPictures
      performMethod "POST" $ FlaggedArchiveR MyFlags
      statusIs 403
    it "needs a login" $ do
      get $ AuthR LoginR
      performWithToken "POST" $ FlaggedArchiveR AllFlags
      statusIs 303
    it "leads back to the page after a login" $ do
      login
      forM_ [FlaggedArchiveR MyFlags, RemoveMyFlagsR] $ \route -> do
        get route
        _ <- followRedirect
        htmlAnyContain "h1" "Flagged images"
  -- Each picture has 9 bytes.
  withAppSettings (\settings -> settings { appDownloadSizeLimit = 17 }) $
    it "is refused if the pictures are over the size limit" $ do
      _ <- flaggedPictures
      download AllFlags
      refusedWith 409 "too large to download together"
      download MyFlags
      statusIs 200
  withAppSettings (\settings -> settings { appDownloadSizeLimit = 18 }) $ do
    it "may have pictures up to the size limit" $ do
      _ <- flaggedPictures
      download AllFlags
      statusIs 200
    it "is disabled on the page if the scanned pictures are over the limit" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [ (exifImage config "trip" name id)
                       { imgJpegPath = [fileSized (name <> ".jpg") size] }
                   | (name, size) <- [("a", 18), ("b", 1)] ]
      login
      Entity me _ <- loggedInUser
      Entity bar _ <- createUser "bar"
      runDB $ insertMany_ [FlaggedImage "trip" "a" me, FlaggedImage "trip" "b" bar]
      checkRoute FlaggedImagesR
      htmlCount ".flagged-download button[disabled]" 1
      bodyContains "That is 1B over the limit of 18B."
  withAppSettings (\settings -> settings { appDownloadSizeLimit = 1024 * 1024 }) $
    it "names the limit, and how much is over it, when it is refused" $ do
      dir <- flaggedPictures
      liftIO $ writeFile (dir </> "a.jpg") (BS.replicate (1024 * 1024 + 1) 0)
      download MyFlags
      refusedWith 409 "they are 1B over the limit of 1MiB."
  withAppSettings (\settings -> settings { appDownloadSizeLimit = 0 }) $
    it "is not there with a size limit of zero" $ do
      _ <- flaggedPictures
      download AllFlags
      statusIs 404
      checkRoute FlaggedImagesR
      htmlCount ".flagged-download" 0
  withAppSettings (\settings -> settings { appDownloadSlots = 1 }) $ do
    it "is refused while there are too many, and frees its place" $ do
      _ <- flaggedPictures
      slots <- appDownloads <$> getTestYesod
      atomically $ waitTSem slots
      download MyFlags
      refusedWith 503 "Other downloads are running"
      atomically $ signalTSem slots
      -- One after the other.
      replicateM_ 2 $ do
        download MyFlags
        statusIs 200
    it "looks at the pictures only if there is a place, and then frees it" $ do
      dir <- flaggedPictures
      liftIO . removeFile $ dir </> "a.jpg"
      app <- getTestYesod
      atomically . waitTSem $ appDownloads app
      download MyFlags
      statusIs 503
      atomically . signalTSem $ appDownloads app
      download MyFlags
      statusIs 409
      hasFreeSlot app >>= liftIO . (`shouldBe` True)
    aroundWith (loggingDownload breakOff (const $ return ()) ["ended early"]) $
      it "keeps its place while it is sent, and frees it if it breaks off" $ do
        _ <- flaggedPictures
        app <- getTestYesod
        try (download MyFlags) >>= liftIO . (`shouldBe` Left (BrokenOff False))
        hasFreeSlot app >>= liftIO . (`shouldBe` True)

  withApp . aroundWith (loggingDownload (changePicture removeFile) (const $ return ())
                          ["failed"]) $
    it "logs why it failed, once, if a picture is gone while it is sent" $ do
      _ <- flaggedPictures
      try (download MyFlags) >>= liftIO . (`shouldSatisfy` either isDoesNotExistError (const False))
  -- The picture becomes a link, which is logged when it is opened: the
  -- way to stop the download at that moment.
  let toLink path = removeFile path >> createSymbolicLink "b.jpg" path
      stop :: ByteString -> IO ()
      stop msg = when ("changed since" `isInfixOf` msg) $
        Control.Exception.throwIO ThreadKilled
  withApp . aroundWith (loggingDownload (changePicture toLink) stop ["ended early"]) $
    it "logs no failure if it is stopped while it reads a picture" $ do
      _ <- flaggedPictures
      trySyncOrAsync (download MyFlags) >>= liftIO . (`shouldBe` Left ThreadKilled)

spec :: Spec
spec = parallel $ do
 downloadSpec
 withApp $ do
  it "loads the flagged image page and checks it looks right"
    loginAndCheckFlagged
  it "shows flags of removed users" $ do
    -- Logging in creates a user, so it's done first, to not reuse the
    -- id of the removed one.
    login
    Entity uid _ <- createUser "bar"
    runDB $ do
      insert_ $ FlaggedImage "a" "b" uid
      delete uid
    checkRoute FlaggedImagesR
    bodyContains "1 flagged image"
    bodyContains "Unknown author"
  it "shows an image flagged by several users once" $ do
    login
    Entity foo _ <- loggedInUser
    Entity bar _ <- createUser "bar"
    runDB $ do
      insert_ $ FlaggedImage "a" "b" bar
      insert_ $ FlaggedImage "a" "c" bar
      insert_ $ FlaggedImage "a" "b" foo
    checkRoute FlaggedImagesR
    bodyContains "2 flagged images, 1 flagged by you"
    htmlCount "#imagelist tbody tr" 2
    -- Both users are named, although the first one flagged both images.
    forM_ ["bar", "foo"] $ htmlAnyContain "#imagelist tbody td div"
    -- Only one's own flags can be removed.
    htmlCount "#imagelist .image-flag-actions" 1
  it "lists the paths of the processed files of the flagged images" $ do
    let folder = "2020-01-01-trip"
    dir <- addScannedFolder folder ["a.jpg", "b.jpg", "c.jpg"]
    config <- ctxConfig . appContext <$> getTestYesod
    -- In the same folder, an image with only a raw file, one with two
    -- processed files, and one with no raw file, in a source
    -- directory.
    let image name = exifImage config (TS.toText folder) name id
        shown = simpleFile "two.jpg"
        only = simpleFile "only.jpg"
    injectImages [ image "raw"
                 , (image "two")
                     { imgJpegPath = [shown, simpleFile "two.jpeg"] }
                 , (image "only") { imgRawPath = Just only
                                  , imgFlags = Flags { flagsSoftMaster = True } } ]
    login
    Entity uid _ <- createUser "bar"
    -- Not in order, without "b", and with an image which is gone.
    runDB . forM_ ["two", "c", "raw", "gone", "only", "a"] $ \name ->
      insert_ $ FlaggedImage folder name uid
    -- Also flagged by another user, but listed once.
    Entity other _ <- createUser "baz"
    runDB . insert_ $ FlaggedImage folder "c" other
    get $ FlaggedImagesListR AllFlags
    statusIs 200
    bodyEquals $ unlines [ dir </> "a.jpg", dir </> "c.jpg", fileFullPath only
                         , fileFullPath shown ]
    -- The logged in user flagged none of them.
    get $ FlaggedImagesListR MyFlags
    statusIs 200
    bodyEquals ""
    Entity me _ <- loggedInUser
    runDB . insert_ $ FlaggedImage folder "c" me
    get $ FlaggedImagesListR MyFlags
    bodyEquals $ unlines [dir </> "c.jpg"]
  it "checks that flagging a non-existing image fails" $ do
    loginAndCheckFlagged
    performWithToken "PUT" $ ImageFlagR "a" "b"
    statusIs 404
  describe "flagging an existing image" $ do
    let route = ImageFlagR "2020-01-01-trip" "a"
    it "replies with JSON, even to a request asking for HTML" $ do
      _ <- addScannedFolder "2020-01-01-trip" ["a.jpg"]
      loginAndCheckFlagged
      flagRequest "PUT" "text/html" route
      statusIs 200
      bodyContains "\"text\":\"Image flagged\""
    it "flags it and removes the flag, with JSON replies" $ do
      _ <- addScannedFolder "2020-01-01-trip" ["a.jpg"]
      loginAndCheckFlagged
      flagRequest "PUT" "application/json" route
      statusIs 200
      bodyContains "\"text\":\"Image flagged\""
      bodyContains "\"kind\":\"success\""
      -- The flagged images page also provides the next CSRF token.
      checkRoute FlaggedImagesR
      bodyContains "1 flagged image"
      flagRequest "PUT" "application/json" route
      statusIs 200
      bodyContains "\"text\":\"Image already flagged!\""
      bodyContains "\"kind\":\"warning\""
      checkRoute FlaggedImagesR
      flagRequest "DELETE" "application/json" route
      statusIs 200
      bodyContains "\"text\":\"Image flag removed\""
      bodyContains "\"kind\":\"success\""
      checkRoute FlaggedImagesR
      bodyContains "0 flagged images"
    it "leaves the flag of another user alone" $ do
      _ <- addScannedFolder "2020-01-01-trip" ["a.jpg"]
      loginAndCheckFlagged
      Entity bar _ <- createUser "bar"
      let flaggedBy user = runDB $
            count [FlaggedImageFolder ==. "2020-01-01-trip", FlaggedImageAuthorId ==. user]
          barFlags n = flaggedBy bar >>= liftIO . (`shouldBe` n)
      runDB . insert_ $ FlaggedImage "2020-01-01-trip" "a" bar
      -- Not flagged by the logged in user yet.
      flagRequest "DELETE" "application/json" route
      bodyContains "Image was not flagged!"
      barFlags 1
      checkRoute FlaggedImagesR
      flagRequest "PUT" "application/json" route
      bodyContains "\"text\":\"Image flagged\""
      checkRoute FlaggedImagesR
      flagRequest "DELETE" "application/json" route
      bodyContains "Image flag removed"
      barFlags 1
  it "checks that de-flagging a non-existing image does not error out" $ do
    deleteWithType "application/json"
    statusIs 200
    bodyContains "Image was not flagged!"
    bodyContains "\"kind\":\"warning\""
  describe "removing all of one's own flags" $ do
    it "removes them, also of missing images, and leaves those of others" $ do
      login
      Entity me _ <- loggedInUser
      Entity bar _ <- createUser "bar"
      runDB $ insertMany_ [ FlaggedImage "a" "b" me, FlaggedImage "a" "c" me
                          , FlaggedImage "a" "b" bar ]
      checkRoute FlaggedImagesR
      htmlCount "#remove-flags-form" 1
      bodyContains "Remove my 2 flags"
      performWithToken "POST" RemoveMyFlagsR
      statusIs 303
      authors <- runDB $ map (flaggedImageAuthorId . entityVal) <$> selectList [] []
      liftIO $ authors `shouldBe` [bar]
      _ <- followRedirect
      bodyContains "1 flagged image, 0 flagged by you"
      htmlCount "#remove-flags-form" 0
    it "needs the CSRF token" $ do
      loginAndCheckFlagged
      performMethod "POST" RemoveMyFlagsR
      statusIs 403
  describe "checks CSRF protection" $ do
    forM_ ["PUT", "DELETE"] $ \method -> do
      it ("rejects a " ++ show method ++ " without a token") $ do
        loginAndCheckFlagged
        performMethod method $ ImageFlagR "a" "b"
        statusIs 403
  -- Plain (e.g. cross-site) forms can only send GET and POST, so the
  -- flag handlers must not be reachable via a method override.
  describe "checks that forms cannot override the method" $
    forM_ ["PUT", "DELETE"] $ \method -> do
      it ("rejects a form overriding the method to " ++ show method ++
          " with a token") $ do
        loginAndCheckFlagged
        pageCsrfToken >>= postForm method . Just
        statusIs 405
      it ("rejects a form overriding the method to " ++ show method ++
          " without a token") $ do
        loginAndCheckFlagged
        postForm method Nothing
        statusIs 403
  describe "checks CSRF protection, JSON requests" $ do
    -- The viewer relies on these two, to tell the user to reload the page
    -- only when the token is the problem.
    it "rejects a JSON request with a stale token as forbidden" $ do
      loginAndCheckFlagged
      request $ do
        setMethod "PUT"
        setUrl $ ImageFlagR "a" "b"
        addRequestHeader (hAccept, "application/json")
        addCsrfHeader "stale"
      statusIs 403
    it "reports an anonymous JSON request as unauthenticated" $ do
      get $ AuthR LoginR
      token <- pageCsrfToken
      request $ do
        setMethod "PUT"
        setUrl $ ImageFlagR "a" "b"
        addRequestHeader (hAccept, "application/json")
        addCsrfHeader token
      statusIs 401
