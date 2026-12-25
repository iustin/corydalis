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

module ApplicationSpec (spec) where

import           Network.HTTP.Types                   (ResponseHeaders, Status,
                                                       status200, status304,
                                                       status404)
import           Control.Monad.Logger                 (LogLevel (..), defaultLoc)
import           Yesod.Default.Config2                (makeYesodLogger)
import qualified Data.ByteString                      as BS
import           Database.Persist.Sqlite              (SqliteConf (..),
                                                       rawExecute,
                                                       runSqlPersistMPool,
                                                       runSqlite,
                                                       toSqlKey)
import           Network.Wai                          (Request,
                                                       defaultRequest, pathInfo,
                                                       rawPathInfo,
                                                       requestHeaderUserAgent,
                                                       requestHeaders,
                                                       requestMethod,
                                                       responseLBS)
import           Network.Wai.Middleware.RequestLogger (Destination (Callback),
                                                       mkRequestLogger)
import           Network.Wai.Test                     (SRequest (..),
                                                       runSession,
                                                       simpleHeaders, srequest)
import           System.Log.FastLogger                (defaultBufSize,
                                                       fromLogStr,
                                                       newFileLoggerSet,
                                                       rmLoggerSet)
import           Yesod.Core                           (messageLoggerSource)
import           Yesod.Core.Types                     (Logger, loggerSet)

import           Application                          (defaultCacheControl,
                                                       makeFoundation,
                                                       makeLogFn,
                                                       redactPassword,
                                                       requestLoggerSettings,
                                                       shutdownApp)
import           Cache                                (cacheTempDir)
import qualified Data.Cache.WeightedLRU               as LRU
import           Repository.State                     (SearchCache (..))
import           Settings                             (AppSettings (..),
                                                       RequestLogging (..))
import           Settings.Development                 (SiteKind (..),
                                                       builtSite,
                                                       siteKindName)
import           System.Directory                     (createDirectoryIfMissing,
                                                       doesFileExist,
                                                       listDirectory)
import           TestImport

-- | Runs 'defaultCacheControl' over a stub response and returns the headers.
cacheHeadersFor :: [Text] -> Status -> ResponseHeaders -> IO ResponseHeaders
cacheHeadersFor path status headers = do
  let req = defaultRequest { pathInfo = path }
      app _ respond = respond $ responseLBS status headers "ok"
  res <- runSession (srequest $ SRequest req "") (defaultCacheControl app)
  return $ simpleHeaders res

-- | Returns what the request logger logs for a request.
logOfRequest :: Bool -> RequestLogging -> Request -> LByteString
             -> IO ByteString
logOfRequest ipFromHeader logging req body = do
  logged <- newIORef []
  let dest = Callback $ \str -> modifyIORef logged (fromLogStr str:)
  logware <- mkRequestLogger $ requestLoggerSettings ipFromHeader logging dest
  let app _ respond = respond $ responseLBS status200 [] "ok"
  _ <- runSession (srequest $ SRequest req body) (logware app)
  concat . reverse <$> readIORef logged

-- | Returns what the request logger logs for a login request, coming
-- through a proxy (as given by a header).
logOfLogin :: Bool -> RequestLogging -> IO ByteString
logOfLogin ipFromHeader logging =
  logOfRequest ipFromHeader logging req "username=alice&password=secret"
  where req = defaultRequest
                { requestMethod = "POST"
                , requestHeaders = [ ("Content-Type", "application/x-www-form-urlencoded")
                                   , ("X-Forwarded-For", "192.0.2.7")
                                   ]
                }

-- | A request with terminal sequences, newlines and quotes, in its path
-- and in a header.
hostileRequest :: Request
hostileRequest = defaultRequest
  { rawPathInfo = "/a\ESC[2J"
  , requestHeaderUserAgent = Just "agent\"\ESC[31m\nforged line"
  }

-- | Runs an action with a logger writing to a file, then returns what
-- the file contains.
withFileLogger :: (Logger -> IO ()) -> IO ByteString
withFileLogger action = withSystemTempDirectory "corydalis-log" $ \dir -> do
  let path = dir </> "log"
  logger <- newFileLoggerSet defaultBufSize path >>= makeYesodLogger
  action logger
  -- Closing it also flushes it.
  rmLoggerSet (loggerSet logger)
  BS.readFile path

spec :: Spec
spec = do
 describe "makeFoundation" $ do
  it "empties the cache's temporary directory" $
    bracket setTempDir cleanupTempDir $ \tempDir -> do
      settings <- loadSettings >>= updateSettings tempDir
      let tmpDir = cacheTempDir (appConfig settings)
      createDirectoryIfMissing True (tmpDir </> "sub")
      writeFile (tmpDir </> "a.jpg-64123.tmp") ("x" :: ByteString)
      writeFile (tmpDir </> "sub" </> "file") ("x" :: ByteString)
      bracket (makeFoundation settings) shutdownApp $ \_ ->
        listDirectory tmpDir `shouldReturn` []
  it "starts with the site setting of the build" $
    bracket setTempDir cleanupTempDir $ \tempDir -> do
      settings <- loadSettings >>= updateSettings tempDir
      makeFoundation settings { appSite = Just builtSite } >>= shutdownApp
  it "refuses to start with the site setting of the other build" $
    bracket setTempDir cleanupTempDir $ \tempDir -> do
      settings <- loadSettings >>= updateSettings tempDir
      let other = if builtSite == PrivateSite then PublicSite else PrivateSite
      makeFoundation settings { appSite = Just other }
        `shouldThrow` (\e -> all ((`isInfixOf` show (e :: IOException)) .
                                  siteKindName)
                                 [builtSite, other])
  it "refuses to start on a cache directory in use, until it is released" $
    bracket setTempDir cleanupTempDir $ \tempDir -> do
      settings <- loadSettings >>= updateSettings tempDir
      running <- makeFoundation settings
      -- A preview being written by the running one.
      let writing = cacheTempDir (appConfig settings) </> "a.jpg.scaled1024.jpg123.tmp"
      writeFile writing ("x" :: ByteString)
      makeFoundation settings
        `shouldThrow` (\e -> all (`isInfixOf` show (e :: IOException))
                                 [cfgCacheDir (appConfig settings), "not starting"])
      -- Refused before emptying the temporary directory.
      doesFileExist writing `shouldReturn` True
      shutdownApp running
      makeFoundation settings >>= shutdownApp
  it "keeps the flags of a database with one flag per image" $
    withSystemTempDirectory "corydalis-db" $ \dbDir ->
    bracket setTempDir cleanupTempDir $ \tempDir -> do
      settings <- loadSettings >>= updateSettings tempDir
      let database = pack $ dbDir </> "old.sqlite3"
          -- The table, as made by the versions with one flag per image.
          oldTable = "CREATE TABLE \"flagged_image\"(\"id\" INTEGER PRIMARY KEY,\
                     \\"folder\" VARCHAR NOT NULL,\"name\" VARCHAR NOT NULL,\
                     \\"author_id\" INTEGER NOT NULL,\
                     \CONSTRAINT \"unique_flagged_image\" UNIQUE (\"folder\",\"name\"))"
          flag = FlaggedImage "a" "b" . toSqlKey
          migrated = settings { appDatabaseConf = SqliteConf database 1 }
      runSqlite database $ do
        rawExecute oldTable []
        rawExecute "INSERT INTO flagged_image VALUES (5, 'a', 'b', 1)" []
      bracket (makeFoundation migrated) shutdownApp $ \app ->
        flip runSqlPersistMPool (appConnPool app) $ do
          new <- forM [1, 2] $ \user -> insertUnique (flag user)
          flags <- map entityVal <$> selectList [] [Asc FlaggedImageId]
          liftIO $ do
            -- The old flag is still there, and a second user can add one.
            map isJust new `shouldBe` [False, True]
            [ (flaggedImageFolder f, flaggedImageName f, flaggedImageAuthorId f)
              | f <- flags ] `shouldBe`
              [("a", "b", toSqlKey 1), ("a", "b", toSqlKey 2)]
  it "gives the previews and the scan their configured tool limits" $
    bracket setTempDir cleanupTempDir $ \tempDir -> do
      settings <- loadSettings >>= updateSettings tempDir
      let limited = settings { appRenderToolTimeout = 7000000
                             , appScanToolTimeout = 11000000
                             }
      bracket (makeFoundation limited) shutdownApp $ \foundation -> do
        let ctx = appContext foundation
        tlTimeout (ctxRenderToolLimits ctx) `shouldBe` 7000000
        tlTimeout (ctxScanToolLimits ctx) `shouldBe` 11000000
  it "gives the search cache its configured size" $
    bracket setTempDir cleanupTempDir $ \tempDir -> do
      settings <- loadSettings >>= updateSettings tempDir
      let sized = settings { appSearchCacheSize = 1234 }
      bracket (makeFoundation sized) shutdownApp $ \foundation -> do
        cache <- readTVarIO (ctxSearchCache (appContext foundation))
        LRU.limit (scResults cache) `shouldBe` 1234
 describe "request logging" $ do
  it "doesn't log the password in the detailed format" $ do
    logged <- logOfLogin False RequestLoggingDetailed
    logged `shouldSatisfy` ("alice" `isInfixOf`)
    logged `shouldSatisfy` ("(hidden)" `isInfixOf`)
    logged `shouldNotSatisfy` ("secret" `isInfixOf`)
  it "doesn't log the parameters in the Apache format" $ do
    logged <- logOfLogin False RequestLoggingApache
    logged `shouldSatisfy` ("POST" `isInfixOf`)
    logged `shouldNotSatisfy` ("secret" `isInfixOf`)
  it "logs the client address from the headers only if configured" $ do
    direct <- logOfLogin False RequestLoggingApache
    direct `shouldNotSatisfy` ("192.0.2.7" `isInfixOf`)
    proxied <- logOfLogin True RequestLoggingApache
    proxied `shouldSatisfy` ("192.0.2.7" `isInfixOf`)
  it "logs nothing when disabled" $
    logOfLogin False RequestLoggingDisabled `shouldReturn` ""
  it "escapes the fields of the Apache lines, as Apache does" $ do
    logged <- logOfRequest False RequestLoggingApache hostileRequest ""
    logged `shouldSatisfy` ("/a\\x1b[2J" `isInfixOf`)
    logged `shouldSatisfy` ("\"agent\\\"\\x1b[31m\\nforged line\"" `isInfixOf`)
    logged `shouldNotSatisfy` BS.elem 0x1b
    BS.count 0x0a logged `shouldBe` 1
  it "logs only the first address of the header" $ do
    let req = defaultRequest
                { requestHeaders = [("X-Forwarded-For", " 192.0.2.7 - forged, 10.0.0.1")] }
    logged <- logOfRequest True RequestLoggingApache req ""
    logged `shouldSatisfy` ("192.0.2.7 - - [" `BS.isPrefixOf`)
    logged `shouldNotSatisfy` ("forged" `isInfixOf`)
    logged `shouldNotSatisfy` ("10.0.0.1" `isInfixOf`)
  it "escapes each line of the detailed format" $ do
    logged <- logOfRequest False RequestLoggingDetailed hostileRequest ""
    logged `shouldSatisfy` ("/a\\x1b[2J" `isInfixOf`)
    logged `shouldNotSatisfy` BS.elem 0x1b
    BS.count 0x0a logged `shouldSatisfy` (> 1)
 describe "makeLogFn" $ do
  it "logs escaped messages, one per line" $ do
    logged <- withFileLogger $ \logger ->
      makeLogFn LevelInfo logger LevelWarn "file \ESC[2Ja\nb"
    logged `shouldBe` "file \\x1b[2Ja\\x0ab\n"
  it "doesn't log messages below the level" $ do
    logged <- withFileLogger $ \logger ->
      makeLogFn LevelInfo logger LevelDebug "hidden"
    logged `shouldBe` ""
 describe "the Yesod logger" $ withApp $
  it "escapes the messages" $ do
    app <- getTestYesod
    logged <- liftIO . withFileLogger $ \logger ->
      messageLoggerSource app logger defaultLoc "test" LevelError "x\ESCy\nz"
    liftIO $ do
      logged `shouldSatisfy` ("x\\x1by\\x0az" `isInfixOf`)
      logged `shouldNotSatisfy` BS.elem 0x1b
 describe "redactPassword" $ do
  it "hides the password" $
    redactPassword ("password", "secret") `shouldBe` Just ("password", "(hidden)")
  it "keeps the other parameters" $ do
    redactPassword ("username", "alice") `shouldBe` Just ("username", "alice")
    redactPassword ("_token", "abc") `shouldBe` Just ("_token", "abc")
 describe "defaultCacheControl" $ do
  it "adds Cache-Control: private, no-cache when absent" $ do
    hdrs <- cacheHeadersFor ["curate"] status200 []
    lookup "Cache-Control" hdrs `shouldBe` Just "private, no-cache"
  it "preserves an explicit Cache-Control header" $ do
    hdrs <- cacheHeadersFor ["favicon.ico"] status200
              [("Cache-Control", "private, max-age=2592000")]
    lookup "Cache-Control" hdrs `shouldBe` Just "private, max-age=2592000"
  it "leaves successful static asset responses alone" $ do
    forM_ [status200, status304] $ \st -> do
      hdrs <- cacheHeadersFor ["static", "res", "css", "bundle.css"] st []
      lookup "Cache-Control" hdrs `shouldBe` Nothing
  it "still sets private, no-cache on static 404 error responses" $ do
    hdrs <- cacheHeadersFor ["static", "missing"] status404 []
    lookup "Cache-Control" hdrs `shouldBe` Just "private, no-cache"
