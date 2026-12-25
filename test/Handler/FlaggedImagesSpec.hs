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

import qualified Data.Text.Short           as TS
import           Network.HTTP.Types.Header

import           Repository                (Flags (..), Image (..),
                                            fileFullPath)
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

spec :: Spec
spec = parallel $ withApp $ do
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
    bodyContains "1 flagged images"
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
    bodyContains "2 flagged images, 1 of them flagged by you"
    htmlCount "#imagelist tbody tr" 2
    -- Both users are named, although the first one flagged both images.
    forM_ ["bar", "foo"] $ htmlAnyContain "#imagelist tbody td div"
    -- Only one's own flags can be removed.
    htmlCount "#imagelist .image-flag-actions" 1
  it "lists the paths of the JPEGs of the flagged images" $ do
    let folder = "2020-01-01-trip"
    dir <- addScannedFolder folder ["a.jpg", "b.jpg", "c.jpg"]
    config <- ctxConfig . appContext <$> getTestYesod
    -- In the same folder, an image with only a raw file, one with two
    -- processed files, and one with only a JPEG in a source directory.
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
      bodyContains "1 flagged images"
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
      bodyContains "1 flagged images, 0 of them flagged by you"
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
