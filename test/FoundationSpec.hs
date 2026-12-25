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

module FoundationSpec (spec) where

import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map              as M
import           Data.Text.Arbitrary   ()
import           Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import           Network.Wai.Test      (simpleHeaders)
import           Test.QuickCheck       (Gen, arbitrary, forAll, (==>))
import           Text.HTML.DOM         (parseLBS)
import           Text.XML.Cursor       (attribute, fromDocument)
import           Web.Cookie
import           Yesod.Core            (breadcrumb)
import           Yesod.Auth.HashDB     (defaultStrength, setPassword,
                                        validatePass)
import           Yesod.Auth.Util.PasswordStore (passwordStrength)

import           Handler.Cookies
import           Settings              (AppSettings (..))
import           Settings.StaticFiles  (manifest_json)
import           Repository            (RepoStatus (..), Repository (..))
import           Repository.Scan       (waitForScan)
import           TestImport
import           Users                 (addOrUpdateUser, deleteUser,
                                        logoutUser)
import           Utils.Notices         (Notice (..), NoticeKind (..))

-- | Returns a cookie set by the last response.
responseCookie :: ByteString -> YesodExample App (Maybe SetCookie)
responseCookie name = withResponse $ \response ->
  return $ find ((== name) . setCookieName) $
    [ parseSetCookie value
    | (header, value) <- simpleHeaders response, header == "Set-Cookie" ]

-- | Opens a page with the given referer.
getWithReferer :: Route App -> ByteString -> YesodExample App ()
getWithReferer route referer = request $ do
  setMethod "GET"
  setUrl route
  addRequestHeader ("Referer", referer)

-- | Pages that render (with an empty repository) when logged in.
htmlPages :: [Route App]
htmlPages = [ HomeR, CurateR, FlaggedImagesR, CameraStatsR, LensStatsR
            , SettingsR, AboutR, StatusR, ListFoldersR, ListImagesR
            , BrowseFoldersR, BrowseImagesR 0, SearchHelpR
            , AuthR LoginR
            ]

-- | Returns the directives of the security policy of the last response.
cspDirectives :: YesodExample App [(Text, [Text])]
cspDirectives = withResponse $ \response ->
  case [ value | (header, value) <- simpleHeaders response
               , header == "Content-Security-Policy" ] of
    [value] -> return [ (name, args)
                      | directive <- splitSeq ";" (decodeUtf8 value)
                      , name:args <- [words directive] ]
    values  -> liftIO (expectationFailure $
                 "Expected one Content-Security-Policy header, got: " ++
                 show values) >> return []

-- | Checks that the last response forbids content type sniffing.
responseNoSniff :: YesodExample App ()
responseNoSniff = withResponse $ \response ->
  liftIO $ lookup "X-Content-Type-Options" (simpleHeaders response)
    `shouldBe` Just "nosniff"

-- | Returns the HSTS header of the last response.
responseHsts :: YesodExample App (Maybe ByteString)
responseHsts = withResponse $ \response ->
  return $ lookup "Strict-Transport-Security" (simpleHeaders response)

-- | Checks the important properties of the security policy.
checkSecurityPolicy :: YesodExample App ()
checkSecurityPolicy = do
  directives <- cspDirectives
  liftIO $ do
    lookup "default-src" directives `shouldBe` Just ["'self'"]
    lookup "script-src" directives `shouldBe` Just ["'self'"]
    lookup "img-src" directives `shouldBe` Just ["'self'", "data:"]
    lookup "object-src" directives `shouldBe` Just ["'none'"]
    lookup "base-uri" directives `shouldBe` Just ["'self'"]
    lookup "frame-ancestors" directives `shouldBe` Just ["'none'"]

handlerView :: [(Route App, ViewMode)]
handlerView = [ (BrowseImagesR 0, ViewImagesGrid)
              , (ListImagesR, ViewImagesList)
              ]

checkViewCookie :: Maybe ViewMode -> YesodExample App ()
checkViewCookie expected = request $ do
  cookies <- getRequestCookies
  let actual = do
        cookieB <- M.lookup (encodeUtf8 viewCookieName) cookies
        parseViewMode . decodeUtf8 . setCookieValue $ cookieB
  liftIO $ actual `shouldBe` expected

checkFoldersViewCookie :: Maybe FoldersView -> YesodExample App ()
checkFoldersViewCookie expected = request $ do
  cookies <- getRequestCookies
  let actual = do
        cookie <- M.lookup (encodeUtf8 foldersViewCookieName) cookies
        parseFoldersView . decodeUtf8 . setCookieValue $ cookie
  liftIO $ actual `shouldBe` expected

checkFolderViewCookie :: Maybe FolderView -> YesodExample App ()
checkFolderViewCookie expected = request $ do
  cookies <- getRequestCookies
  let actual = do
        cookie <- M.lookup (encodeUtf8 folderViewCookieName) cookies
        parseFolderView . decodeUtf8 . setCookieValue $ cookie
  liftIO $ actual `shouldBe` expected

-- | A scan error showing server details, as e.g. an IO exception would.
scanError :: Text
scanError = "/srv/secret-photos/2023: openFile: permission denied"

-- | Sets the repository state to a failed scan.
--
-- This first waits for the initial scan, so that it doesn't overwrite
-- the state.
setScanError :: YesodExample App ()
setScanError = do
  ctx <- appContext <$> getTestYesod
  liftIO $ do
    repo <- waitForScan ctx
    atomically $ writeTVar (ctxRepo ctx) repo { repoStatus = RepoError scanError }

-- | Read-only pages which require authentication even on public sites.
privatePages :: [Route App]
privatePages = [ CurateEventsR, CurateFolderEventR "a", CurateFolderEventYamlR "a"
               , FlaggedImagesR, FlaggedImagesListR MyFlags
               , FlaggedArchiveR MyFlags, RemoveMyFlagsR, SettingsR
               , StatusR, StatusErrorsR, StatusLiveR, StatusRescanR ]

-- | Logs in with the password login form.
passwordLogin :: Text -> Text -> YesodExample App ()
passwordLogin name passwd = do
  get $ AuthR LoginR
  request $ do
    setMethod "POST"
    setUrl $ AuthR $ PluginR "hashdb" ["login"]
    addPostParam "username" name
    addPostParam "password" passwd
    addToken_ "form[action$=/hashdb/login] "

-- | Checks that the last password login failed.
checkLoginFailed :: YesodExample App ()
checkLoginFailed = do
  -- The login page again, with the error as a notice.
  statusIs 200
  htmlCount "form[action$=/hashdb/login]" 1
  checkPageNotices
    [Notice NoticeDanger "Invalid username/password combination"]
  -- Also shown without scripts.
  htmlAllContain "noscript .alert-danger" "Invalid username/password combination"
  checkRouteIs HomeR 303

spec :: Spec
spec = do
  isWithinRootSpec
  passwordLoginSpec
  authenticationSpec
  loginAgeSpec
  sessionGenerationSpec
  appSpec
  breadcrumbSpec

-- | Checks the breadcrumbs of the routes not otherwise visited.
breadcrumbSpec :: Spec
breadcrumbSpec = withApp $ describe "breadcrumbs" $ do
  forM_ [ (FaviconR, ("Favicon", Nothing))
        , (RobotsR, ("Robots", Nothing))
        , (SearchFoldersByYearR "2020", ("2020", Nothing))
        , (SearchR, ("Search", Nothing))
        , (SearchCompleteR, ("Search suggestions", Nothing))
        , (FlaggedImagesListR AllFlags, ("Flagged images list", Just FlaggedImagesR))
        , (FlaggedArchiveR AllFlags, ("Download flagged images", Just FlaggedImagesR))
        , (RemoveMyFlagsR, ("Remove my flags", Just FlaggedImagesR))
        , (StatusErrorsR, ("Errors", Just StatusR))
        , (StatusLiveR, ("Live", Just StatusR))
        , (StatusRescanR, ("Rescan", Just StatusR))
        , (FolderR "missing", ("missing", Just SearchFoldersNoYearR))
        , (CurateEventsR, ("Folder events", Just CurateR))
        , (CurateFolderEventR "missing", ("missing", Just CurateEventsR))
        , (CurateFolderEventYamlR "missing",
           ("corydalis.yaml", Just (CurateFolderEventR "missing")))
        , (FolderListR "missing", ("missing", Just SearchFoldersNoYearR))
        , (FolderDetailsR "missing", ("missing", Just SearchFoldersNoYearR))
          -- Under the view of its folder shown last: the grid, here.
        , (ImageR "a" "b", ("b", Just (FolderR "a")))
        ] $ \(route, expected) ->
    it ("has a breadcrumb for " ++ show route) $ do
      crumb <- runHandler (breadcrumb route)
      liftIO $ crumb `shouldBe` expected
  it "puts a folder under its year, also when only its name has a date" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    injectImages [ exifImage config "2019-05-04 Scans" "1" id ]
    crumb <- runHandler (breadcrumb (FolderR "2019-05-04 Scans"))
    liftIO $ crumb `shouldBe`
      ("2019-05-04 Scans", Just (SearchFoldersByYearR "2019"))

-- | Checks which pages always require authentication.
--
-- The tests are not built as a public site, where all other read-only
-- pages are public, so this checks the list itself, and that the pages
-- in it are redirected to the login page.
authenticationSpec :: Spec
authenticationSpec = describe "authentication" $ do
  forM_ privatePages $ \route ->
    it ("is always required for " ++ show route) $
      alwaysRequiresAuthentication route `shouldBe` True
  forM_ [ HomeR, CurateR, FolderR "a", ViewR "a" "b", AboutR
        , SearchHelpR, SearchCompleteR ] $ \route ->
    it ("depends on the build for " ++ show route) $
      alwaysRequiresAuthentication route `shouldBe` False
  withApp $ describe "repository status" $ do
    it "is shown to logged in users" $ do
      setScanError
      login
      checkRoute HomeR
      bodyContains "Repository scanning failed"
      bodyContains (unpack scanError)
      bodyContains "fa-triangle-exclamation"
      bodyNotContains "fa-server"
    -- The not found page is rendered for unknown URLs, before checking
    -- for authentication.
    forM_ [("the login page", "/auth/login", 200), ("the not found page", "/no-such-page", 404)] $
      \(name, url, status) ->
        it ("is not shown to anonymous users on " ++ name) $ do
          setScanError
          get (url :: Text)
          statusIs status
          bodyNotContains "Repository scanning failed"
          bodyNotContains (unpack scanError)
          bodyNotContains "fa-triangle-exclamation"
          bodyContains "fa-server"
  withApp $ forM_ privatePages $ \route ->
    it ("redirects an anonymous request for " ++ show route ++ " to login") $ do
      get route
      statusIs 303
      responseLocation >>= liftIO . (`shouldSatisfy` maybe False ("/auth/login" `isSuffixOf`))

  describe "a part of a page" $ do
    forM_ pageParts $ \(what, route, params) ->
      withApp $ it ("is no place that a login leads to: " ++ what) $ do
        requestPart route params
        statusIs 401
        userEntity <- createUser "foo"
        authenticateAs userEntity
        statusIs 303
        responseLocation >>= liftIO .
          (`shouldBe` Just "http://localhost:3000/")
    -- The case that a script meets: the login was there when its page
    -- loaded, and has expired since.
    forM_ pageParts $ \(what, route, params) ->
      withAppSettings (\settings -> settings { appSessionMaxAge = 0 }) $
        it ("is refused to a login that has expired: " ++ what) $ do
          userEntity <- createUser "foo"
          authenticateAs userEntity
          requestPart route params
          statusIs 401
    -- The login page is reached by a link of the page whose script
    -- asked for the part.
    forM_ pageParts $ \(what, route, params) ->
      withApp $ it ("leaves a login to lead back to the page: " ++ what) $ do
        requestPart route params
        statusIs 401
        userEntity <- createUser "foo"
        getWithReferer (AuthR LoginR) "http://localhost:3000/curate"
        authenticateAs userEntity
        statusIs 303
        responseLocation >>= liftIO .
          (`shouldBe` Just "http://localhost:3000/curate")
    -- The control: a page that needs a login is where the login leads.
    withApp $ it "is unlike a page, which is where its login leads to" $ do
      get SearchHelpR
      statusIs 303
      userEntity <- createUser "foo"
      authenticateAs userEntity
      statusIs 303
      responseLocation >>= liftIO .
        (`shouldBe` Just "http://localhost:3000/search/help")

-- | The parts of a page that a script asks for, each with a request
-- for it.
pageParts :: [(String, Route App, [(Text, Text)])]
pageParts =
  [ ("a list of suggestions for a search", SearchCompleteR, [("q", "cou")])
  , ("one page of the image grid", GridPageR 1, [("q", "year:2023")])
  , ("the live status", StatusLiveR, [])
  , ("the state of a rescan", StatusRescanR, [])
  ]

loginAgeSpec :: Spec
loginAgeSpec = describe "login age" $ do
  describe "isLoginCurrent" $ do
    let now = posixSecondsToUTCTime 1000000
        week = 7 * 24 * 3600
        loggedInAt = Just . tshow . (1000000 -) :: Int -> Maybe Text
    it "accepts a recent login" $ do
      isLoginCurrent week now (loggedInAt 0) `shouldBe` True
      isLoginCurrent week now (loggedInAt 3600) `shouldBe` True
      isLoginCurrent week now (loggedInAt (7 * 24 * 3600 - 1)) `shouldBe` True
    it "rejects a login as old as the maximum age, or older" $ do
      isLoginCurrent week now (loggedInAt (7 * 24 * 3600)) `shouldBe` False
      isLoginCurrent week now (loggedInAt (8 * 24 * 3600)) `shouldBe` False
    it "rejects a missing or invalid login time" $ do
      isLoginCurrent week now Nothing `shouldBe` False
      isLoginCurrent week now (Just "") `shouldBe` False
      isLoginCurrent week now (Just "yesterday") `shouldBe` False
  withApp $ it "keeps a current login" $ do
    userEntity <- createUser "foo"
    authenticateAs userEntity
    checkRoute HomeR
    checkRoute HomeR
  -- A zero maximum age expires logins right away.
  withAppSettings (\settings -> settings { appSessionMaxAge = 0 }) $
    it "logs out an expired login" $ do
      userEntity <- createUser "foo"
      authenticateAs userEntity
      -- Redirected to the login page, which is enough of a notice.
      checkRouteIs HomeR 303
      followRedirectOK
      bodyNotContains "Your login has expired"
      -- And the logout is permanent.
      checkRouteIs HomeR 303
  withAppSettings (\settings -> settings { appSessionMaxAge = 0 }) $
    it "tells about an expired login on the page showing it" $ do
      userEntity <- createUser "foo"
      authenticateAs userEntity
      -- The login page doesn't need a login.
      checkRoute $ AuthR LoginR
      bodyContains "Your login has expired"
      -- Once.
      checkRoute $ AuthR LoginR
      bodyNotContains "Your login has expired"
      checkPageNotices []
  withAppSettings (\settings -> settings { appSessionMaxAge = 0 }) $
    it "logs out an expired login found by a JSON request" $ do
      userEntity <- createUser "foo"
      authenticateAs userEntity
      request $ do
        setUrl StatusRescanR
        addRequestHeader ("Accept", "application/json")
      statusIs 401
      -- Already logged out, so the next page has nothing to tell.
      checkRoute $ AuthR LoginR
      bodyNotContains "Your login has expired"

sessionGenerationSpec :: Spec
sessionGenerationSpec = describe "session generation" $ do
  describe "isGenerationCurrent" $ do
    it "accepts the current generation" $ do
      isGenerationCurrent 0 (Just "0") `shouldBe` True
      isGenerationCurrent 3 (Just "3") `shouldBe` True
    it "rejects another generation" $ do
      isGenerationCurrent 1 (Just "0") `shouldBe` False
      isGenerationCurrent 0 (Just "1") `shouldBe` False
    it "treats a session without a generation as the initial one" $ do
      isGenerationCurrent 0 Nothing `shouldBe` True
      isGenerationCurrent 1 Nothing `shouldBe` False
    it "rejects an invalid generation" $ do
      isGenerationCurrent 0 (Just "") `shouldBe` False
      isGenerationCurrent 0 (Just "zero") `shouldBe` False
  describe "checks the HSTS header" $ do
    withAppSettings (\settings -> settings { appStrictTransportSecurity = True }) $
      it "lasts a year when enabled" $ do
        login
        checkRoute HomeR
        responseHsts >>= liftIO . (`shouldBe` Just "max-age=31536000; includeSubDomains")
    withAppSettings (\settings -> settings { appStrictTransportSecurity = True }) $ do
      it "is sent with static files" $ do
        get $ StaticR manifest_json
        statusIs 200
        responseHsts >>= liftIO . (`shouldBe` Just "max-age=31536000; includeSubDomains")
      it "is sent with errors" $ do
        get ("/no-such-page" :: Text)
        responseHsts >>= liftIO . (`shouldBe` Just "max-age=31536000; includeSubDomains")
    withApp $ it "is not sent when disabled" $ do
      login
      checkRoute HomeR
      responseHsts >>= liftIO . (`shouldBe` Nothing)
  withApp $ do
    let loggedIn = do
          userEntity <- createUser "foo"
          authenticateAs userEntity
          checkRoute HomeR
          return userEntity
    it "keeps the session while the generation is unchanged" $ do
      _ <- loggedIn
      checkRoute HomeR
    it "ends the session when the user is logged out everywhere" $ do
      _ <- loggedIn
      found <- runDB $ logoutUser "foo"
      liftIO $ found `shouldBe` True
      checkRouteIs HomeR 303
    it "ends the session when the password is changed" $ do
      userEntity <- loggedIn
      runDB $ addOrUpdateUser (entityVal userEntity) { userPassword = Just "new" }
      checkRouteIs HomeR 303
    it "doesn't bring back a session of a deleted user once restored" $ do
      userEntity <- loggedIn
      _ <- runDB $ deleteUser "foo"
      checkRouteIs HomeR 303
      runDB $ addOrUpdateUser (entityVal userEntity)
      restored <- runDB $ getBy (UniqueUser "foo")
      liftIO $ entityKey <$> restored `shouldBe` Just (entityKey userEntity)
      checkRouteIs HomeR 303
    it "accepts a new login after the generation changed" $ do
      userEntity <- loggedIn
      _ <- runDB $ logoutUser "foo"
      checkRouteIs HomeR 303
      authenticateAs userEntity
      checkRoute HomeR

isWithinRootSpec :: Spec
isWithinRootSpec = describe "isWithinRoot" $ do
  let root = "http://localhost:3000"
  it "accepts the root itself" $
    isWithinRoot root root `shouldBe` True
  it "accepts pages under the root" $ do
    isWithinRoot root "http://localhost:3000/" `shouldBe` True
    isWithinRoot root "http://localhost:3000/curate?x=1" `shouldBe` True
  it "rejects other sites" $ do
    isWithinRoot root "https://evil.example/" `shouldBe` False
    isWithinRoot root "http://localhost:3000.evil.example/" `shouldBe` False
    isWithinRoot root "http://localhost:3000@evil.example/" `shouldBe` False
    isWithinRoot root "http://localhost:30001/" `shouldBe` False
    isWithinRoot root "" `shouldBe` False
  prop "accepts any root itself" $ forAll anyText $ \r ->
    isWithinRoot r r
  prop "accepts any path under a root" $ forAll anyText $ \r ->
    forAll anyText $ \p -> isWithinRoot r (r <> "/" <> p)
  prop "rejects a root followed by anything but a slash" $
    forAll anyText $ \r -> forAll anyText $ \s ->
      not (null s) && not ("/" `isPrefixOf` s) ==>
        not (isWithinRoot r (r <> s))
  prop "rejects URLs not starting with the root" $
    forAll anyText $ \r -> forAll anyText $ \u ->
      not (r `isPrefixOf` u) ==> not (isWithinRoot r u)
  where anyText = arbitrary :: Gen Text

passwordLoginSpec :: Spec
passwordLoginSpec = describe "password login" $ do
  it "creates a dummy user with a valid password hash, as strong as the default" $ do
    dummy <- makeDummyLoginUser
    passwordStrength . encodeUtf8 <$> userPassword dummy `shouldBe` Just defaultStrength
    validatePass dummy "" `shouldBe` Just False
    validatePass dummy "password" `shouldBe` Just False
  it "creates a dummy user with a different password each time" $ do
    dummy1 <- makeDummyLoginUser
    dummy2 <- makeDummyLoginUser
    userPassword dummy1 `shouldNotBe` userPassword dummy2
  withApp $ do
    let createUserWithPassword = do
          user <- setPassword "secret" User { userName = "user", userPassword = Nothing
                                            , userDeleted = False
                                            , userGeneration = 0 }
          runDB $ insert_ user
    it "logs in with the right password" $ do
      createUserWithPassword
      passwordLogin "user" "secret"
      statusIs 303
      checkRouteIs HomeR 200
    it "refuses a wrong password" $ do
      createUserWithPassword
      passwordLogin "user" "wrong"
      checkLoginFailed
    it "refuses an unknown user" $ do
      createUserWithPassword
      passwordLogin "unknown" "secret"
      checkLoginFailed
    it "refuses a user without a password" $ do
      _ <- createUser "nopassword"
      passwordLogin "nopassword" ""
      checkLoginFailed
    it "logs in from the page of a failed login, to the page before it" $ do
      createUserWithPassword
      getWithReferer (AuthR LoginR) "http://localhost:3000/curate"
      request $ do
        setMethod "POST"
        setUrl $ AuthR $ PluginR "hashdb" ["login"]
        addPostParam "username" "user"
        addPostParam "password" "wrong"
        addToken_ "form[action$=/hashdb/login] "
      statusIs 200
      -- With the form of that page.
      request $ do
        setMethod "POST"
        setUrl $ AuthR $ PluginR "hashdb" ["login"]
        addPostParam "username" "user"
        addPostParam "password" "secret"
        addToken_ "form[action$=/hashdb/login] "
      statusIs 303
      responseLocation >>= liftIO . (`shouldBe` Just "http://localhost:3000/curate")
    it "refuses a deleted user" $ do
      createUserWithPassword
      runDB $ updateWhere [UserName ==. "user"] [UserDeleted =. True]
      passwordLogin "user" "secret"
      checkLoginFailed

appSpec :: Spec
appSpec = parallel $ withApp $ do
  describe "checks view pages set their cookie" $ do
    forM_ handlerView $ \(route, symbol) ->
      it ("validates route " ++ show route) $ do
      login
      checkRoute route
      checkViewCookie $ Just symbol
  describe "checks the views of the folders set their own cookie" $
    forM_ [minBound .. maxBound] $ \view ->
      it ("validates view " ++ show view) $ do
        login
        checkRoute $ foldersViewRoute view
        checkFoldersViewCookie $ Just view
        -- The last image view is another matter.
        checkViewCookie Nothing
  it "checks that a view of the folders asked not to be remembered isn't" $ do
    login
    checkRouteIsWithParams ListFoldersR [(keepViewParam, "1")] 200
    checkFoldersViewCookie Nothing
    checkRoute BrowseFoldersR
    checkFoldersViewCookie $ Just FoldersCovers
    checkRouteIsWithParams ListFoldersR [(keepViewParam, "1")] 200
    checkFoldersViewCookie Nothing
    -- So the covers are still the view to show.
    get $ SearchFoldersByYearR "1900"
    assertHeader "Location" "http://localhost:3000/search/folders/covers?q=year%3A1900"
  it "checks that the image views don't set the view of the folders" $ do
    login
    forM_ handlerView $ \(route, _) -> do
      checkRoute route
      checkFoldersViewCookie Nothing
      checkFolderViewCookie Nothing
  describe "checks the views of a folder set their own cookie" $
    forM_ [minBound .. maxBound] $ \view ->
      it ("validates view " ++ show view) $ do
        config <- ctxConfig . appContext <$> getTestYesod
        injectImages [ exifImage config "a" "b" id ]
        login
        checkRoute $ folderViewRoute view "a"
        checkFolderViewCookie $ Just view
        -- The other views are another matter.
        checkViewCookie Nothing
        checkFoldersViewCookie Nothing
  it "checks that a view of a folder asked not to be remembered isn't" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    injectImages [ exifImage config "a" "b" id ]
    login
    checkRouteIsWithParams (FolderDetailsR "a") [(keepViewParam, "1")] 200
    checkFolderViewCookie Nothing
  it "checks that the views of the folders don't set the view of a folder" $ do
    login
    forM_ [minBound .. maxBound] $ \view -> do
      checkRoute $ foldersViewRoute view
      checkFolderViewCookie Nothing
  it "checks that a normal handler doesn't reset the view mode" $ do
    login
    forM_ [CurateR, LensStatsR] $ \route -> do
      checkRoute route
      checkViewCookie Nothing
  describe "checks deleted users" $ do
    it "logs out a user deleted after logging in" $ do
      userEntity <- createUser "foo"
      authenticateAs userEntity
      checkRoute HomeR
      runDB $ update (entityKey userEntity) [UserDeleted =. True]
      checkRouteIs HomeR 303
    it "doesn't give a deleted user's session to a new user" $ do
      userEntity <- createUser "foo"
      authenticateAs userEntity
      runDB $ update (entityKey userEntity) [UserDeleted =. True]
      newUser <- createUser "bar"
      liftIO $ entityKey newUser `shouldNotBe` entityKey userEntity
      checkRouteIs HomeR 303
  describe "checks the security cookie attributes" $ do
    it "sets the session cookie as SameSite=Lax" $ do
      get $ AuthR LoginR
      cookie <- responseCookie "_SESSION"
      liftIO $ (setCookieSameSite =<< cookie) `shouldBe` Just sameSiteLax
    it "does not set a CSRF cookie" $ do
      get $ AuthR LoginR
      cookie <- responseCookie $ BS8.pack "XSRF-TOKEN"
      liftIO $ isNothing cookie `shouldBe` True
  describe "checks CSRF protection on authentication" $ do
    it "rejects a login without a token" $ do
      userEntity <- createUser "foo"
      get $ AuthR LoginR
      request $ do
        setMethod "POST"
        addPostParam "ident" $ userName $ entityVal userEntity
        setUrl $ AuthR $ PluginR "dummy" []
      statusIs 403
      checkRouteIs HomeR 303
    it "accepts the token from the password login form" $ do
      get $ AuthR LoginR
      request $ do
        setMethod "POST"
        setUrl $ AuthR $ PluginR "hashdb" ["login"]
        addPostParam "username" "foo"
        addPostParam "password" "bar"
        addToken_ "form[action$=/hashdb/login] "
      -- The credentials are wrong, but they got as far as being checked.
      statusIs 200
      bodyContains "Invalid username/password combination"
    it "rejects a password login without a token" $ do
      get $ AuthR LoginR
      request $ do
        setMethod "POST"
        setUrl $ AuthR $ PluginR "hashdb" ["login"]
        addPostParam "username" "foo"
        addPostParam "password" "bar"
      statusIs 403
    it "redirects an anonymous write to login, instead of rejecting it" $ do
      get $ AuthR LoginR
      post ReloadR
      statusIs 303
    it "keeps the token while logged in" $ do
      login
      checkRoute HomeR
      tokenBefore <- pageCsrfToken
      checkRoute CurateR
      tokenAfter <- pageCsrfToken
      liftIO $ tokenAfter `shouldBe` tokenBefore
    it "replaces the token when logging in" $ do
      userEntity <- createUser "foo"
      get $ AuthR LoginR
      tokenBefore <- pageCsrfToken
      authenticateAs userEntity
      checkRoute HomeR
      tokenAfter <- pageCsrfToken
      liftIO $ tokenAfter `shouldNotBe` tokenBefore
    it "no longer accepts the token from before logging in" $ do
      userEntity <- createUser "foo"
      get $ AuthR LoginR
      tokenBefore <- pageCsrfToken
      authenticateAs userEntity
      request $ do
        setMethod "POST"
        setUrl ReloadR
        addCsrfHeader tokenBefore
      statusIs 403
      checkRoute HomeR
      performWithToken "POST" ReloadR
      statusIs 303
    it "replaces the token when logging out" $ do
      login
      checkRoute HomeR
      tokenBefore <- pageCsrfToken
      request $ do
        setMethod "POST"
        setUrl $ AuthR LogoutR
        addToken_ "form[action$=/auth/logout] "
      statusIs 303
      get $ AuthR LoginR
      tokenAfter <- pageCsrfToken
      liftIO $ tokenAfter `shouldNotBe` tokenBefore
    it "allows logging out via the button in the page layout" $ do
      login
      checkRoute HomeR
      request $ do
        setMethod "POST"
        setUrl $ AuthR LogoutR
        addToken_ "form[action$=/auth/logout] "
      statusIs 303
      checkRouteIs HomeR 303
    it "still allows logging out via the logout page" $ do
      login
      checkRoute $ AuthR LogoutR
      request $ do
        setMethod "POST"
        setUrl $ AuthR LogoutR
        addToken
      statusIs 303
      checkRouteIs HomeR 303
  describe "checks the redirect after login" $ do
    it "returns to a referring page of this site" $ do
      userEntity <- createUser "foo"
      getWithReferer (AuthR LoginR) "http://localhost:3000/curate"
      authenticateAs userEntity
      statusIs 303
      location <- responseLocation
      liftIO $ location `shouldBe` Just "http://localhost:3000/curate"
    forM_ [ "https://evil.example/fake-login"
          , "http://localhost:3000.evil.example/fake-login"
          , "http://localhost:3000@evil.example/fake-login"
          ] $ \referer ->
      it ("ignores the referer " ++ show referer) $ do
        userEntity <- createUser "foo"
        getWithReferer (AuthR LoginR) referer
        authenticateAs userEntity
        statusIs 303
        location <- responseLocation
        liftIO $ location `shouldBe` Just "http://localhost:3000/"
    -- E.g. after following the navigation bar's links to it from the
    -- login page itself: back to it would only show its form again; or
    -- from the page of a failed login, at the password plugin's
    -- address, which only takes posts.
    forM_ [ "http://localhost:3000/auth/login"
          , "http://localhost:3000/auth/page/hashdb/login"
          ] $ \referer ->
      it ("ignores the login page as the referer, at " ++ show referer) $ do
        userEntity <- createUser "foo"
        getWithReferer (AuthR LoginR) referer
        authenticateAs userEntity
        statusIs 303
        location <- responseLocation
        liftIO $ location `shouldBe` Just "http://localhost:3000/"
    it "ignores the referer when logging out" $ do
      login
      getWithReferer (AuthR LogoutR) "https://evil.example/fake-login"
      request $ do
        setMethod "POST"
        setUrl $ AuthR LogoutR
        addToken
      statusIs 303
      location <- responseLocation
      liftIO $ location `shouldBe` Just "http://localhost:3000/auth/login"
  describe "renders no inline scripts, so that the CSP can forbid them" $
    forM_ htmlPages $ \route ->
      it ("on " ++ show route) $ do
        login
        checkRoute route
        scripts <- htmlQuery "script"
        let inline = filter (null . attribute "src" . fromDocument . parseLBS) scripts
        liftIO $ inline `shouldBe` []
  describe "links to scripts and style sheets that are served" $
    forM_ htmlPages $ \route ->
      it ("on " ++ show route) $ do
        login
        checkRoute route
        let attrs sel name = do
              elems <- htmlQuery sel
              return $ concatMap (attribute name . fromDocument . parseLBS) elems
        scripts <- attrs "script" "src"
        links <- attrs "link" "href"
        let urls = scripts ++ links
        liftIO $ urls `shouldSatisfy` (not . null)
        forM_ urls $ \url -> do
          get url
          statusIs 200
  describe "has a container for notifications (see js/toast.ts)" $
    forM_ htmlPages $ \route ->
      it ("on " ++ show route) $ do
        login
        checkRoute route
        htmlCount "#toast-container" 1
  describe "checks the security policy" $ do
    forM_ htmlPages $ \route ->
      it ("is sent with " ++ show route) $ do
        login
        checkRoute route
        checkSecurityPolicy
    it "is sent to anonymous users" $ do
      get $ AuthR LoginR
      checkSecurityPolicy
    it "is sent with error pages" $ do
      login
      get ("/no-such-page" :: Text)
      statusIs 404
      checkSecurityPolicy
  describe "checks the nosniff header" $ do
    it "is sent with pages" $ do
      login
      checkRoute HomeR
      responseNoSniff
    it "is sent with error pages" $ do
      login
      get ("/no-such-page" :: Text)
      statusIs 404
      responseNoSniff
  describe "checks the referrer policy" $ do
    let responseReferrerPolicy = withResponse $ \response ->
          liftIO $ lookup "Referrer-Policy" (simpleHeaders response)
            `shouldBe` Just "same-origin"
    it "is sent with pages" $ do
      login
      checkRoute HomeR
      responseReferrerPolicy
    it "is sent with error pages" $ do
      login
      get ("/no-such-page" :: Text)
      statusIs 404
      responseReferrerPolicy
  describe "checks the caching headers" $ do
    let responseNoCache = withResponse $ \response -> liftIO $
          lookup "Cache-Control" (simpleHeaders response)
            `shouldBe` Just "private, no-cache"
    forM_ htmlPages $ \route ->
      it ("forbids shared caching on " ++ show route) $ do
        login
        checkRoute route
        responseNoCache
    it "forbids shared caching for anonymous users" $ do
      get $ AuthR LoginR
      statusIs 200
      responseNoCache
    it "forbids shared caching on error pages" $ do
      login
      get ("/no-such-page" :: Text)
      statusIs 404
      responseNoCache
    it "forbids shared caching on missing static files" $ do
      login
      -- Both missing files, and paths outside the subsite's own.
      forM_ ["/static/res/no-such-file", "/static/no-such-file" :: Text] $ \path -> do
        get path
        statusIs 404
        responseNoCache
    it "keeps the favicon browser-cacheable, but not publicly" $ do
      checkRoute FaviconR
      withResponse $ \response -> liftIO $ do
        let hdrs = simpleHeaders response
        lookup "Cache-Control" hdrs `shouldBe` Just "private, max-age=2592000"
    it "leaves static files cacheable" $ do
      get $ StaticR manifest_json
      statusIs 200
      withResponse $ \response -> liftIO $
        lookup "Cache-Control" (simpleHeaders response)
          `shouldNotSatisfy` maybe False ("no-cache" `isInfixOf`)
