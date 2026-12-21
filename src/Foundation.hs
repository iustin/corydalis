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

{-# LANGUAGE CPP                   #-}
{-# LANGUAGE FlexibleContexts      #-}
{-# LANGUAGE InstanceSigs          #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NoImplicitPrelude     #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE TemplateHaskell       #-}
{-# LANGUAGE TypeFamilies          #-}
{-# LANGUAGE TypeOperators         #-}
{-# LANGUAGE ViewPatterns          #-}

module Foundation
  ( App(..)
  , appWarnings
  , Handler
  , Widget
  , Route(..)
  , resourcesApp
  , unsafeHandler
  , getConfig
  , getPics
  , liveRescanStatus
  , getContext
  , getLastViewMode
  , foldersView
  , foldersViewRoute
  , getLastFoldersView
  , getFoldersRoute
  , keepViewParam
  , searchTextParam
  , folderView
  , folderViewRoute
  , getLastFolderView
  , getFolderRoute
  , clientSessionKeyFile
  , isWithinRoot
  , setSameOriginUltDestReferer
  , alwaysRequiresAuthentication
  , isPagePart
  , hasAccessToStoragePaths
  , hstsHeaderValue
  , makeDummyLoginUser
  , loginTimeKey
  , isLoginCurrent
  , isGenerationCurrent
  ) where

import           Data.Time            (NominalDiffTime, diffUTCTime)
import           Data.Time.Clock.POSIX (posixSecondsToUTCTime,
                                        utcTimeToPOSIXSeconds)
import           Data.Type.Equality
import           Database.Persist.Sql (ConnectionPool, runSqlPool)
import           Import.NoFoundation
import           Text.Hamlet          (hamletFile)
import           Text.Jasmine         (minifym)

#ifdef DEVELOPMENT
import           Yesod.Auth.Dummy
#endif

import           Yesod.Auth.HashDB    (authHashDBWithForm, setPassword,
                                       validatePass)
import           Yesod.Auth.Util.PasswordStore (exportSalt, genSaltIO)

import           Yesod.Auth.Message
import           Yesod.Core.Types     (Logger)
import qualified Yesod.Core.Unsafe    as Unsafe
import           Yesod.EmbeddedStatic (EmbeddedStatic, embedStaticContent)

import qualified Data.Map.Strict      as Map
import qualified Data.Text.Short      as TS


import           Cache                (CacheLock)
import           Handler.Cookies
import           Indexer
import           Repository
import           Repository.Scan
import           Repository.State
import           Utils.Logging        (sanitizeLogStr)
import           Utils.Notices        (Notice (..), NoticeKind (..),
                                       addNotice, noticeKindName,
                                       noticesJson, pageNotices)
import           Utils.Session        (requestNewCsrfToken,
                                       rotatingCsrfSessions)
import           Utils.TimeZone       (ZoneSources)

-- | The foundation datatype for your application. This can be a good place to
-- keep settings and values requiring initialization before your application
-- starts running, such as database connections. Every handler will have
-- access to the data present here.
data App = App
    { appSettings    :: AppSettings
    , appStatic      :: EmbeddedStatic -- ^ The static files' subsite.
    , appConnPool    :: ConnectionPool -- ^ Database connection pool.
    , appHttpManager :: Manager
    , appLogger      :: Logger
    , appContext     :: Context Repository SearchCache
    , appDummyLoginUser :: User -- ^ See 'makeDummyLoginUser'.
    , appCacheLock   :: CacheLock -- ^ Held while the application runs.
    , appZoneSources :: ZoneSources
      -- ^ Where the time zone comes from (the environment, as at
      -- start-up).
    , appZoneWarning :: Maybe Text
      -- ^ Why the time zone can't be the one meant, if so (see
      -- 'Utils.TimeZone.zoneWarning').
    }

-- | The warnings about the configuration: about the settings (see
-- 'settingsWarnings'), and about the server's time zone.
appWarnings :: App -> [Text]
appWarnings app =
  settingsWarnings (appSettings app) ++ maybeToList (appZoneWarning app)

-- This is where we define all of the routes in our application. For a full
-- explanation of the syntax, please see:
-- http://www.yesodweb.com/book/routing-and-handlers
--
-- Note that this is really half the story; in Application.hs, mkYesodDispatch
-- generates the rest of the code. Please see the following documentation
-- for an explanation for this split:
-- http://www.yesodweb.com/book/scaffolding-and-the-site-template#scaffolding-and-the-site-template_foundation_and_application_modules
--
-- This function also generates the following type synonyms:
-- type Handler = HandlerT App IO
-- type Widget = WidgetT App IO ()
mkYesodData "App" $(parseRoutesFile "config/routes")

sessionTimeout :: Int
sessionTimeout = 120

-- | The HSTS header's value: browsers remember to only use HTTPS for a
-- year (the usual value), for the subdomains too.
hstsHeaderValue :: ByteString
hstsHeaderValue =
  "max-age=" <> encodeUtf8 (tshow (365 * 24 * 3600 :: Int)) <> "; includeSubDomains"

data PageStyle
  = PageBasic  -- ^ Only the most basic CSS/JS. Also sortable tables,
               -- which are small.
  | PageView   -- ^ A page with our viewer.
  | PagePlot   -- ^ A page with plotly and tableviewer.
  | PageGrid   -- ^ A page with the image grid (infinite scroll).

-- | The style sheet of all the pages: Bootstrap, Font Awesome and ours,
-- bundled by esbuild (see @css/bundle.css@).
pageCSSResources :: Widget
pageCSSResources = addStylesheet $ StaticR css_bundle_css

pageJSResources :: PageStyle -> Route EmbeddedStatic
pageJSResources PageBasic = js_bundle_basic_js
pageJSResources PageView  = js_viewer_js
pageJSResources PagePlot  = js_bundle_plot_js
pageJSResources PageGrid  = js_imagegrid_js

routeStyle :: Route App -> PageStyle
routeStyle AboutR                 = PageBasic
routeStyle AuthR{}                = PageBasic
routeStyle BrowseFoldersR         = PageBasic
routeStyle BrowseImagesR{}        = PageGrid
routeStyle GridPageR{}            = PageGrid
routeStyle CameraInfoR{}          = PagePlot
routeStyle CameraStatsR           = PagePlot
routeStyle CurateR                = PagePlot
routeStyle CurateFolderEventR{}   = PageBasic
routeStyle CurateFolderEventYamlR{} = PageBasic
routeStyle CurateEventsR          = PageBasic
routeStyle FaviconR               = PageBasic
routeStyle FlaggedImagesListR     = PageBasic
routeStyle FlaggedImagesR         = PageBasic
routeStyle FolderDetailsR{}       = PageBasic
routeStyle FolderListR{}          = PageBasic
routeStyle FolderR{}              = PageBasic
routeStyle HomeR                  = PageBasic
routeStyle ImageBytesR{}          = PageBasic
routeStyle ImageFlagR{}           = PageBasic
routeStyle ImageInfoR{}           = PageBasic
routeStyle ImageMetadataR{}       = PageBasic
routeStyle ImageR{}               = PageBasic
routeStyle ImageRecordR{}         = PageBasic
routeStyle LensInfoR{}            = PagePlot
routeStyle LensStatsR             = PagePlot
routeStyle ListFoldersR           = PageBasic
routeStyle ListImagesR            = PageBasic
routeStyle ListItemsR{}           = PageBasic
routeStyle MovieBytesR{}          = PageBasic
routeStyle RandomImageInfoR       = PageBasic
routeStyle ReloadR                = PageBasic
routeStyle RobotsR                = PageBasic
routeStyle SearchFoldersByYearR{} = PageBasic
routeStyle SearchFoldersNoYearR   = PageBasic
routeStyle SearchR                = PageBasic
routeStyle SearchHelpR            = PageBasic
routeStyle SearchCompleteR        = PageBasic
routeStyle SettingsR              = PageBasic
routeStyle StaticR{}              = PageBasic
routeStyle StatusR                = PageBasic
routeStyle StatusErrorsR          = PageBasic
routeStyle StatusLiveR            = PageBasic
routeStyle StatusRescanR          = PageBasic
routeStyle ViewR{}                = PageView
routeStyle SearchViewR            = PageBasic

viewMode :: Route App -> Maybe ViewMode
viewMode ListFoldersR     = Nothing
viewMode ListImagesR      = Just ViewImagesList
viewMode BrowseImagesR {} = Just ViewImagesGrid
viewMode SearchViewR {}   = Just ViewSingleImage
viewMode ViewR {}         = Just ViewSingleImage
viewMode _                = Nothing

-- | The view of the folders list that a route shows, if any.
foldersView :: Route App -> Maybe FoldersView
foldersView BrowseFoldersR = Just FoldersCovers
foldersView ListFoldersR   = Just FoldersList
foldersView _              = Nothing

-- | The route of a view of the folders list.
foldersViewRoute :: FoldersView -> Route App
foldersViewRoute FoldersCovers = BrowseFoldersR
foldersViewRoute FoldersList   = ListFoldersR

-- | The view of the folders list this browser showed last: the covers,
-- if none yet.
getLastFoldersView :: Handler FoldersView
getLastFoldersView = do
  cookie <- lookupCookie foldersViewCookieName
  return . fromMaybe FoldersCovers $ cookie >>= parseFoldersView

-- | The parameter of a link to a view of the folders list, or of a
-- folder's page, that says not to remember the view as the one shown
-- last: for the links that lead to a view because of what it has,
-- such as the item of a month's folded folders, which are in the
-- list, or the warning for a folder's untracked files, which are in
-- its details. As every parameter but the text of the search, it is
-- not read as a search, nor kept by a page's own links (see
-- @getAtomParams@ in "Handler.Utils").
keepViewParam :: Text
keepViewParam = "keep-view"

-- | The parameter of an address that holds a search as text, in the
-- search language (see "SearchLanguage").
searchTextParam :: Text
searchTextParam = "q"

-- | Where links to the folders found by a search lead: the view of
-- the folders list this browser showed last.
getFoldersRoute :: Handler (Route App)
getFoldersRoute = foldersViewRoute <$> getLastFoldersView

-- | The view of a folder's page that a route shows, if any.
folderView :: Route App -> Maybe FolderView
folderView FolderR{}        = Just FolderGrid
folderView FolderListR{}    = Just FolderList
folderView FolderDetailsR{} = Just FolderDetails
folderView _                = Nothing

-- | The route of a view of a folder's page.
folderViewRoute :: FolderView -> ShortText -> Route App
folderViewRoute FolderGrid    = FolderR
folderViewRoute FolderList    = FolderListR
folderViewRoute FolderDetails = FolderDetailsR

-- | The view of a folder's page this browser showed last: the grid,
-- if none yet.
getLastFolderView :: Handler FolderView
getLastFolderView = do
  cookie <- lookupCookie folderViewCookieName
  return . fromMaybe FolderGrid $ cookie >>= parseFolderView

-- | Where links to a folder lead: the view of a folder's page this
-- browser showed last.
getFolderRoute :: Handler (ShortText -> Route App)
getFolderRoute = folderViewRoute <$> getLastFolderView

getLastViewMode :: Handler (Maybe ViewMode)
getLastViewMode = do
  cookie <- lookupCookie viewCookieName
  return $ cookie >>= parseViewMode

setViewMode :: Bool -> ViewMode -> Handler ()
setViewMode secureCookies vm =
  setCookie $ lastViewCookie secureCookies vm

clientSessionKeyFile :: FilePath
clientSessionKeyFile = "config/client_session_key.aes"

-- Please see the documentation for the Yesod typeclass. There are a number
-- of settings which can be configured by overriding methods here.
instance Yesod App where
    -- Controls the base of generated URLs. For more information on modifying,
    -- see: https://github.com/yesodweb/yesod/wiki/Overriding-approot
    approot = ApprootRequest $ \app req ->
        fromMaybe (getApprootText guessApproot app req) (appRoot $ appSettings app)

    -- Store session data on the client in encrypted cookies,
    -- default session idle timeout is 120 minutes
    makeSessionBackend app =
      (if appSecureSessions $ appSettings app
        then sslOnlySessions
        else id) $
      laxSameSiteSessions $
      rotatingCsrfSessions $
      Just <$> defaultClientSessionBackend sessionTimeout clientSessionKeyFile

    -- Yesod Middleware allows you to run code before and after each handler function.
    -- The defaultYesodMiddleware adds the response header "Vary: Accept, Accept-Language" and performs authorization checks.
    -- The defaultCsrfCheckMiddleware validates that incoming write requests
    -- include the session's CSRF token in either a header or POST parameter.
    -- Forms embed the token in a hidden field, and JavaScript reads it from
    -- the csrf-token meta tag in the page layout; no CSRF cookie is set.
    -- For details, see the CSRF documentation in the Yesod.Core.Handler module of the yesod-core package.
    yesodMiddleware =
      pagePartMiddleware . defaultYesodMiddleware . defaultCsrfCheckMiddleware

    defaultLayout widget = do
        is_auth <- isJust <$> maybeAuthId
        repo <- getPics
        app <- getYesod
        let settings = appSettings app
            warnings = appWarnings app
            repoState = repoStatus repo
            summary = statusSummary warnings repo
        -- As for the repository status, only logged in users see a
        -- rescan in progress.
        rescan <- if is_auth then rescanProgress repo else return Nothing
        let rescanActive = if isJust rescan then "true" else "false"::Text

        -- Get the breadcrumbs, as defined in the YesodBreadcrumbs instance.
        (title, parents) <- breadcrumbs

        -- We break up the default layout into two components:
        -- default-layout is the contents of the body tag, and
        -- layout-wrapper is the entire page. Since the final value
        -- passed to hamletToRepHtml cannot be a widget, this allows
        -- you to use normal widget features in default-layout.

        let secureCookies = appSecureSessions settings
        route <- getCurrentRoute
        forM_ (route >>= viewMode) (setViewMode secureCookies)
        keepView <- isJust <$> lookupGetParam keepViewParam
        unless keepView $ do
          forM_ (route >>= foldersView) (setCookie . foldersViewCookie secureCookies)
          forM_ (route >>= folderView) (setCookie . folderViewCookie secureCookies)

        pc <- widgetToPageContent $ do
          -- Ship the CSS bundle and the page-specific JS bundle.
          case route of
            Nothing -> return ()
            Just r -> do
              let style = routeStyle r
                  js_entrypoint = StaticR $ pageJSResources style
              pageCSSResources
              addScriptAttrs js_entrypoint [("type", "module")]
          $(widgetFile "default-layout")

        let inflist = [1..]::[Int]
            isViewer = case route of
                Just (ViewR _ _) -> True
                _                -> False
            crumbsVisibilityClasses =
              -- For viewer, where the structure is year -> folder ->
              -- image -> View, we want to first (at small sizes) show
              -- just the folder, since it has the most meaning, and later
              -- show all.
              if isViewer then "d-lg-block":"d-sm-block":repeat "d-md-block"
              else repeat "d-sm-block"::[Text]
            currentItemVisibilityClass =
              if isViewer then "" else "d-sm-block"::Text
            parentsIdx = zip3 inflist parents crumbsVisibilityClasses

        mtok <- reqToken <$> getRequest
        -- The search that the address has as text, as it is there.
        -- `/search` and the links of a page write it as the language
        -- does, so that is what the pages of a search show; a text
        -- that can't be read is there as it was typed.
        searchText <- fromMaybe "" <$> lookupGetParam searchTextParam
        -- Whether the navigation bar's search box gets the address
        -- of the suggestions. A visitor who must log in first gets
        -- none: the login page has the box too, and 'SearchCompleteR'
        -- would refuse each of its requests.
        maySuggest <- (== Authorized) <$> isAuthorized SearchCompleteR False
        -- Read last, so that all the page's notices are included, also
        -- those added above (e.g. the expired login, found by
        -- maybeAuthId) or by the page's widget.
        notices <- pageNotices
        -- The messages sessions held before notices: nothing reads them
        -- now, so they would stay. TODO: remove after the next release.
        mapM_ deleteSession ["_MSG", "_MSG_TYPE"]
        withUrlRenderer $(hamletFile "templates/layout-wrapper.hamlet")

    -- The page to be redirected to when authentication is required.
    authRoute _ = Just $ AuthR LoginR

    -- Routes not requiring authentication.
    isAuthorized (AuthR _) _   = return Authorized
    isAuthorized FaviconR _    = return Authorized
    isAuthorized RobotsR _     = return Authorized
    isAuthorized (StaticR _) _ = return Authorized

    -- Reload route always requires authentication.
    isAuthorized ReloadR _     = isAuthenticated
    -- As do some read-only pages, even on public sites.
    isAuthorized route _
      | alwaysRequiresAuthentication route = isAuthenticated
    -- And any other handlers that get a "write" action.
    isAuthorized _       True  = isAuthenticated

    -- Whether all other read-only routes require authentication or
    -- not depends on the build flag. In any case, all authenticated
    -- users are authorized.
    isAuthorized _       False =
#ifdef PUBLIC_SITE
      return Authorized
#else
      isAuthenticated
#endif

    -- Style sheets and scripts generated by widgets (none currently)
    -- are kept in memory by the static subsite (until the server
    -- stops), and served from it, named based on a hash of their
    -- content. This allows expiration dates to be set far in the
    -- future without worry of users receiving stale content.
    addStaticContent = embedStaticContent appStatic StaticR minifym

    -- What messages should be logged. The following includes all messages when
    -- in development, and warnings and errors in production.
    shouldLogIO app _source level = return $
        appShouldLogAll (appSettings app)
            || level >= appLogLevel (appSettings app)

    makeLogger = return . appLogger

    -- Escapes the messages (see "Utils.Logging"); otherwise as the
    -- default.
    messageLoggerSource app logger loc source level =
      defaultMessageLoggerSource (shouldLogIO app) logger loc source level
      . sanitizeLogStr

    -- Provide proper Bootstrap styling for default displays, like
    -- error pages.
    defaultMessageWidget title body = $(widgetFile "message-widget")

-- | The breadcrumb of a folder's page, whatever its view: the folder,
-- under its year.
folderBreadcrumb :: ShortText -> Handler (Text, Maybe (Route App))
folderBreadcrumb name = do
  pics <- getPics
  let r = maybe SearchFoldersNoYearR (SearchFoldersByYearR . sformat int . pdYear) $
          Map.lookup name (repoDirs pics)
  return (TS.toText name, Just r)

-- | The breadcrumb of an image's page, whatever its view: the image,
-- under its folder (in the folder's last view).
imageBreadcrumb :: ShortText -> ImageName -> Handler (Text, Maybe (Route App))
imageBreadcrumb folder image = do
  folderR <- getFolderRoute
  return (TS.toText $ unImageName image, Just (folderR folder))

-- Define breadcrumbs.
instance YesodBreadcrumbs App where
  breadcrumb (StaticR _)    = return ("Static route" , Nothing)
  breadcrumb FaviconR       = return ("Favicon"      , Nothing)
  breadcrumb RobotsR        = return ("Robots"       , Nothing)
  breadcrumb (AuthR _)      = return ("Auth"         , Nothing)
  breadcrumb HomeR          = return ("Home"         , Nothing)
  breadcrumb CurateR        = return ("Curate"       , Nothing)
  breadcrumb ReloadR        = return ("Reload cache" , Nothing)
  breadcrumb StatusR        = return ("Status"       , Nothing)
  breadcrumb StatusErrorsR  = return ("Errors"       , Just StatusR)
  breadcrumb StatusLiveR    = return ("Live"         , Just StatusR)
  breadcrumb StatusRescanR  = return ("Rescan"       , Just StatusR)
  breadcrumb (FolderR name) = folderBreadcrumb name
  breadcrumb (FolderListR name) = folderBreadcrumb name
  breadcrumb (FolderDetailsR name) = folderBreadcrumb name
  breadcrumb (SearchFoldersByYearR year) = return (year, Nothing)
  breadcrumb SearchFoldersNoYearR = return ("?", Nothing)

  breadcrumb (ImageR folder imname) = imageBreadcrumb folder imname
  breadcrumb (ImageMetadataR folder imname) = imageBreadcrumb folder imname
  breadcrumb (ImageRecordR folder imname) = imageBreadcrumb folder imname
  breadcrumb (ViewR folder image) = return ("Viewer",
                                             Just (ImageR folder image))
  breadcrumb (ImageBytesR _ image) = return ("Bytes of " <> TS.toText (unImageName image),
                                              Nothing)
  breadcrumb (MovieBytesR _ image) = return ("Movie component of " <> TS.toText (unImageName image),
                                              Nothing)
  breadcrumb (ImageInfoR _ image) = return ("Information for " <> TS.toText (unImageName image),
                                                  Nothing)
  breadcrumb RandomImageInfoR = return ("Random image", Nothing)
  breadcrumb BrowseFoldersR = return ("Folders", Nothing)
  breadcrumb ListFoldersR = return ("Folders", Nothing)
  breadcrumb ListImagesR  = return ("Listing images", Nothing)
  breadcrumb (BrowseImagesR _)   = return ("Search images",     Nothing)
  breadcrumb (GridPageR _)       = return ("Search images",     Nothing)
  breadcrumb SearchR             = return ("Search",            Nothing)
  breadcrumb SearchHelpR         = return ("Search help",       Nothing)
  breadcrumb SearchCompleteR     = return ("Search suggestions", Nothing)
  breadcrumb SearchViewR         = return ("View images by search", Nothing)
  breadcrumb SettingsR           = return ("Settings",          Nothing)
  breadcrumb LensStatsR          = return ("Lens statistics",   Just CurateR)
  breadcrumb CameraStatsR        = return ("Camera statistics", Just CurateR)
  breadcrumb (LensInfoR image)   = return (TS.toText image,     Just LensStatsR)
  breadcrumb (CameraInfoR image) = return (TS.toText image,     Just CameraStatsR)
  breadcrumb (ListItemsR atom)   =
    return ("Listing " <> atomTypeDescriptions atom, Nothing)
  breadcrumb FlaggedImagesR = return ("Flagged images" , Just CurateR)
  breadcrumb CurateEventsR = return ("Folder events" , Just CurateR)
  breadcrumb (CurateFolderEventR name) = return (TS.toText name, Just CurateEventsR)
  breadcrumb (CurateFolderEventYamlR name) = return ("corydalis.yaml", Just (CurateFolderEventR name))
  breadcrumb FlaggedImagesListR = return ("Flagged images list" , Just FlaggedImagesR)
  breadcrumb (ImageFlagR folder image) = return ("Update image flag", Just (ImageR folder image))
  breadcrumb AboutR = return ("About", Nothing)

-- How to run database actions.
instance YesodPersist App where
    type YesodPersistBackend App = SqlBackend
    runDB action = do
        master <- getYesod
        runSqlPool action $ appConnPool master

instance YesodPersistRunner App where
    getDBRunner = defaultGetDBRunner appConnPool

instance YesodAuth App where
    type AuthId App = UserId

    -- Where to send a user after successful login
    loginDest _ = HomeR
    -- Where to send a user after logout
    logoutDest _ = AuthR LoginR
    -- Don't let yesod-auth override the above two destinations with any
    -- Referer: header, as that can point to another site (open redirect).
    -- Instead, the login page does this for same-origin referers only.
    redirectToReferer _ = False

    loginHandler = do
      liftHandler setSameOriginUltDestReferer
      defaultLoginHandler

    -- Login errors (e.g. a wrong password) show the login page again,
    -- as the reply, with the error as a notice; by default, they
    -- redirect to it, with the error kept in the session until shown.
    -- The destination is ignored, as all errors go to the login page
    -- (that of the password login, and those of 'setCredsRedirect').
    onErrorHtml _ msg = liftHandler $ do
      addNotice NoticeDanger msg
      defaultLayout $ do
        setTitleI LoginTitle
        app <- getYesod
        mapM_ (`apLogin` AuthR) (authPlugins app)

    -- Records the login time, to limit the age of the session (see
    -- 'checkLoginAge'), and the user's session generation (see
    -- 'getAuthEntity'), and replaces the CSRF token, which could have
    -- been known before login (see "Utils.Session"); otherwise as the
    -- default.
    onLogin = do
      requestNewCsrfToken
      now <- liftIO getCurrentTime
      setSession loginTimeKey . tshow $
        (floor (utcTimeToPOSIXSeconds now) :: Int64)
      -- The user id is read from the session directly: going through
      -- maybeAuthId would also check the session generation, which is
      -- not set yet. Without a user (which shouldn't happen right after
      -- logging in), no generation is recorded, which only the initial
      -- generation accepts (see 'isGenerationCurrent').
      muid <- (>>= fromPathPiece) <$> lookupSession credsKey
      muser <- case muid of
        Just uid -> liftHandler . runDB $ get uid
        Nothing  -> return Nothing
      case muser of
        Just user -> setSession loginGenerationKey . tshow $ userGeneration user
        Nothing   -> return ()

    onLogout = do
      requestNewCsrfToken
      deleteSession loginTimeKey
      deleteSession loginGenerationKey

    maybeAuthId = do
      current <- liftHandler checkLoginAge
      if current
        then defaultMaybeAuthId
        else return Nothing

    authenticate :: (MonadHandler m, HandlerSite m ~ App)
                 => Creds App -> m (AuthenticationResult App)
    authenticate creds = liftHandler $ runDB $ do
      x <- getBy $ UniqueUser ident
      case x of
        Just (Entity uid user)
          | userDeleted user -> return $ UserError InvalidUsernamePass
          | otherwise        -> return $ Authenticated uid
        Nothing ->
#if DEVELOPMENT
          case credsPlugin creds of
            "dummy"  -> Authenticated <$> insert User
                        { userName = ident
                        , userPassword = Nothing
                        , userDeleted = False
                        , userGeneration = 0
                        }
            _ -> return $ UserError InvalidUsernamePass
#else
          return $ UserError InvalidUsernamePass
#endif
      where ident = credsIdent creds

    -- Simple HashDB auth and in test/dev dummy auth.
    authPlugins _ = authHashDBPlugin:extraAuthPlugins
        -- Enable authDummy login if enabled.
        where extraAuthPlugins =
#if DEVELOPMENT
                [authDummy]
#else
                []
#endif

    --authHttpManager = getHttpManager

-- | The session key holding the login time, in seconds since the epoch.
loginTimeKey :: Text
loginTimeKey = "_LOGIN_TIME"

-- | The session key holding the user's session generation at login.
loginGenerationKey :: Text
loginGenerationKey = "_LOGIN_GEN"

-- | Whether the session generation stored in the session is the user's
-- current one.
--
-- Sessions without a generation, from before it was recorded, are
-- treated as having the initial one (0), so that the upgrade doesn't
-- log out everyone; invalid values are not current.
isGenerationCurrent :: Int        -- ^ The user's current generation.
                    -> Maybe Text -- ^ The user's generation at login, as
                                  -- stored in the session.
                    -> Bool
isGenerationCurrent current loginGeneration =
  maybe (Just 0) readMay loginGeneration == Just current

-- | Whether a login, at the time stored in the session, is still valid.
--
-- Sessions without a (valid) login time, e.g. from before the time was
-- recorded, are not.
isLoginCurrent :: NominalDiffTime  -- ^ The maximum age of a login.
               -> UTCTime          -- ^ The current time.
               -> Maybe Text       -- ^ The login time, as stored.
               -> Bool
isLoginCurrent maxAge now stored =
  case stored >>= readMay of
    Just secs ->
      let loginTime = posixSecondsToUTCTime $ fromIntegral (secs :: Int64)
      in diffUTCTime now loginTime < maxAge
    Nothing -> False

-- | Checks that the login, if any, is not older than the configured
-- maximum age, independently of how active the session was.
--
-- Logs out (and tells the user, see 'addNotice') otherwise, returning
-- false.
checkLoginAge :: Handler Bool
checkLoginAge = do
  loggedIn <- isJust <$> lookupSession credsKey
  if not loggedIn
    then return True
    else do
      maxAge <- appSessionMaxAge . appSettings <$> getYesod
      now <- liftIO getCurrentTime
      current <- isLoginCurrent maxAge now <$> lookupSession loginTimeKey
      unless current $ do
        deleteSession credsKey
        deleteSession loginTimeKey
        deleteSession loginGenerationKey
        -- Only shown if this request's page is shown, and not e.g.
        -- redirected to the login page, which tells as much anyway. A
        -- request asking for JSON (e.g. the viewer's for the next
        -- image) shows no page: if it needs a login, the page's script
        -- tells about the expired session from the reply's status.
        json <- acceptsJson
        unless json $
          addNotice NoticeWarning "Your login has expired, please log in again."
      return current

-- | Whether an URL points within the application root.
--
-- The root must be given without a trailing slash; anything else in the
-- URL past the root must start with a slash, so that e.g.
-- @http://host.evil.example@ doesn't match @http://host@.
isWithinRoot :: Text -> Text -> Bool
isWithinRoot root url = url == root || (root <> "/") `isPrefixOf` url

-- | Sets the ultimate destination (after the login, or after a rescan
-- started without scripts, see 'Handler.Reload.postReloadR') to the
-- referring page, if it is part of this site (other than the
-- authentication pages), and no destination is already set.
setSameOriginUltDestReferer :: Handler ()
setSameOriginUltDestReferer = do
  referer <- fmap decodeUtf8 <$> lookupHeader "Referer"
  render <- getUrlRender
  let home = render HomeR
      root = fromMaybe home $ stripSuffix "/" home
      usable url =
        isWithinRoot root url && not (isAuthPage $ drop (length root) url)
      -- The login page refers to itself when its navigation bar's
      -- links to it are followed (e.g. Login), also when it is shown at
      -- the password plugin's address, after a failed login; back to
      -- the former after the login would only show its form again, and
      -- the latter only takes posts.
      isAuthPage urlPath =
        case parseRoute (filter (not . null) . splitElem '/' $
                           takeWhile (/= '?') urlPath, []) of
          Just (AuthR _) -> True
          _              -> False
  -- setUltDestReferer re-reads the same header.
  when (maybe False usable referer)
    setUltDestReferer

-- | The username and password authentication plugin.
--
-- This is the yesod-auth-hashdb plugin, but with a separate login
-- handler: the plugin checks the password, which is slow by design, only
-- for existing users, so the response time would show whether a user
-- exists. Unlike the plugin, this only accepts form data, not JSON.
--
-- This was reported upstream as
-- <https://github.com/paul-rouse/yesod-auth-hashdb/issues/11>; once
-- fixed there, this can go back to using the plugin as is.
authHashDBPlugin :: AuthPlugin App
authHashDBPlugin = plugin { apDispatch = dispatch }
  where plugin = authHashDBWithForm loginWidget (Just . UniqueUser)
        dispatch "POST" ["login"] = postHashDBLoginR >>= sendResponse
        dispatch verb pieces      = apDispatch plugin verb pieces

-- | Handles the login form, as the yesod-auth-hashdb plugin does.
postHashDBLoginR :: AuthHandler App TypedContent
postHashDBLoginR = do
  (mname, mpasswd) <- liftHandler . runInputPost $
    (,) <$> iopt textField "username" <*> iopt textField "password"
  case (mname, mpasswd) of
    (Just name, Just passwd) -> do
      valid <- liftHandler $ checkUserPassword name passwd
      if valid
        then liftHandler . setCredsRedirect $ Creds "hashdb" name []
        else loginErrorMessageI LoginR InvalidUsernamePass
    _ -> loginErrorMessageI LoginR InvalidUsernamePass

-- | Checks a user's password, taking the same time for unknown users.
--
-- For unknown and deleted users, and users without a password, the
-- password is checked against the dummy user's one (see
-- 'makeDummyLoginUser'), but the result is ignored.
checkUserPassword :: Text -> Text -> Handler Bool
checkUserPassword name passwd = do
  muser <- runDB . getBy $ UniqueUser name
  case entityVal <$> muser of
    Just user | not (userDeleted user), isJust (userPassword user) ->
      return $ validatePass user passwd == Just True
    _ -> do
      dummy <- appDummyLoginUser <$> getYesod
      -- Force checking the password, as the result isn't used.
      _ <- evaluate $ validatePass dummy passwd == Just True
      return False

-- | Creates a user with a random password, which is not kept.
--
-- At login, the password of unknown users is checked against this one,
-- so that it takes the same time as for existing users. Its password
-- hash has the default strength, as the ones set by @db-util@.
makeDummyLoginUser :: IO User
makeDummyLoginUser = do
  passwd <- decodeUtf8 . exportSalt <$> genSaltIO
  setPassword passwd User { userName = "", userPassword = Nothing
                          , userDeleted = False, userGeneration = 0 }

loginWidget :: Route App -> Widget
loginWidget loginRoute = do
  request <- getRequest
  loginMsg <- appLoginMessage . appSettings <$> getYesod
  let mtok = reqToken request
  $(whamletFile "templates/login.hamlet")

-- | Read-only routes which require authentication even on public sites.
--
-- The flagged images pages show the names of the users who flagged
-- them, which are also their login names, the settings page shows the
-- server's configuration, e.g. the paths of the picture folders, and
-- the status pages show the scan errors, which can contain such paths
-- as well. The folder events pages are for writing the folders'
-- @corydalis.yaml@ files, and show where they are, and the scan
-- errors about them.
alwaysRequiresAuthentication :: Route App -> Bool
alwaysRequiresAuthentication CurateEventsR            = True
alwaysRequiresAuthentication CurateFolderEventR{}     = True
alwaysRequiresAuthentication CurateFolderEventYamlR{} = True
alwaysRequiresAuthentication FlaggedImagesR           = True
alwaysRequiresAuthentication FlaggedImagesListR       = True
alwaysRequiresAuthentication SettingsR                = True
alwaysRequiresAuthentication StatusR                  = True
alwaysRequiresAuthentication StatusErrorsR            = True
alwaysRequiresAuthentication StatusLiveR              = True
alwaysRequiresAuthentication StatusRescanR            = True
alwaysRequiresAuthentication _                        = False

-- | Whether a route answers with a part of a page: HTML that a script
-- asks for and puts into the page it runs in.
isPagePart :: Route App -> Bool
isPagePart SearchCompleteR = True
isPagePart GridPageR{}     = True
isPagePart _               = False

-- | Runs before the other middleware. A request for a part of a page
-- ('isPagePart') from a visitor who must log in first gets 401, and
-- the handler does not run.
--
-- 'defaultYesodMiddleware' treats such a request as one for a page:
-- it redirects to the login page, and remembers the address in the
-- session as the place to go to after the login. The script that
-- asked has no use for the login page, and the visitor's next login
-- would land on the bare part.
pagePartMiddleware :: Handler a -> Handler a
pagePartMiddleware handler = do
  route <- getCurrentRoute
  access <- case route of
    Just part | isPagePart part -> isWriteRequest part >>= isAuthorized part
    _                           -> return Authorized
  when (access == AuthenticationRequired) notAuthenticated
  handler

-- | Whether the user can see where the pictures are stored on the
-- server, i.e. the paths of the configured picture directories, and so
-- the full paths of folders and files.
--
-- Currently, all logged in users can; others only see the paths
-- relative to the configured directories.
hasAccessToStoragePaths :: Handler Bool
hasAccessToStoragePaths = isJust <$> maybeAuthId

-- | access function to determine if a user is logged in.
isAuthenticated :: Handler AuthResult
isAuthenticated = do
    muid <- maybeAuthId
    return $ case muid of
        Nothing -> AuthenticationRequired
        Just _  -> Authorized

getContext :: Handler Ctx
getContext = appContext <$> getYesod

getConfig :: Handler Config
getConfig = ctxConfig <$> getContext

-- TODO: replace this with reading from context, after forcing scan at
-- start?
getPics :: Handler Repository
getPics = do
  ctx <- appContext <$> getYesod
  liftIO $ scanAll ctx

-- | A rescan in progress: its current phase, and how far it is overall.
data RescanProgress = RescanProgress
  { rpPhase   :: !Text  -- ^ E.g. "Scanning".
  , rpPercent :: !Int
  }

-- | The progress of the repository's rescan, if one is in progress.
rescanProgress :: Repository -> Handler (Maybe RescanProgress)
rescanProgress repo = do
  ctx <- getContext
  progresses <- liftIO . atomically $ readProgresses ctx
  let st = repoStatus repo
      phase = case st of
                RepoEmpty        -> Just "Preparing"
                RepoStarting     -> Just "Preparing"
                RepoScanning {}  -> Just "Scanning"
                RepoRendering {} -> Just "Rendering"
                RepoCleaning {}  -> Just "Cleaning"
                RepoFinished {}  -> Nothing
                RepoError {}     -> Nothing
  return $ (`RescanProgress` overallPercent st progresses) <$> phase

-- | What the navigation bar's status link tells: the repository's
-- status, and the problems the status page shows.
data StatusSummary = StatusSummary
  { ssRepo     :: !RepoStatus
  , ssWarnings :: !Int
    -- ^ The configuration's warnings (see 'appWarnings').
  , ssErrors   :: !Int
    -- ^ The errors of the rescan, once it has finished (see
    -- 'finishedErrors').
  }

-- | The status summary of a repository, with the configuration's
-- warnings.
statusSummary :: [Text] -> Repository -> StatusSummary
statusSummary warnings repo =
  StatusSummary { ssRepo     = st
                , ssWarnings = length warnings
                , ssErrors   = finishedErrors st
                }
  where st = repoStatus repo

-- | The errors of a finished rescan, in all its phases (as listed on
-- the errors page); none while a rescan is in progress, or once it
-- failed (which the status shows as a whole).
finishedErrors :: RepoStatus -> Int
finishedErrors RepoFinished { rsScanResults = s
                            , rsRenderResults = r
                            , rsCleanResults = c } =
  sum $ map (pgNumErrors . wrDone) [s, r, c]
finishedErrors _ = 0

-- | The navigation bar's rescan button and status link, given the
-- status summary (Nothing for anonymous visitors, who don't see it,
-- and get a link to the login page instead of the button) and the
-- rescan in progress, if any: the button then spins, and says how far
-- the rescan is.
rescanStatus :: Maybe StatusSummary -> Maybe RescanProgress -> HtmlUrl (Route App)
rescanStatus status rescan = $(hamletFile "templates/rescan-status.hamlet")

-- | The rescan button and status link for a logged in user, and
-- whether they still change, i.e. while a rescan is in progress; for
-- updating them in place (see js/live-update.ts). Once the rescan is
-- done, the status icon tells a finished rescan from a failed one,
-- and one with problems.
liveRescanStatus :: Handler (Widget, Bool)
liveRescanStatus = do
  repo <- getPics
  warnings <- appWarnings <$> getYesod
  rescan <- rescanProgress repo
  return ( toWidget $ rescanStatus (Just $ statusSummary warnings repo) rescan
         , isJust rescan)

-- | The status link's icon (its classes), and the title saying why,
-- if it isn't the plain status.
--
-- A failed scan shows as a danger, hiding any other problem; the
-- configuration's warnings and the errors of a finished rescan show
-- as a warning. While a rescan is in progress (also the first one,
-- after start-up), the icon shows its progress instead: the
-- configuration's warnings show once it has finished, and its errors
-- are only known then.
statusLinkIcon :: StatusSummary -> (Text, Maybe Text)
statusLinkIcon StatusSummary { ssRepo = st
                             , ssWarnings = warnings
                             , ssErrors = errors }
  | RepoError {} <- st =
      ( repoStatusIcon st <> " text-danger"
      , Just "Status: the repository scan failed")
  | not (repoStatusBusy st), not (null problems) =
      ( "fa-solid fa-circle-exclamation text-warning"
      , Just $ "Status: " <> intercalate ", " problems)
  | otherwise = (repoStatusIcon st, Nothing)
  where
    problems =
      [ counted warnings "configuration warning" "configuration warnings"
      | warnings > 0 ] ++
      [ counted errors "error in the last rescan" "errors in the last rescan"
      | errors > 0 ]
    counted :: Int -> Text -> Text -> Text
    counted 1 one _ = "1 " <> one
    counted n _ others = tshow n <> " " <> others

repoStatusIcon :: RepoStatus -> Text
repoStatusIcon RepoEmpty        = "fa-solid fa-question"
repoStatusIcon RepoStarting     = "fa-solid fa-hourglass-start"
repoStatusIcon RepoScanning {}  = "fa-solid fa-hourglass-half"
repoStatusIcon RepoRendering {} = "fa-solid fa-check"
repoStatusIcon RepoCleaning {}  = "fa-solid fa-check"
repoStatusIcon RepoFinished {}  = "fa-solid fa-check-double"
repoStatusIcon RepoError {}     = "fa-solid fa-triangle-exclamation"

instance YesodAuthPersist App where
  -- Deleted users don't exist as far as authentication is concerned, so
  -- their sessions are not valid (see 'defaultMaybeAuthId'); nor are
  -- sessions from an older generation of the user (see
  -- 'isGenerationCurrent').
  getAuthEntity uid = liftHandler $ do
    loginGeneration <- lookupSession loginGenerationKey
    muser <- runDB $ get uid
    return $ case muser of
      Just user | not (userDeleted user)
                , isGenerationCurrent (userGeneration user) loginGeneration
                -> Just user
      _ -> Nothing

-- This instance is required to use forms. You can modify renderMessage to
-- achieve customized and internationalized form validation messages.
instance RenderMessage App FormMessage where
    renderMessage _ _ = defaultFormMessage

-- Useful when writing code that is re-usable outside of the Handler context.
-- An example is background jobs that send email.
-- This can also be useful for writing code that works across multiple Yesod applications.
instance HasHttpManager App where
    getHttpManager = appHttpManager

unsafeHandler :: App -> Handler a -> IO a
unsafeHandler = Unsafe.fakeHandlerGetLogger appLogger

-- Note: Some functionality previously present in the scaffolding has been
-- moved to documentation in the Wiki. Following are some hopefully helpful
-- links:
--
-- https://github.com/yesodweb/yesod/wiki/Sending-email
-- https://github.com/yesodweb/yesod/wiki/Serve-static-files-from-a-separate-domain
-- https://github.com/yesodweb/yesod/wiki/i18n-messages-in-the-scaffolding
