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

module Handler.StatusSpec (spec) where

import           TestImport

import           Data.Aeson          (FromJSON (..), withObject, (.:))
import           Data.Default        (def)
import           Data.Time.LocalTime (LocalTime (..), TimeOfDay (..),
                                      ZonedTime (..), getZonedTime, utc)

import           Handler.Status      (ProgressKind (..), relTime,
                                      remainingTime)
import           Repository          (RepoStatus (..), Repository (..))
import           Settings            (AppSettings (..))
import           Test.QuickCheck     (Gen, choose, counterexample, elements,
                                      forAll, (===))

-- | Sets the state of the repository, as shown by the status page.
--
-- The test app has already finished its initial scan (see
-- 'openTempApp'), so nothing else changes the state afterwards.
setRepoStatus :: (ZonedTime -> RepoStatus) -> YesodExample App ()
setRepoStatus mkStatus = do
  ctx <- appContext <$> getTestYesod
  liftIO $ do
    now <- getZonedTime
    atomically . modifyTVar' (ctxRepo ctx) $ \repo ->
      repo { repoStatus = mkStatus now }

-- | Finished work, started and ended at the given time.
done :: ZonedTime -> WorkResults
done now = WorkResults { wrStart = now, wrEnd = now, wrDone = def }

-- | Checks the status page: its texts, and how many of the three work
-- cards (scan, render, clean) are shown as successfully finished.
checkStatusPage :: [Text] -> Int -> YesodExample App ()
checkStatusPage texts finished = do
  login
  checkRoute StatusR
  htmlAllContain "h1" "Corydalis"
  forM_ texts $ bodyContains . unpack
  htmlCount ".card.border-success" finished

-- | The reply of the live status route.
data LiveStatus = LiveStatus
  { lsHtml   :: Text
  , lsActive :: Bool
  }

instance FromJSON LiveStatus where
  parseJSON = withObject "LiveStatus" $ \o ->
    LiveStatus <$> o .: "html" <*> o .: "active"

-- | Gets the live status, as the status page does to update itself.
getLiveStatus :: YesodExample App LiveStatus
getLiveStatus = getLive StatusLiveR

-- | Gets a part of the pages updated in place.
getLive :: Route App -> YesodExample App LiveStatus
getLive route = do
  request $ do
    setUrl route
    addRequestHeader ("Accept", "application/json")
  statusIs 200
  requireJSONResponse

spec :: Spec
spec = do
  remainingTimeSpec
  relTimeSpec
  pageSpec
  liveSpec
  rescanSpec
  problemsSpec
  settingsWarningsSpec
  zoneWarningSpec

remainingTimeSpec :: Spec
remainingTimeSpec = describe "remainingTime" $ do
  it "estimates from the work done" $
    remainingTime InvestigateAll def { pgGoal = 4, pgDone = 2 } 60 `shouldBe` 60
  it "is never negative, even if the goal is exceeded" $ do
    -- More files examined than counted in advance.
    remainingTime InvestigateAll def { pgGoal = 1, pgNoop = 3 } 60 `shouldBe` 0
    remainingTime WorkOnly def { pgGoal = 1, pgDone = 3 } 60 `shouldBe` 0
  it "is unknown with nothing to go by, and infinite at the start" $ do
    remainingTime InvestigateAll def 60 `shouldSatisfy` isNaN
    remainingTime WorkOnly def { pgGoal = 5 } 60 `shouldSatisfy` isInfinite

relTimeSpec :: Spec
relTimeSpec = describe "relTime" $ do
  let hours, minutes :: Double -> Double
      hours = (* 3600)
      minutes = (* 60)
      shown, fromNow :: Double -> Text
      shown = relTime False
      fromNow = relTime True
  it "shows the two largest units" $ do
    shown (hours 43) `shouldBe` "1 day 19 hours"
    shown (minutes 90) `shouldBe` "1 hour 30 minutes"
    shown 125 `shouldBe` "2 minutes 5 seconds"
    shown 42 `shouldBe` "42 seconds"
  it "shows hours as hours below a day, and days from a day" $ do
    shown (hours 19) `shouldBe` "19 hours"
    shown (hours 47) `shouldBe` "1 day 23 hours"
    shown (hours 24) `shouldBe` "1 day"
  it "uses the singular for one" $
    shown (hours 25 + 1) `shouldBe` "1 day 1 hour"
  it "leaves out a smaller unit that is zero" $ do
    shown (hours 2) `shouldBe` "2 hours"
    shown (hours 24 + minutes 5) `shouldBe` "1 day"
  it "rounds to the smaller unit" $ do
    shown (hours 1 + minutes 29 + 31) `shouldBe` "1 hour 30 minutes"
    shown (hours 1 + minutes 29 + 29) `shouldBe` "1 hour 29 minutes"
    shown 59.6 `shouldBe` "1 minute"
  it "rounds halves up" $ do
    shown 2.5 `shouldBe` "3 seconds"
    shown (hours 1 + minutes 30 + 30) `shouldBe` "1 hour 31 minutes"
  it "moves up a unit when rounding reaches it" $
    shown (hours 24 - 10) `shouldBe` "1 day"
  it "says less than a second below one" $ do
    shown 0.3 `shouldBe` "less than a second"
    shown 1 `shouldBe` "1 second"
  it "groups the digits of large counts" $
    shown (hours (24 * 1500)) `shouldBe` "1'500 days"
  it "says in or ago with the direction" $ do
    fromNow (hours 43) `shouldBe` "in 1 day 19 hours"
    fromNow (-150) `shouldBe` "2 minutes 30 seconds ago"
    shown (-150) `shouldBe` "2 minutes 30 seconds"
    fromNow 0 `shouldBe` "less than a second"
  prop "is within half of the next smaller unit of the span" $
    forAll genSpan $ \s ->
      let parsed = spanFromWords (relTime False s)
      in counterexample (show (relTime False s)) $
         fmap (\(total, step) -> abs (total - s) <= step / 2) parsed
           === Just True

-- | A time span in seconds, from under a second to several years.
genSpan :: Gen Double
genSpan = do
  scale <- elements [1, 60, 3600, 86400, 86400 * 365]
  (* scale) <$> choose (0, 100)

-- | The seconds in a span shown by 'relTime', and those of the unit
-- below its largest one (the precision it is rounded to), if it reads
-- as one or two positive counts of units, the second unit the one
-- below the first.
spanFromWords :: Text -> Maybe (Double, Double)
-- Any span under a second.
spanFromWords "less than a second" = Just (0, 2)
spanFromWords t = do
  parts <- pairs (words t)
  case parts of
    [(_, u)] -> Just (total parts, below u)
    [(_, u), (_, u')] | below u == u' -> Just (total parts, below u)
    _ -> Nothing
  where pairs (n:u:rest) = do
          amount <- readMay (filter (/= '\'') (unpack n))
          secs <- lookup (fromMaybe u (stripSuffix "s" u)) units
          guard (amount > 0)
          ((amount, secs) :) <$> pairs rest
        pairs [] = Just []
        pairs _ = Nothing
        total = sum . map (uncurry (*))
        units = [("day", 86400), ("hour", 3600), ("minute", 60), ("second", 1)]
        below u = case dropWhile (>= u) (map snd units) of
                    next:_ -> next
                    [] -> 1

pageSpec :: Spec
pageSpec = parallel $ withApp $ describe "the status page" $ do
  it "shows a finished scan" $
    -- The state left by the initial scan.
    checkStatusPage ["all done", "All work completed."] 3
  it "shows a starting scan" $ do
    setRepoStatus (const RepoStarting)
    checkStatusPage [ "preparing scan", "Preparing to scan the repository."
                    , "Scanning has not started yet."
                    , "Rendering has not started yet."
                    , "Cleaning has not started yet."
                    ] 0
  it "shows a scan in progress" $ do
    setRepoStatus $ \now -> RepoScanning (WorkStart now)
    checkStatusPage [ "scanning filesystem"
                    , "Rendering has not started yet."
                    , "Cleaning has not started yet."
                    ] 0
  it "shows tooltip times with whole seconds" $ do
    let start = ZonedTime (LocalTime (fromGregorian 2024 3 5)
                                     (TimeOfDay 3 8 52.520415773751)) utc
    setRepoStatus $ const (RepoScanning (WorkStart start))
    login
    checkRoute StatusR
    bodyContains "<abbr title=\"Since 2024-03-05 03:08:52 UTC\">"
  it "shows rendering in progress" $ do
    setRepoStatus $ \now -> RepoRendering (done now) (WorkStart now)
    checkStatusPage ["rendering images", "Cleaning has not started yet."] 1
    -- With nothing to render, the estimate is known (now).
    bodyContains "ETA: <abbr title=\"At "
  it "shows the check of what needs rendering, while in progress" $ do
    setRepoStatus $ \now -> RepoRendering (done now) (WorkStart now)
    ctx <- appContext <$> getTestYesod
    liftIO . atomically $
      writeTVar (ctxRenderCheckProgress ctx) def { pgGoal = 10, pgDone = 3 }
    checkStatusPage [ "rendering images"
                    , "Checking which previews need rendering: 3/10 images."
                    ] 1
    bodyNotContains "Rendering progress:"
    -- Once the check is done, the rendering progress shows.
    liftIO . atomically $
      writeTVar (ctxRenderCheckProgress ctx) def { pgGoal = 10, pgDone = 10 }
    checkRoute StatusR
    bodyContains "Rendering progress:"
    bodyNotContains "Checking which previews"
  it "shows no estimated end time when infinite" $ do
    -- Images to render, but none rendered yet: the estimate is infinite.
    setRepoStatus $ \now -> RepoRendering (done now) (WorkStart now)
    ctx <- appContext <$> getTestYesod
    liftIO . atomically $ writeTVar (ctxRenderProgress ctx) def { pgGoal = 5 }
    checkStatusPage ["rendering images", "ETA: unknown."] 1
    bodyNotContains "ETA: <abbr"
  it "shows no estimated end time when unknown" $ do
    -- Nothing scanned yet, so the estimate is unknown.
    setRepoStatus $ \now -> RepoScanning (WorkStart now)
    checkStatusPage ["scanning filesystem", "ETA: unknown."] 0
    bodyNotContains "ETA: <abbr"
  it "shows cleaning in progress" $ do
    setRepoStatus $ \now -> RepoCleaning (done now) (done now) (WorkStart now)
    checkStatusPage ["cleaning the cache"] 2
  it "never shows a negative number of items left" $ do
    -- More files examined than counted in advance.
    let overcounted now = (done now) { wrDone = def { pgGoal = 1, pgNoop = 3 } }
    setRepoStatus $ \now -> RepoFinished (done now) (done now) (overcounted now)
    checkStatusPage ["no files left to check."] 3
    bodyNotContains "-2 files"
  it "describes the work of each phase in its own words" $ do
    let results now p = (done now) { wrDone = p }
    setRepoStatus $ \now ->
      RepoFinished (results now def { pgGoal = 3, pgNoop = 2, pgDone = 1 })
                   (results now def { pgGoal = 2, pgNoop = 1, pgDone = 2 })
                   (results now def { pgGoal = 4, pgNoop = 3, pgDone = 1 })
    checkStatusPage [ -- The scan.
                      "Scanning finished, 3 files processed:"
                    , "2 files needed no reading."
                    , "1 file was read."
                    , "no files left to scan."
                      -- The rendering.
                    , "Rendering finished, 2 previews processed:"
                    , "1 preview was already up to date."
                    , "2 previews were built."
                    , "no previews left to build."
                      -- The cleaning.
                    , "Cleaning finished, 4 files processed:"
                    , "3 files belong to images in the library."
                    , "1 obsolete file was deleted."
                    , "no files left to check."
                    ] 3
    bodyContains "files failed to delete</a>."
    bodyNotContains "items"
    -- The link around the failures is closed once.
    bodyNotContains "</a>.</a>"
  it "describes work in progress, with failures, in its own words" $ do
    setRepoStatus $ \now -> RepoScanning (WorkStart now)
    ctx <- appContext <$> getTestYesod
    liftIO . atomically . writeTVar (ctxScanProgress ctx) $
      def { pgGoal = 2, pgErrors = [ProgressError "a.jpg" "broken"] }
    checkStatusPage [ "Scanning progress: 1/2 files:"
                    , ">file had issues</a>."
                    , "1 file left to scan."
                    ] 0
  it "shows a failed scan" $ do
    setRepoStatus . const $ RepoError "disk on fire"
    checkStatusPage [ "Repository scanning failed", "disk on fire"] 0
  it "shows no configuration warnings when there are none" $ do
    login
    checkRoute StatusR
    htmlCount "#configuration-warnings" 0
  errorsSpec

-- | Work finished at the given time, with the given errors.
doneWithErrors :: [ProgressError] -> ZonedTime -> WorkResults
doneWithErrors errs now = (done now) { wrDone = def { pgErrors = errs } }

-- | Checks the errors page: its texts.
checkErrorsPage :: [Text] -> YesodExample App ()
checkErrorsPage texts = do
  login
  checkRoute StatusErrorsR
  htmlAllContain "h1" "repository scanning error details"
  forM_ texts $ bodyContains . unpack

errorsSpec :: SpecWith (TestApp App)
errorsSpec = describe "error details" $ do
  it "lists the errors of a finished scan" $ do
    setRepoStatus $ \now ->
      RepoFinished (doneWithErrors [ProgressError "a.jpg" "bad scan"] now)
                   (doneWithErrors [ProgressError "b.jpg" "bad render"] now)
                   (doneWithErrors [ProgressError "c.jpg" "bad clean"] now)
    checkErrorsPage [ "There are 3 errors.", "the error list should be final"
                    , "a.jpg", "bad scan", "b.jpg", "bad render"
                    , "c.jpg", "bad clean" ]
  it "lists the errors so far while cleaning" $ do
    setRepoStatus $ \now ->
      RepoCleaning (doneWithErrors [ProgressError "a.jpg" "bad scan"] now)
                   (done now) (WorkStart now)
    ctx <- appContext <$> getTestYesod
    liftIO . atomically . writeTVar (ctxCleanProgress ctx) $
      def { pgErrors = [ProgressError "c.jpg" "bad clean"] }
    checkErrorsPage [ "There are 2 errors.", "the error list is partial"
                    , "bad scan", "bad clean" ]
  it "lists the errors so far while rendering" $ do
    setRepoStatus $ \now ->
      RepoRendering (doneWithErrors [ProgressError "a.jpg" "bad scan"] now)
                    (WorkStart now)
    ctx <- appContext <$> getTestYesod
    liftIO . atomically . writeTVar (ctxRenderProgress ctx) $
      def { pgErrors = [ProgressError "b.jpg" "bad render"] }
    checkErrorsPage [ "There are 2 errors.", "bad scan", "bad render" ]
  it "lists the errors so far while scanning" $ do
    setRepoStatus $ \now -> RepoScanning (WorkStart now)
    ctx <- appContext <$> getTestYesod
    liftIO . atomically . writeTVar (ctxScanProgress ctx) $
      def { pgErrors = [ProgressError "a.jpg" "bad scan"] }
    checkErrorsPage [ "There are 1 errors.", "bad scan" ]
  it "has no errors without a scan" $ do
    setRepoStatus . const $ RepoError "disk on fire"
    checkErrorsPage [ "There are 0 errors." ]

liveSpec :: Spec
liveSpec = parallel $ withApp $ describe "the live status" $ do
  it "marks the status page as changing while scanning" $ do
    setRepoStatus $ \now -> RepoScanning (WorkStart now)
    login
    checkRoute StatusR
    htmlCount "#status-live[data-active=true]" 1
    bodyContains "data-live-url=\"http://localhost:3000/status/live\""
    -- The cards are in the part updated in place, the title isn't.
    htmlCount "#status-live .card" 5
    htmlCount "#status-live h1" 0
  it "marks a finished status page as no longer changing" $ do
    login
    checkRoute StatusR
    htmlCount "#status-live[data-active=false]" 1
  it "gives the page's changing part while scanning" $ do
    setRepoStatus $ \now -> RepoScanning (WorkStart now)
    ctx <- appContext <$> getTestYesod
    liftIO . atomically . writeTVar (ctxScanProgress ctx) $
      def { pgGoal = 4, pgDone = 1 }
    login
    live <- getLiveStatus
    liftIO $ do
      lsActive live `shouldBe` True
      lsHtml live `shouldSatisfy` isInfixOf "scanning filesystem"
      lsHtml live `shouldSatisfy` isInfixOf "Scanning progress: 1/4 files:"
      -- Only the part, without the page around it.
      lsHtml live `shouldSatisfy` (not . isInfixOf "<html")
      lsHtml live `shouldSatisfy` (not . isInfixOf "<h1")
      lsHtml live `shouldSatisfy` (not . isInfixOf "status-live")
  it "changes in every phase of a scan" $ do
    login
    -- Not the empty repository: the handlers load the cache (or start
    -- a scan) as soon as they see it.
    forM_ [ const RepoStarting
          , \now -> RepoRendering (done now) (WorkStart now)
          , \now -> RepoCleaning (done now) (done now) (WorkStart now)
          ] $ \status -> do
      setRepoStatus status
      live <- getLiveStatus
      liftIO $ lsActive live `shouldBe` True
  it "reports an anonymous request as unauthenticated" $ do
    -- So that the page stops asking, see js/live-update.ts.
    request $ do
      setUrl StatusLiveR
      addRequestHeader ("Accept", "application/json")
    statusIs 401
  it "gives the final status once done" $ do
    login
    live <- getLiveStatus
    liftIO $ do
      lsActive live `shouldBe` False
      lsHtml live `shouldSatisfy` isInfixOf "All work completed."
  it "gives a failed scan as no longer changing" $ do
    setRepoStatus . const $ RepoError "disk on fire"
    login
    live <- getLiveStatus
    liftIO $ do
      lsActive live `shouldBe` False
      lsHtml live `shouldSatisfy` isInfixOf "disk on fire"

rescanSpec :: Spec
rescanSpec = parallel $ withApp $ describe "the rescan button" $ do
  it "spins, and changes, during a rescan" $ do
    setRepoStatus $ \now -> RepoScanning (WorkStart now)
    login
    checkRoute HomeR
    htmlCount "#rescan-status[data-active=true] button[form=rescan-form] .fa-spin" 1
    htmlCount "#rescan-status a .fa-hourglass-half" 1
    -- The form keeps its token, outside of the updated part.
    htmlCount "form#rescan-form input[name=_token]" 1
    bodyContains "data-live-url=\"http://localhost:3000/status/rescan\""
  it "is idle once the rescan is done" $ do
    login
    checkRoute HomeR
    htmlCount "#rescan-status[data-active=false] button" 1
    htmlCount "#rescan-status .fa-spin" 0
    htmlAnyContain "#rescan-status button" "Rescan"
  it "is idle, and not updated, for anonymous visitors" $ do
    setRepoStatus $ \now -> RepoScanning (WorkStart now)
    -- The login page, as the only page anonymous visitors can see.
    get $ AuthR LoginR
    statusIs 200
    htmlCount "#rescan-status" 0
    htmlCount ".fa-arrows-rotate" 1
    htmlCount "a .fa-server" 1
    htmlCount ".fa-spin" 0
  it "leads anonymous visitors to the login page" $ do
    -- Like the links to the pages needing a login, rather than posting
    -- a rescan that would be refused (with scripts, as if the session
    -- had expired).
    get $ AuthR LoginR
    statusIs 200
    htmlCount "a[href$=/auth/login] .fa-arrows-rotate" 1
    htmlCount "form[action$=reload]" 0
    htmlCount "[form=rescan-form]" 0
  it "follows the rescan" $ do
    login
    ctx <- appContext <$> getTestYesod
    setRepoStatus $ const RepoStarting
    starting <- getLive StatusRescanR
    liftIO $ do
      lsActive starting `shouldBe` True
      lsHtml starting `shouldSatisfy` isInfixOf "Preparing 5%"
    setRepoStatus $ \now -> RepoScanning (WorkStart now)
    liftIO . atomically . writeTVar (ctxScanProgress ctx) $
      def { pgGoal = 4, pgDone = 1 }
    scanning <- getLive StatusRescanR
    liftIO $ do
      lsActive scanning `shouldBe` True
      -- A quarter of the scan, which goes from 10% to 50% overall.
      lsHtml scanning `shouldSatisfy` isInfixOf "Scanning 20%"
      lsHtml scanning `shouldSatisfy` isInfixOf "fa-spin"
      lsHtml scanning `shouldSatisfy` (not . isInfixOf "rescan-status")
    setRepoStatus $ \now -> RepoRendering (done now) (WorkStart now)
    liftIO . atomically $ do
      writeTVar (ctxRenderCheckProgress ctx) def { pgGoal = 10, pgDone = 6 }
      writeTVar (ctxRenderProgress ctx) def
    rendering <- getLive StatusRescanR
    -- The check of the previews, 60% of the rendering's first part:
    -- from 50% to 55%.
    liftIO $ lsHtml rendering `shouldSatisfy` isInfixOf "Rendering 53%"
    setRepoStatus $ \now -> RepoCleaning (done now) (done now) (WorkStart now)
    cleaning <- getLive StatusRescanR
    liftIO $ lsHtml cleaning `shouldSatisfy` isInfixOf "Cleaning "
    setRepoStatus $ \now -> RepoFinished (done now) (done now) (done now)
    finished <- getLive StatusRescanR
    liftIO $ do
      lsActive finished `shouldBe` False
      lsHtml finished `shouldSatisfy` (not . isInfixOf "fa-spin")
      lsHtml finished `shouldSatisfy` isInfixOf "fa-check-double"
  it "reports an anonymous request as unauthenticated" $ do
    request $ do
      setUrl StatusRescanR
      addRequestHeader ("Accept", "application/json")
    statusIs 401
  it "leaves a failed scan to the alert on all pages" $ do
    setRepoStatus . const $ RepoError "disk on fire"
    login
    checkRoute HomeR
    htmlAnyContain ".alert-danger" "disk on fire"
    htmlCount "#rescan-status[data-active=false]" 1
    failed <- getLive StatusRescanR
    liftIO $ do
      lsActive failed `shouldBe` False
      -- The status icon tells it from a finished rescan.
      lsHtml failed `shouldSatisfy` isInfixOf "fa-triangle-exclamation"

-- | Checks the navigation bar's status link: its icon (a selector of
-- the icon's classes), and its title, if any.
checkStatusLink :: Text -> Maybe Text -> YesodExample App ()
checkStatusLink icon title = do
  checkRoute HomeR
  htmlCount ("#rescan-status a[href$=/status] " <> icon) 1
  case title of
    Just t  -> bodyContains . unpack $ "title=\"" <> t <> "\""
    Nothing -> htmlCount "#rescan-status a[href$=/status][title]" 0

problemsSpec :: Spec
problemsSpec = parallel $ withApp $ describe "the status link's problems" $ do
  it "shows a finished rescan without errors as done" $ do
    setRepoStatus $ \now -> RepoFinished (done now) (done now) (done now)
    login
    checkStatusLink ".fa-check-double" Nothing
  it "warns about the errors of a finished rescan" $ do
    setRepoStatus $ \now ->
      RepoFinished (doneWithErrors [ProgressError "a.jpg" "bad scan"] now)
                   (doneWithErrors [ProgressError "b.jpg" "bad render"] now)
                   (done now)
    login
    checkStatusLink ".fa-circle-exclamation.text-warning"
      (Just "Status: 2 errors in the last rescan")
  it "says a single error in the singular" $ do
    setRepoStatus $ \now ->
      RepoFinished (done now) (done now)
                   (doneWithErrors [ProgressError "c.jpg" "bad clean"] now)
    login
    checkStatusLink ".fa-circle-exclamation"
      (Just "Status: 1 error in the last rescan")
  it "shows a failed scan as a danger" $ do
    setRepoStatus . const $ RepoError "disk on fire"
    login
    checkStatusLink ".fa-triangle-exclamation.text-danger"
      (Just "Status: the repository scan failed")
  it "updates the problems in place" $ do
    setRepoStatus $ \now ->
      RepoFinished (doneWithErrors [ProgressError "a.jpg" "bad scan"] now)
                   (done now) (done now)
    login
    live <- getLive StatusRescanR
    liftIO $ do
      lsHtml live `shouldSatisfy` isInfixOf "fa-circle-exclamation"
      lsHtml live `shouldSatisfy` isInfixOf "Status: 1 error in the last rescan"

-- | The time zone's warning, as for a zone the program doesn't know
-- (see 'Utils.TimeZone.zoneWarning').
zoneWarningSpec :: Spec
zoneWarningSpec =
  withAppChanged (\app -> app { appZoneWarning = Just "The time zone Nowhere is unknown" }) $
  describe "the time zone's warning" $ do
    it "is listed on the status page" $ do
      login
      checkRoute StatusR
      htmlCount "#configuration-warnings li" 1
      htmlAnyContain "#configuration-warnings li" "The time zone Nowhere is unknown"
    it "shows in the status link" $ do
      login
      checkStatusLink ".fa-circle-exclamation.text-warning"
        (Just "Status: 1 configuration warning")

-- | The configuration's warnings, with secure session cookies on a
-- plain HTTP site (see 'insecureApprootWarning').
settingsWarningsSpec :: Spec
settingsWarningsSpec =
  withAppSettings (\s -> s { appRoot = Just "http://photos.example.com"
                           , appSecureSessions = True }) $
  describe "the configuration's warnings" $ do
    it "are listed on the status page" $ do
      login
      checkRoute StatusR
      htmlCount "#configuration-warnings li" 1
      -- It names the setting, and the value at fault.
      htmlAnyContain "#configuration-warnings li" "secure-sessions"
      htmlAnyContain "#configuration-warnings li" "http://photos.example.com"
    it "show alone in the status link" $ do
      -- The start-up scan of the test repository finds no errors.
      login
      checkStatusLink ".fa-circle-exclamation.text-warning"
        (Just "Status: 1 configuration warning")
    it "show in the status link" $ do
      setRepoStatus $ \now ->
        RepoFinished (doneWithErrors [ProgressError "a.jpg" "bad scan"] now)
                     (done now) (done now)
      login
      checkStatusLink ".fa-circle-exclamation"
        (Just "Status: 1 configuration warning, 1 error in the last rescan")
    it "give way to the progress of a rescan" $ do
      setRepoStatus $ \now -> RepoScanning (WorkStart now)
      login
      checkStatusLink ".fa-hourglass-half" Nothing
