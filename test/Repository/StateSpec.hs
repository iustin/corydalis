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

module Repository.StateSpec (spec) where

import           Data.Default     (def)
import qualified Data.Map         as Map
import qualified Data.Text.Short  as TS
import           Data.Time        (LocalTime (..), ZonedTime (..),
                                   midnight, utc)
import           System.IO.Unsafe (unsafePerformIO)

import           Indexer          (Atom (ConstTrue, Country, Year),
                                   NumOp (OpEq), StrOp (..), makeFuzzy)
import           Repository
import           Repository.Scan
import           Repository.State
import           TestImport

-- | Work finished at a fixed time.
done :: WorkResults
done = WorkResults { wrStart = t, wrEnd = t, wrDone = def }
  where t = ZonedTime (LocalTime (fromGregorian 2024 3 5) midnight) utc

-- | Work started at a fixed time.
started :: WorkStart
started = WorkStart (ZonedTime (LocalTime (fromGregorian 2024 3 5) midnight) utc)

overallPercentSpec :: Spec
overallPercentSpec = describe "overallPercent" $ do
  let half = def { pgGoal = 4, pgDone = 2 }
      full = def { pgGoal = 4, pgDone = 4 }
      -- Half the work done, but all of it investigated.
      halfWork = def { pgGoal = 4, pgNoop = 2, pgDone = 2 }
      phases = PhaseProgresses def def def def
      halves = PhaseProgresses half half half half
      rendering = RepoRendering done started
  it "is fixed before and after a rescan" $ do
    overallPercent RepoEmpty halves `shouldBe` 0
    overallPercent RepoStarting halves `shouldBe` 5
    overallPercent (RepoFinished done done done) phases `shouldBe` 100
    overallPercent (RepoError "x") phases `shouldBe` 100
  it "gives each phase its share" $ do
    -- From 10% to 50%.
    overallPercent (RepoScanning started) phases { phScan = def { pgGoal = 4 } }
      `shouldBe` 10
    overallPercent (RepoScanning started) phases { phScan = half }
      `shouldBe` 30
    -- From 90% to 100%.
    overallPercent (RepoCleaning done done started) phases { phClean = half }
      `shouldBe` 95
  it "splits the rendering between its check and its builds" $ do
    -- The check, from 50% to 55%, before the builds' goal is set.
    overallPercent rendering phases { phCheck = def { pgGoal = 1 } }
      `shouldBe` 50
    overallPercent rendering phases { phCheck = full { pgDone = 3 } }
      `shouldBe` 53
    -- The builds, from 55% to 90%, counting only the actual work.
    overallPercent rendering phases { phCheck = full
                                    , phRender = def { pgGoal = 4 } }
      `shouldBe` 55
    overallPercent rendering phases { phCheck = full, phRender = halfWork }
      `shouldBe` 72
    -- Nothing to build: all done.
    overallPercent rendering phases { phCheck = full
                                    , phRender = def { pgNoop = 4 } }
      `shouldBe` 90

-- | The results of a search, from the cache or not, for a search
-- that doesn't step.
cached :: Ctx -> (Repository -> SearchResults) -> Atom -> IO SearchResults
cached ctx search key = seResults <$> getSearchResults ctx search (const Nothing) key

spec :: Spec
spec = parallel $ do
  overallPercentSpec
  withContext $ do
    describe "search cache" $ do
      it "caches a search result" $ \ctx -> do
        let image = simpleRawImage (ctxConfig ctx)
            m1 = (Map.singleton (keyA, (Nothing, "b")) image,
                  Map.singleton keyA image)
        cached ctx (const m1) ConstTrue `shouldReturn` m1
        cached ctx (error "Failed to cache") ConstTrue `shouldReturn` m1
      it "works out the steps only when needed, then keeps them" $ \ctx -> do
        runs <- newIORef (0 :: Int)
        let image = simpleRawImage (ctxConfig ctx)
            m1 = (Map.singleton (keyA, (Nothing, "b")) image,
                  Map.singleton keyA image)
            year = SearchStep "2021" (Year (OpEq 2021))
            steps = Just (SearchSteps "years" Nothing (Just year))
            -- Counts the times the steps are worked out (from the
            -- repository, so that they can't be shared between calls).
            counted repo = unsafePerformIO $ do
              modifyIORef' runs (+ 1)
              return (repo `seq` steps)
        entry <- getSearchResults ctx (const m1) counted ConstTrue
        seResults entry `shouldBe` m1
        readIORef runs `shouldReturn` 0
        seSteps entry `shouldBe` steps
        readIORef runs `shouldReturn` 1
        -- The cached entry has them, already worked out.
        again <- getSearchResults ctx (error "Not cached")
                   (error "Not cached") ConstTrue
        seSteps again `shouldBe` steps
        readIORef runs `shouldReturn` 1
      it "doesn't evaluate the steps with the results" $ \ctx -> do
        let image = simpleRawImage (ctxConfig ctx)
            m1 = (Map.singleton (keyA, (Nothing, "b")) image,
                  Map.singleton keyA image)
        entry <- getSearchResults ctx (const m1) (error "steps") ConstTrue
        seResults entry `shouldBe` m1
        evaluate (seSteps entry) `shouldThrow` anyErrorCall
      it "evaluates the results before caching them" $ \ctx -> do
        let image = simpleRawImage (ctxConfig ctx)
            m1 = (Map.singleton (keyA, (Nothing, "b")) image,
                  Map.singleton keyA image)
            unevaluated = (Map.singleton (keyA, (Nothing, "b")) (error "deep"),
                           Map.empty)
        cached ctx (const unevaluated) ConstTrue `shouldThrow` anyErrorCall
        -- Nothing was cached.
        cached ctx (const m1) ConstTrue `shouldReturn` m1
      it "keeps the search cache when only a scan's status changes" $ \ctx -> do
        let image = simpleRawImage (ctxConfig ctx)
            m1 = (Map.singleton (keyA, (Nothing, "b")) image,
                  Map.singleton keyA image)
        serial <- atomically $ newRepo (ctxRepo ctx)
        cached ctx (const m1) ConstTrue `shouldReturn` m1
        -- A failing scan only changes the status, not the data.
        _ <- runScanAction ctx serial (throwString "scan exploded")
        cached ctx (error "Not cached") ConstTrue `shouldReturn` m1
      -- A search listing the repository's folders, which publishes new
      -- data (one more folder) while it runs, the given number of times:
      -- as a scan would, between the search reading the repository and
      -- storing its results. The search is pure, so the publishing is
      -- done when its results are evaluated (with unsafePerformIO). The
      -- number of searches run is counted.
      let racingSearch ctx publishes = do
            runs <- newIORef (0 :: Int)
            let image = simpleRawImage (ctxConfig ctx)
                listed repo = (Map.empty, folderKeyed image repo)
                search repo = unsafePerformIO $ do
                  n <- atomicModifyIORef' runs (\k -> (k + 1, k + 1))
                  when (n <= publishes) $ do
                    let name = TS.pack ("new" ++ show n)
                        dirs = Map.insert name (createTestPicDir name) (repoDirs repo)
                    updateRepo ctx (setRepoDirs dirs repo) >>= (`shouldBe` True)
                  return $ listed repo
            return (search, readIORef runs)
          folderNames = map snd . Map.keys . snd
      it "doesn't cache results computed from data replaced meanwhile" $ \ctx -> do
        (search, runs) <- racingSearch ctx 1
        -- Searched again, on the new data.
        results <- cached ctx search ConstTrue
        folderNames results `shouldBe` ["new1"]
        runs `shouldReturn` 2
        -- And these results were cached.
        cached ctx (error "Not cached") ConstTrue `shouldReturn` results
      it "returns uncached results if the data is replaced again" $ \ctx -> do
        (search, runs) <- racingSearch ctx 2
        results <- cached ctx search ConstTrue
        -- From the second search, on the data the first one published.
        folderNames results `shouldBe` ["new1"]
        runs `shouldReturn` 2
        -- Not cached: searched again, on the current data.
        again <- cached ctx search ConstTrue
        folderNames again `shouldBe` ["new1", "new2"]
        runs `shouldReturn` 3
      it "uses the results another search cached on the new data" $ \ctx -> do
        runs <- newIORef (0 :: Int)
        let image = simpleRawImage (ctxConfig ctx)
            fresh = (Map.empty, Map.singleton (folderDayKey (createTestPicDir "fresh")) image)
            -- As in racingSearch, publishing new data while it runs;
            -- then another search caches its results on that data.
            search repo = unsafePerformIO $ do
              modifyIORef' runs (+ 1)
              let dirs = Map.insert "new1" (createTestPicDir "new1") (repoDirs repo)
              updateRepo ctx (setRepoDirs dirs repo) >>= (`shouldBe` True)
              _ <- cached ctx (const fresh) ConstTrue
              return (Map.empty, folderKeyed image repo)
        results <- cached ctx search ConstTrue
        folderNames results `shouldBe` ["fresh"]
        readIORef runs `shouldReturn` 1
      it "keeps apart the search for a value and the one for what contains it" $
        \ctx -> do
          let image = simpleRawImage (ctxConfig ctx)
              m1 = (Map.singleton (keyA, (Nothing, "b")) image,
                    Map.singleton keyA image)
              m2 = (Map.empty, Map.empty)
              whole = Country (OpEqual "ita")
              containing = Country (OpFuzzy (makeFuzzy "ita"))
          cached ctx (const m1) containing `shouldReturn` m1
          cached ctx (const m2) whole `shouldReturn` m2
          cached ctx (error "Not cached") containing `shouldReturn` m1
          cached ctx (error "Not cached") whole `shouldReturn` m2
      it "flushes the search cache on rescan" $ \ctx -> do
        let image = simpleRawImage (ctxConfig ctx)
            m1 = (Map.singleton (keyA, (Nothing, "b")) image,
                  Map.singleton keyA image)
            m2 = (Map.empty, Map.empty)
        launchScanFileSystem ctx
        _ <- waitForScan ctx
        cached ctx (const m1) ConstTrue `shouldReturn` m1
        cached ctx (const m2) ConstTrue `shouldReturn` m1
        launchScanFileSystem ctx
        _ <- waitForScan ctx
        cached ctx (const m2) ConstTrue `shouldReturn` m2
      -- A context like the given one, with a search cache of the given
      -- size.
      let sized ctx size = atomically $
            initContext (ctxConfig ctx) (ctxLogger ctx)
              (ctxRenderToolLimits ctx) (ctxScanToolLimits ctx) size
          -- Results with the given number of pictures, all in one
          -- folder.
          pictures ctx n =
            let image = simpleRawImage (ctxConfig ctx)
                names = take n ["b", "c", "d", "e", "f"]
            in (Map.fromList [ ((keyA, (Nothing, name)), image) | name <- names ],
                if n > 0 then Map.singleton keyA image else Map.empty)
          y2020 = Year (OpEq 2020)
          y2021 = Year (OpEq 2021)
          y2022 = Year (OpEq 2022)
          y2023 = Year (OpEq 2023)
          y2024 = Year (OpEq 2024)
      it "weighs each search by its pictures" $ \ctx0 -> do
        ctx <- sized ctx0 8
        let none = pictures ctx 0
            one = pictures ctx 1
            three = pictures ctx 3
        -- Four short searches finding nothing, weighing two each, fit.
        forM_ [y2020, y2021, y2022, y2023] $ \y ->
          cached ctx (const none) y `shouldReturn` none
        forM_ [y2020, y2021, y2022, y2023] $ \y ->
          cached ctx (error "Not cached") y `shouldReturn` none
        -- One of three pictures, weighing five, drops the three
        -- least recently used.
        cached ctx (const three) y2024 `shouldReturn` three
        cached ctx (error "Not cached") y2023 `shouldReturn` none
        cached ctx (error "Not cached") y2024 `shouldReturn` three
        cached ctx (const one) y2022 `shouldReturn` one
      it "keeps a search larger than the cache, alone" $ \ctx0 -> do
        ctx <- sized ctx0 0
        let one = pictures ctx 1
            none = pictures ctx 0
        cached ctx (const one) y2020 `shouldReturn` one
        cached ctx (error "Not cached") y2020 `shouldReturn` one
        cached ctx (const none) y2021 `shouldReturn` none
        cached ctx (const none) y2020 `shouldReturn` none
      it "weighs each search by its text too" $ \ctx0 -> do
        ctx <- sized ctx0 10
        let none = pictures ctx 0
            one = pictures ctx 1
            -- Weighing two, plus eight for its 800 characters.
            long = Country (OpEqual (TS.pack (replicate 800 'a')))
        cached ctx (const none) long `shouldReturn` none
        cached ctx (error "Not cached") long `shouldReturn` none
        -- No room for one more.
        cached ctx (const none) y2020 `shouldReturn` none
        cached ctx (const one) long `shouldReturn` one
      it "keeps its size when new data empties it" $ \ctx0 -> do
        ctx <- sized ctx0 2
        let none = pictures ctx 0
            one = pictures ctx 1
        getRepo ctx >>= updateRepo ctx >>= (`shouldBe` True)
        cached ctx (const none) y2020 `shouldReturn` none
        cached ctx (const none) y2021 `shouldReturn` none
        -- Only room for one.
        cached ctx (const one) y2020 `shouldReturn` one

-- | The given image as the first of each folder of a repository, as
-- search results key them (see 'SearchResults').
folderKeyed :: Image -> Repository -> Map (Day, ShortText) Image
folderKeyed image repo =
  Map.fromList [ (folderDayKey dir, image) | dir <- Map.elems (repoDirs repo) ]

-- | The place of a folder "a" among search results.
keyA :: (Day, ShortText)
keyA = folderDayKey (createTestPicDir "a")
