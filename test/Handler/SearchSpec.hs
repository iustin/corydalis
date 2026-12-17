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

module Handler.SearchSpec (spec) where

import qualified Data.Map        as Map
import qualified Data.Set        as Set
import qualified Data.Text       as Text
import           Exif             (Exif (..))
import           Formatting
import           Handler.Browse   (getBrowseImagesR, getGridPageR)
import           Handler.Cookies
import           Handler.List     (getBrowseFoldersR, getListFoldersR,
                                   getListImagesR)
import           Handler.Search   (getQuickSearchR, getSearchR,
                                   getSearchViewR, getBestHandler)
import           Handler.Utils    (skippedMessage, skippedParams)
import           Handler.View     (getRandomImageInfoR)
import           Indexer         (Atom (..), StrOp (..), Symbol (TCountry),
                                  maxQuickSearchLength)
import           Repository       (folderDayKey)
import           Repository.Scan  (launchScanFileSystem, waitForScan)
import           Repository.State (SearchEntry (..), getSearchResults)
import           TestImport
import           Utils.Notices    (Notice (..), NoticeKind (..))
import           Web.Cookie       (SetCookie (setCookieValue))

checkRedirAndHeader :: YesodExample App ()
checkRedirAndHeader = do
  checkRedirect
  statusIs 200
  htmlAllContain "h1" "Folders"

spec :: Spec
spec = do
  bestHandlerSpec
  handlerSpec

bestHandlerSpec :: Spec
bestHandlerSpec = describe "getBestHandler" $ do
  it "shows folders in the given view of the folders" $
    forM_ [ListFoldersR, BrowseFoldersR] $ \folders ->
      forM_ (Nothing : map Just [minBound .. maxBound]) $ \mode ->
        getBestHandler mode folders False `shouldBe` folders
  it "shows images in the last view mode, as a grid by default" $ do
    getBestHandler Nothing ListFoldersR True `shouldBe` BrowseImagesR 0
    getBestHandler (Just ViewImagesGrid) ListFoldersR True `shouldBe` BrowseImagesR 0
    getBestHandler (Just ViewImagesList) ListFoldersR True `shouldBe` ListImagesR
    getBestHandler (Just ViewSingleImage) ListFoldersR True `shouldBe` SearchViewR

handlerSpec :: Spec
handlerSpec = parallel $ withApp $ do
  describe "SearchYears" $ do
    it "loads the folders no year page and checks it looks right" $ do
      login
      get SearchFoldersNoYearR
      checkRedirAndHeader
    it "loads empty folder=1900 page and checks it looks right" $ do
      login
      get $ SearchFoldersByYearR "1900"
      checkRedirAndHeader
      htmlAnyContain "div.card-header" "Nothing found"
      htmlAnyContain "div.card-body" "doesn't match any folders"
  describe "the view of the folders" $ do
    let leadsTo :: ByteString -> YesodExample App ()
        leadsTo route = do
          get $ SearchFoldersByYearR "1900"
          statusIs 303
          assertHeader "Location" $ "http://localhost:3000/search/folders/" <> route <> "?year=1900"
    it "is the covers at first" $ do
      login
      leadsTo "covers"
    it "is the one shown last" $ do
      login
      checkRoute ListFoldersR
      leadsTo "list"
      checkRoute BrowseFoldersR
      leadsTo "covers"
    it "ignores a cookie it doesn't understand" $ do
      login
      testSetCookie $ (foldersViewCookie False FoldersList) { setCookieValue = "icons" }
      leadsTo "covers"
    it "is where a search for folders leads" $ do
      login
      let leads :: ByteString -> YesodExample App ()
          leads view = do
            get (SearchR, [("kind", "occasion")])
            statusIs 303
            assertHeader "Location" $
              "http://localhost:3000/search/folders/" <> view <> "?kind=occasion"
      leads "covers"
      checkRoute ListFoldersR
      leads "list"
    it "is where a search by a category of kinds leads, with the category as it was asked" $ do
      login
      get (SearchR, [("kind", "Trip")])
      statusIs 303
      assertHeader "Location" "http://localhost:3000/search/folders/covers?kind=trip"
    it "is where the folders without a year are shown" $ do
      login
      let leads :: ByteString -> YesodExample App ()
          leads view = do
            get SearchFoldersNoYearR
            statusIs 303
            location <- responseLocation
            liftIO $ location `shouldSatisfy` maybe False
              (("http://localhost:3000/search/folders/" <> view <> "?no-year") `isPrefixOf`)
      leads "covers"
      checkRoute ListFoldersR
      leads "list"
    it "is where a quick search that finds only folders leads" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [exifImage config "2024-03-02 Hike" "1" id]
      login
      let leads :: ByteString -> YesodExample App ()
          leads view = do
            get (QuickSearchR, [("q", "kind:occasion")])
            statusIs 303
            location <- responseLocation
            liftIO $ location `shouldSatisfy` maybe False
              (("http://localhost:3000/search/folders/" <> view <> "?") `isPrefixOf`)
      leads "covers"
      checkRoute ListFoldersR
      leads "list"
    it "is where the other pages link to" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [exifImage config "2024-03-02 Hike" "1" id]
      login
      checkRoute (BrowseImagesR 0)
      htmlCount ".card a[href*=/search/folders/covers]" 1
      let others = [CurateR, ListItemsR TCountry, ListImagesR]
      forM_ others $ \route -> do
        checkRoute route
        bodyContains "/search/folders/covers"
        bodyNotContains "/search/folders/list"
      checkRoute ListFoldersR
      checkRoute (BrowseImagesR 0)
      htmlCount ".card a[href*=/search/folders/list]" 1
      forM_ others $ \route -> do
        checkRoute route
        bodyContains "/search/folders/list"
        bodyNotContains "/search/folders/covers"
  describe "what a search is shown as" $ do
    let leadsTo :: [(Text, Text)] -> ByteString -> YesodExample App ()
        leadsTo params page = do
          get (SearchR, params)
          statusIs 303
          assertHeader "Location" ("http://localhost:3000/search/" <> page)
        quickLeadsTo :: Text -> ByteString -> YesodExample App ()
        quickLeadsTo q page = do
          get (QuickSearchR, [("q", q)])
          statusIs 303
          location <- responseLocation
          liftIO $ location `shouldSatisfy`
            maybe False (("http://localhost:3000/search/" <> page) `isPrefixOf`)
    it "is folders for a search about the folder as a whole alone" $ do
      login
      leadsTo [("country", "Spain")] "folders/covers?country=Spain"
      leadsTo [("year", "2015")] "folders/covers?year=2015"
      leadsTo [("year", "2015"), ("country", "Spain"), ("all", "2")]
        "folders/covers?year=2015&country=Spain&all=2"
    it "is pictures for a search with a term about the shot" $ do
      login
      leadsTo [("person", "Ann")] "images/grid/0?person=Ann"
      leadsTo [("country", "Spain"), ("rating", "5"), ("all", "2")]
        "images/grid/0?country=Spain&rating=5&all=2"
      leadsTo [("month", "June"), ("day", "15th"), ("all", "2")]
        "images/grid/0?month=June&day=15th&all=2"
    it "is pictures for the search for everything" $ do
      login
      leadsTo [] "images/grid/0?all=0"
    it "is pictures in the view shown last, and folders in theirs" $ do
      login
      checkRoute ListImagesR
      checkRoute ListFoldersR
      leadsTo [("person", "Ann")] "images/list?person=Ann"
      leadsTo [("country", "Spain")] "folders/list?country=Spain"
    it "is pictures also with the folders value of an old cookie" $ do
      login
      testSetCookie $
        (lastViewCookie False ViewImagesList) { setCookieValue = "folders-list" }
      leadsTo [("person", "Ann")] "images/grid/0?person=Ann"
    it "is the same for a quick search" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages
        [ exifImage config "2024-03-02 Hike" "1" $ \e ->
            e { exifCountry = Just (mkSym "Spain")
              , exifPeople = Set.fromList [mkSym "Ann"] } ]
      login
      quickLeadsTo "country:spain" "folders/covers?country="
      quickLeadsTo "person:ann" "images/grid/0?person="
      quickLeadsTo "country:spain person:ann" "images/grid/0?"
      -- A word that only the folder's name has.
      quickLeadsTo "hike" "folders/covers?folder="
      -- A word that a person's name has too.
      injectImages
        [ exifImage config "2024-03-03 Ann" "1" $ \e ->
            e { exifPeople = Set.fromList [mkSym "Ann"] } ]
      quickLeadsTo "ann" "images/grid/0?"
      location <- responseLocation
      liftIO $ location `shouldSatisfy` maybe False ("folder=" `isInfixOf`)

  describe "QuickSearch" $ do
    it "checks for missing search parameter" $ do
      login
      checkRouteIs QuickSearchR 400
    it "checks for invalid search parameter" $ do
      login
      get (QuickSearchR, [("q", "")])
      statusIs 400
    it "rejects a too long search" $ do
      login
      get (QuickSearchR, [("q", Text.replicate (maxQuickSearchLength + 1) "x")])
      statusIs 400
    describe "lists at most five skipped filters" $ do
      let atoms n = [ Country (OpEqual (fromString ('c' : show i))) | i <- [1..n :: Int] ]
      it "in the parameters" $ (liftIO :: IO () -> YesodExample App ()) $ do
        skippedParams (atoms 5) `shouldBe`
          [ ("skipped-country", "c" <> tshow i) | i <- [1..5 :: Int] ]
        skippedParams (atoms 7) `shouldBe`
          skippedParams (atoms 5) ++ [("skipped-more", "2")]
      it "in the message" $ (liftIO :: IO () -> YesodExample App ()) $ do
        skippedMessage (atoms 5) 0 `shouldSatisfy` ("c5." `isSuffixOf`)
        skippedMessage (atoms 5) 2 `shouldSatisfy` ("c5 and 2 more." `isSuffixOf`)
      it "in the page" $ do
        login
        get (ListImagesR, skippedParams (atoms 7))
        statusIs 200
        checkPageNotices
          [ Notice NoticeWarning $ skippedMessage (atoms 5) 2 ]
        bodyNotContains "country is c6"
    describe "tells the page it leads to about the skipped filters" $ do
      let quickSearch q = do
            injectProblemImage
            login
            -- The word "test" is found as the name of its folder, so
            -- searching by other symbols is skipped.
            get (QuickSearchR, [("q", q)])
            statusIs 303
            location <- responseLocation
            liftIO $ location `shouldSatisfy`
              maybe False ("skipped-" `isInfixOf`)
      it "in its address and notices, but not its links" $ do
        quickSearch "test"
        followRedirectOK
        bodyNotContains "Nothing found"
        bodyContains "had no results so they were skipped"
        bodyContains "country contains test"
        -- Only the notice tells about them: no links keep them.
        bodyNotContains "skipped-"
      it "also on the pictures' page" $ do
        -- With a term about the picture, so that the search is shown
        -- as pictures.
        quickSearch "test type:image"
        followRedirectOK
        bodyContains "had no results so they were skipped"
        bodyNotContains "skipped-"
      it "also in the viewer" $ do
        testSetCookie $ lastViewCookie False ViewSingleImage
        quickSearch "test type:image"
        -- The viewer's search first redirects to its first image.
        get . decodeUtf8 . fromMaybe "" =<< responseLocation
        statusIs 303
        location <- responseLocation
        liftIO $ location `shouldSatisfy` maybe False ("skipped-" `isInfixOf`)
        followRedirectOK
        bodyContains "had no results so they were skipped"
      it "without a notice when nothing was skipped" $ do
        injectProblemImage
        login
        get (QuickSearchR, [("q", "problem:format")])
        location <- responseLocation
        liftIO $ location `shouldSatisfy`
          maybe False (not . ("skipped-" `isInfixOf`))
        followRedirectOK
        bodyNotContains "Nothing found"
        bodyContains "data-notices=\"[]\""
    it "ignores invalid skipped filters" $ do
      login
      forM_ [ [("skipped-year", "x")]
            -- No filters, only how many others.
            , [("skipped-more", "2")]
            -- Too many.
            , replicate 51 ("skipped-country", "x")
            ] $ \params -> do
        get (ListImagesR, params)
        statusIs 200
        checkPageNotices []
    it "describes the skipped filters" $ do
      login
      get (ListImagesR, skippedParams [ Country (OpEqual "Atlantis")
                                      , Country (OpEqual "Mu")
                                      ])
      statusIs 200
      checkPageNotices
        [ Notice NoticeWarning "The following filters had no results so \
                               \they were skipped: country is Atlantis, \
                               \country is Mu." ]
    it "checks for fruitless search" $ do
      login
      get (QuickSearchR, [("q", "1900")])
      checkRedirect
  describe "problems" $ do
    it "searches by them for logged in users" $ do
      injectProblemImage
      login
      get (ListImagesR, [("problem", "~bad format")])
      statusIs 200
      htmlAllContain "h1" "Listing images"
      bodyNotContains "Nothing found"
    it "refuses searches using them to anonymous users" $ do
      injectProblemImage
      forM_ [ [("problem", "~bad format")]
            , [("no-problem", "")]
            , [("country", "Spain"), ("problem", "~bad"), ("not", ""), ("or", "")]
            ] $ \params -> do
        r <- runAnonymousHandler params getListImagesR
        liftIO $ void r `shouldSatisfy` isPermissionDenied "problem"
      page <- anonymousPage [("country", "Spain")] getListImagesR
      liftIO $ page `shouldSatisfy` ("Listing images" `isInfixOf`)
    it "refuses them in all searches for anonymous users" $ do
      injectProblemImage
      let params = [("problem", "~bad format")]
      results <- sequence
        [ void <$> runAnonymousHandler params getListFoldersR
        , void <$> runAnonymousHandler params getBrowseFoldersR
        , void <$> runAnonymousHandler params getListImagesR
        , void <$> runAnonymousHandler params (getBrowseImagesR 0)
        , void <$> runAnonymousHandler params (getGridPageR 0)
        , void <$> runAnonymousHandler params getSearchR
        , void <$> runAnonymousHandler params getSearchViewR
        , void <$> runAnonymousHandler params getRandomImageInfoR
        ]
      liftIO $ forM_ results (`shouldSatisfy` isPermissionDenied "problem")
    it "quick searches by them for logged in users" $ do
      injectProblemImage
      login
      get (QuickSearchR, [("q", "problem:format")])
      statusIs 303
      location <- responseLocation
      liftIO $ location `shouldSatisfy` maybe False ("problem=" `isInfixOf`)
      -- And it finds the picture.
      followRedirectOK
      bodyNotContains "Nothing found"
    it "doesn't quick search by them for anonymous users" $ do
      injectProblemImage
      forM_ ["format", "problem:format"] $ \q -> do
        r <- runAnonymousHandler [("q", q)] getQuickSearchR
        liftIO $ do
          redirectTarget r `shouldSatisfy`
            maybe False (not . ("problem=" `isInfixOf`))
          -- The other symbols are still searched.
          redirectTarget r `shouldSatisfy` maybe False ("folder=" `isInfixOf`)
      -- And the allowed ones as prefixes.
      r <- runAnonymousHandler [("q", "country:Spain")] getQuickSearchR
      liftIO $ redirectTarget r `shouldSatisfy`
        maybe False (\l -> "country=" `isInfixOf` l && not ("folder=" `isInfixOf` l))

  describe "Search" $ do
    forM_ [ListFoldersR, BrowseFoldersR, ListImagesR, BrowseImagesR 0] $ \route -> do
      it (formatToString ("checks redirect for route " % shown) route) $ do
        login
        checkRoute route
        get SearchR
        --location <- getLocation
        --liftIO $ print loc
        --liftIO $ location `shouldBe` Right route
        followRedirectOK
        liftIO $ pendingWith "route parsing is broken"

    forM_ [ListFoldersR, BrowseFoldersR, ListImagesR, BrowseImagesR 0] $ \route ->
      it (formatToString ("refuses missing values of folders for route " % shown) route) $ do
        login
        get (route, [("no-folder" :: Text, "")])
        statusIs 400

  describe "SearchView" $ do
    it "Reports no images on empty repository" $ do
      login
      get SearchViewR
      htmlAnyContain "div.card-header" "Nothing found"
    it "Redirects to first image when there is one" $ do
      app <- getTestYesod
      let ctx = appContext app
      -- force scan filesystem
      liftIO $ launchScanFileSystem ctx
      _ <- liftIO $ waitForScan ctx
      -- populate cache
      let image = simpleRawImage (ctxConfig ctx)
          folder = folderDayKey (createTestPicDir "a")
          results = (Map.singleton (folder, (Nothing, "b")) image, Map.singleton folder image)
          allparams = ("all", "0")
      liftIO $ (seResults <$> getSearchResults ctx (const results)
                                (const Nothing) ConstTrue)
        `shouldReturn` results
      login
      request $ do
        uncurry addGetParam allparams
        setMethod "GET"
        setUrl SearchViewR
      checkRedirect
