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
import           SearchLanguage        (maxSearchSize)
import           SearchLanguage.Parser (Mistake (..), mistakeText)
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

  describe "a search as text" $ do
    let leadsTo :: Text -> ByteString -> YesodExample App ()
        leadsTo typed page = do
          get (SearchR, [("q", typed)])
          statusIs 303
          assertHeader "Location" ("http://localhost:3000/search/" <> page)
        refuses :: [(Text, Text)] -> [Text] -> YesodExample App ()
        refuses params named =
          forM_ (SearchR : views) $ \route -> do
            get (route, params)
            statusIs 400
            forM_ named $ bodyContains . unpack
        views = [ListImagesR, BrowseImagesR 0, ListFoldersR, BrowseFoldersR]
        -- Every page that reads a search, for the folders and the
        -- pictures of 'injectYears'.
        hike = "2021 Hike"
        searchPages =
          SearchR : SearchViewR : GridPageR 0 : views ++
          [ FolderR hike, FolderListR hike, FolderDetailsR hike
          , ImageR hike "1", ImageMetadataR hike "1", ImageRecordR hike "1"
          , ViewR hike "1", ImageInfoR hike "1", RandomImageInfoR ]
        -- Two folders of a person's pictures, two years apart.
        injectYears = do
          config <- ctxConfig . appContext <$> getTestYesod
          injectImages
            [ exifImage config folder "1" $ \e ->
                e { exifPeople = Set.fromList [mkSym "Ann"]
                  , exifCountry = Just (mkSym "Spain")
                  , exifCreateDate = Just (exifDate year 6 1) }
            | (folder, year) <- [("2021 Hike", 2021), ("2023 Walk", 2023)] ]
    it "is read from the address, and kept as text in the page it leads to" $ do
      login
      leadsTo "country:spain" "folders/covers?q=country%3Aspain"
      leadsTo "person=Ann" "images/grid/0?q=person%3DAnn"
    it "is written again as its one text" $ do
      login
      leadsTo "Year=2015   AND  (country=Spain)"
        "folders/covers?q=year%3A2015%20country%3DSpain"
      leadsTo "is:movie or -rating:>=4"
        "images/grid/0?q=type%3Amovie%20or%20-rating%3E%3D4"
    it "is the search for everything when it is empty" $ do
      injectYears
      login
      leadsTo "" "images/grid/0?q"
      -- The page it leads to reads it as text too.
      followRedirectOK
      bodyContains "/view/2021%20Hike/1?q\""
      bodyContains "/view/2023%20Walk/1?q\""
    it "takes more plain words than an address in the stack notation" $ do
      injectYears
      login
      leadsTo "hike ann spain 2021" "images/grid/0?q=hike%20ann%20spain%202021"
      followRedirectOK
      bodyContains "/view/2021%20Hike/1?q=hike%20ann%20spain%202021\""
      bodyNotContains "2023%20Walk"
    it "takes twelve plain words, also those that the most fields read" $ do
      injectYears
      login
      -- A number up to twelve is a year, a month and a day.
      forM_ views $ \route -> do
        get (route, [("q", unwords (map tshow [1 .. 12 :: Int]))])
        statusIs 200
    it "is shown by the fields in which a plain word finds something" $ do
      injectYears
      login
      -- A country and a year, and the name of a folder, are about
      -- the folder as a whole.
      leadsTo "spain" "folders/covers?q=spain"
      leadsTo "2021" "folders/covers?q=2021"
      leadsTo "hike" "folders/covers?q=hike"
      leadsTo "spain 2021" "folders/covers?q=spain%202021"
      -- A person is about the shot.
      leadsTo "ann" "images/grid/0?q=ann"
      leadsTo "spain ann" "images/grid/0?q=spain%20ann"
    it "is shown as pictures for a plain word that nothing has" $ do
      injectYears
      login
      leadsTo "nowhere" "images/grid/0?q=nowhere"
    it "is shown without counting the alternatives that find nothing" $ do
      injectYears
      login
      leadsTo "country:spain or person:bob"
        "folders/covers?q=country%3Aspain%20or%20person%3Abob"
      leadsTo "country:spain or person:ann"
        "images/grid/0?q=country%3Aspain%20or%20person%3Aann"
      -- Also in the stack notation.
      get (SearchR, [("country", "Spain"), ("person", "Bob"), ("any", "2")])
      statusIs 303
      assertHeader "Location" $
        "http://localhost:3000/search/folders/covers"
        <> "?country=Spain&person=Bob&any=2"
    it "is the only search of its address" $ do
      login
      get (SearchR, [ ("q", "year:2015"), ("country", "Spain")
                    , ("anything", "else") ])
      statusIs 303
      assertHeader "Location"
        "http://localhost:3000/search/folders/covers?q=year%3A2015"
    it "is refused with the sentence of its mistake" $ do
      login
      refuses [("q", "(country:spain")] [mistakeText UnclosedParenthesis]
    it "is refused with the sentence of its misuse of a field" $ do
      login
      refuses [("q", "countri:spain")] ["countri", "country"]
    it "is refused when it is too large, with the largest size" $ do
      login
      refuses
        [("q", "year:" <> intercalate "," (map tshow [1 .. maxSearchSize]))]
        [tshow maxSearchSize]
    it "is read by every page that takes a search" $ do
      injectYears
      login
      -- Such a page says what is wrong in a text that is no search,
      -- where a page that reads the stack notation alone would say
      -- that it doesn't know the parameter.
      forM_ searchPages $ \route -> do
        get (route, [("q", "(country:spain")])
        statusIs 400
        bodyContains (unpack (mistakeText UnclosedParenthesis))
      get (SearchViewR, [("q", "person:ann year:2023")])
      statusIs 303
      assertHeader "Location" $
        "http://localhost:3000/view/2023%20Walk/1"
        <> "?q=person%3Aann%20year%3A2023"
      get (ImageInfoR hike "1", [("q", "person:ann")])
      statusIs 200
      bodyContains "2023%20Walk/1?q=person%3Aann"
    it "is refused when given twice" $ do
      login
      refuses [("q", "year:2015"), ("q", "year:2016")] ["(q)"]
    it "is refused with its own words shown as text, not as markup" $ do
      login
      forM_ (SearchR : views) $ \route -> do
        get (route, [("q", "year:\"<b>soon</b>\"")])
        statusIs 400
        bodyContains "&lt;b&gt;soon"
        bodyNotContains "<b>soon"
    it "is refused to anonymous users for the symbols they can't search by" $ do
      injectProblemImage
      forM_ [ "problem:format", "country:spain or -problem:bad"
            , "no:problem" ] $ \typed -> do
        r <- runAnonymousHandler [("q", typed)] getListImagesR
        liftIO $ void r `shouldSatisfy` isPermissionDenied "problem"
      page <- anonymousPage [("q", "country:spain")] getListImagesR
      liftIO $ page `shouldSatisfy` ("Listing images" `isInfixOf`)
      -- A plain word is not searched in the problems, so anyone may
      -- type one.
      wordPage <- anonymousPage [("q", "spain")] getListImagesR
      liftIO $ wordPage `shouldSatisfy` ("Listing images" `isInfixOf`)
    it "is what the links of its pages carry, with no other notation" $ do
      injectYears
      login
      forM_ views $ \route -> do
        get (route, [("q", "person:ann")])
        statusIs 200
        bodyContains "q=person%3Aann"
        bodyNotContains "person=~ann"
        bodyNotContains "person=%7Eann"
    it "is told to the person as its text, not as its many filters" $ do
      injectYears
      login
      forM_ views $ \route -> do
        get (route, [("q", "ann   AND 2021")])
        statusIs 200
        bodyContains "<i>ann 2021</i>"
        -- Not every field that the two words are searched in.
        bodyNotContains "country contains"
      -- Also when it finds nothing, and as text, not as markup.
      forM_ views $ \route -> do
        get (route, [("q", "title:\"<b>soon</b>\"")])
        statusIs 200
        bodyContains "<i>title:&quot;&lt;b&gt;soon&lt;/b&gt;&quot;</i>"
        bodyNotContains "<b>soon"
    it "is described by its filters when it has no text to show" $ do
      injectYears
      login
      -- The search for everything is the empty text.
      get (ListImagesR, [("q", "")])
      statusIs 200
      bodyContains "<i>any and all pictures</i>"
      -- A search in the stack notation was not written as text.
      get (ListImagesR, [("person", "~ann")])
      statusIs 200
      bodyContains "a person named like ann</i>"
      bodyNotContains "<i>person:ann</i>"
    it "is what the search box of every page sends" $ do
      login
      forM_ [(HomeR, 2), (ListImagesR, 1), (CurateR, 1)] $ \(route, boxes) -> do
        checkRoute route
        htmlCount "form[action$=/search] input[name=q]" boxes
        htmlCount "form input[name=q]" boxes
    it "is what the steps of a search lead to" $ do
      injectYears
      login
      forM_ views $ \route -> do
        get (route, [("q", "person:ann year:2021")])
        statusIs 200
        htmlCount ".search-steps a" 1
        bodyContains "?q=person%3Aann%20year%3A2023\" title=\"Next: 2023\""
        get (route, [("q", "person:ann year:2023")])
        statusIs 200
        htmlCount ".search-steps a" 1
        bodyContains
          "?q=person%3Aann%20year%3A2021\" title=\"Previous: 2021\""
      -- And in the stack notation for a search in it.
      get (ListImagesR, [("person", "~ann"), ("year", "2021"), ("all", "2")])
      statusIs 200
      htmlCount ".search-steps a" 1
      bodyContains "year=2023&amp;all=2\" title=\"Next: 2023\""
      bodyNotContains "?q="
    it "is what the viewer and the pages of a folder and a picture go by" $ do
      injectYears
      login
      get (FolderR "2021 Hike", [("q", "person:ann")])
      statusIs 200
      bodyContains "/view/2021%20Hike/1?q=person%3Aann\""
      bodyContains "/folder/2023%20Walk?q=person%3Aann\""
      get (ViewR "2021 Hike" "1", [("q", "person:ann")])
      statusIs 200
      bodyContains "/image/random?q=person%3Aann\""
      bodyNotContains "person=~ann"
      bodyNotContains "person=%7Eann"
      get (ImageR "2021 Hike" "1", [("q", "person:ann")])
      statusIs 200
      bodyContains "/folder/2023%20Walk/images/1?q=person%3Aann\""
    it "gives way to the search for everything in the viewer" $ do
      injectYears
      login
      get (ViewR "2021 Hike" "1", [("q", "person:bob")])
      statusIs 200
      bodyNotContains "person%3Abob"
      bodyContains "/image/random?q\""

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
