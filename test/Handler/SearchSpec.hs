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

import           Data.Aeson       (eitherDecodeStrict, (.:))
import           Data.Aeson.Types (parseEither)
import qualified Data.Map        as Map
import qualified Data.Set        as Set
import           Exif             (Exif (..))
import           Formatting
import           Handler.Browse   (getBrowseImagesR, getGridPageR)
import           Handler.Cookies
import           Handler.List     (getBrowseFoldersR, getListFoldersR,
                                   getListImagesR)
import           Handler.Utils    (asSentence)
import           Handler.Search   (getSearchCompleteR, getSearchHelpR,
                                   getSearchR, getSearchViewR,
                                   getBestHandler, searchExamples)
import           Handler.View     (getRandomImageInfoR)
import           Indexer         (Atom (..), Symbol (TCountry))
import           Repository       (PicDir (pdEvent, pdImages), folderDayKey)
import           Repository.Scan  (launchScanFileSystem, waitForScan)
import           Repository.State (SearchEntry (..), getSearchResults)
import           SearchLanguage        (maxSearchSize, readSearch)
import           SearchLanguage.Completion (maxCompletedLength)
import           SearchLanguage.Fields (FieldHelp (..), Misuse (..),
                                        fieldsHelp, isExtraWords, misuseText)
import           SearchLanguage.Parser (Mistake (..), mistakeText)
import           TestImport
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
    it "leaves what is no year to the page of the search, which says so" $ do
      login
      get $ SearchFoldersByYearR "soon"
      statusIs 303
      assertHeader "Location"
        "http://localhost:3000/search/folders/covers?q=year%3Dsoon"
      checkRedirect
      statusIs 400
      forM_ ["year", "soon"] $ htmlAnyContain "#search-mistake-what"
  describe "the view of the folders" $ do
    let leadsTo :: ByteString -> YesodExample App ()
        leadsTo route = do
          get $ SearchFoldersByYearR "1900"
          statusIs 303
          assertHeader "Location" $ "http://localhost:3000/search/folders/" <> route <> "?q=year%3A1900"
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
            get (SearchR, [("q", "kind:occasion")])
            statusIs 303
            assertHeader "Location" $
              "http://localhost:3000/search/folders/" <> view <> "?q=kind%3Aoccasion"
      leads "covers"
      checkRoute ListFoldersR
      leads "list"
    it "is where a search by a category of kinds leads, with the category as it was asked" $ do
      login
      get (SearchR, [("q", "kind:Trip")])
      statusIs 303
      assertHeader "Location" "http://localhost:3000/search/folders/covers?q=kind%3Atrip"
    it "is where the folders without a year are shown" $ do
      login
      let leads :: ByteString -> YesodExample App ()
          leads view = do
            get SearchFoldersNoYearR
            statusIs 303
            assertHeader "Location" $
              "http://localhost:3000/search/folders/" <> view <> "?q=no%3Ayear"
      leads "covers"
      checkRoute ListFoldersR
      leads "list"
    it "is where a typed word that only a folder has leads" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [exifImage config "2024-03-02 Hike" "1" id]
      login
      let leads :: ByteString -> YesodExample App ()
          leads view = do
            get (SearchR, [("q", "hike")])
            statusIs 303
            assertHeader "Location" $
              "http://localhost:3000/search/folders/" <> view <> "?q=hike"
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
    it "is folders for a search about the folder as a whole alone" $ do
      login
      leadsTo [("q", "country=Spain")] "folders/covers?q=country%3DSpain"
      leadsTo [("q", "year:2015")] "folders/covers?q=year%3A2015"
      leadsTo [("q", "year:2015 country=Spain")]
        "folders/covers?q=year%3A2015%20country%3DSpain"
    it "is the pictures of a shape, for a search by shape" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages
        [ exifImage config "shapes" name $ \e ->
            e { exifWidth = Just width, exifHeight = Just height }
        | (name, width, height) <- [("wide", 600, 400), ("tall", 400, 600 :: Int)] ]
      login
      leadsTo [("q", "shape:portrait")] "images/grid/0?q=shape%3Aportrait"
      followRedirectOK
      bodyContains "/view/shapes/tall?q=shape%3Aportrait\""
      bodyNotContains "/view/shapes/wide"
    it "is the pictures of an aspect ratio, upright or not, for a search by it" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages
        [ exifImage config "ratios" name $ \e ->
            e { exifWidth = Just width, exifHeight = Just height }
        | (name, width, height) <-
            [("wide", 600, 400), ("tall", 400, 600), ("tv", 1600, 900 :: Int)] ]
      login
      leadsTo [("q", "aspect:2:3")] "images/grid/0?q=aspect%3A3%3A2"
      followRedirectOK
      bodyContains "/view/ratios/tall?q=aspect%3A3%3A2\""
      bodyContains "/view/ratios/wide?q=aspect%3A3%3A2\""
      bodyNotContains "/view/ratios/tv"
    it "is the images of a role that browsing shows, for a search by role" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      let dir = compositeFolder config
                  [[("d_01.nef", 10), ("d_02.nef", 10), ("x.nef", 10)]]
                  [[("d_01-02.jpg", 50), ("d_02.jpg", 5)]]
      injectImages (toList (pdImages dir))
      login
      leadsTo [("q", "role:component")] "images/grid/0?q=role%3Acomponent"
      followRedirectOK
      -- The component with an output of its own, and not the hidden
      -- one.
      bodyContains "/view/f/d_02?q=role%3Acomponent\""
      bodyNotContains "/view/f/d_01?"
      bodyNotContains "/view/f/d_01-02"
      leadsTo [("q", "role:composite")] "images/grid/0?q=role%3Acomposite"
      followRedirectOK
      bodyContains "/view/f/d_01-02?q=role%3Acomposite\""
      bodyNotContains "/view/f/d_02?"
      leadsTo [("q", "role:plain")] "images/grid/0?q=role%3Aplain"
      followRedirectOK
      bodyContains "/view/f/x?q=role%3Aplain\""
      bodyNotContains "/view/f/d_"
    it "is pictures for a search with a term about the shot" $ do
      login
      leadsTo [("q", "person=Ann")] "images/grid/0?q=person%3DAnn"
      leadsTo [("q", "country=Spain rating:5")]
        "images/grid/0?q=country%3DSpain%20rating%3A5"
      leadsTo [("q", "month:June day:15th")]
        "images/grid/0?q=month%3AJune%20day%3A15th"
    it "is pictures for the search for everything" $ do
      login
      leadsTo [] "images/grid/0?q"
    it "is pictures in the view shown last, and folders in theirs" $ do
      login
      checkRoute ListImagesR
      checkRoute ListFoldersR
      leadsTo [("q", "person=Ann")] "images/list?q=person%3DAnn"
      leadsTo [("q", "country=Spain")] "folders/list?q=country%3DSpain"
    it "is pictures also with the folders value of an old cookie" $ do
      login
      testSetCookie $
        (lastViewCookie False ViewImagesList) { setCookieValue = "folders-list" }
      leadsTo [("q", "person=Ann")] "images/grid/0?q=person%3DAnn"
  describe "a search as text" $ do
    let leadsTo :: Text -> ByteString -> YesodExample App ()
        leadsTo typed page = do
          get (SearchR, [("q", typed)])
          statusIs 303
          assertHeader "Location" ("http://localhost:3000/search/" <> page)
        -- Refused, with a sentence that names these: the sentence, as
        -- the boxes of the page have what was typed too.
        refuses :: [(Text, Text)] -> [Text] -> YesodExample App ()
        refuses params named =
          forM_ (SearchR : views) $ \route -> do
            get (route, params)
            statusIs 400
            forM_ named $ htmlAnyContain "#search-mistake-what" . unpack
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
    it "takes several plain words, each searched in its many fields" $ do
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
    it "finds a value whatever the accents on its letters" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages
        [ exifImage config folder "1" $ \e -> e { exifCity = Just (mkSym city) }
        | (folder, city) <- [("Far", "Tōkyō"), ("Near", "Zürich")] ]
      login
      leadsTo "tokyo" "folders/covers?q=tokyo"
      followRedirectOK
      bodyContains "/folder/Far"
      bodyNotContains "/folder/Near"
      -- The text is written back as it is compared.
      leadsTo "city:Zürich" "folders/covers?q=city%3Azurich"
      followRedirectOK
      bodyContains "/folder/Near"
      bodyNotContains "/folder/Far"
      -- A whole value is compared with its accents.
      leadsTo "city=Zurich" "folders/covers?q=city%3DZurich"
      followRedirectOK
      bodyNotContains "/folder/Near"
      leadsTo "city=Zürich" "folders/covers?q=city%3DZ%C3%BCrich"
      followRedirectOK
      bodyContains "/folder/Near"
    it "is shown by the fields in which a plain word finds something" $ do
      injectYears
      login
      -- A country and a year, and the name of a folder, are about
      -- the folder as a whole.
      leadsTo "spain" "folders/covers?q=spain"
      leadsTo "2021" "folders/covers?q=2021"
      leadsTo "hike" "folders/covers?q=hike"
      leadsTo "spain 2021" "folders/covers?q=spain%202021"
      -- A month of a year is a date, which is about the folder too.
      leadsTo "2021-06" "folders/covers?q=2021-06"
      leadsTo "spain 2021-06-01" "folders/covers?q=spain%202021-06-01"
      -- A person is about the shot.
      leadsTo "ann" "images/grid/0?q=ann"
      leadsTo "spain ann" "images/grid/0?q=spain%20ann"
    it "finds the folders of a plain word, and nothing for one that nothing has" $ do
      injectYears
      login
      leadsTo "hike" "folders/covers?q=hike"
      followRedirectOK
      bodyContains "2021%20Hike"
      bodyNotContains "2023%20Walk"
      leadsTo "nowhere" "images/grid/0?q=nowhere"
      followRedirectOK
      bodyNotContains "2021%20Hike"
      -- A date typed alone that no text field holds.
      leadsTo "2023-06" "folders/covers?q=2023-06"
      followRedirectOK
      bodyContains "2023%20Walk"
      bodyNotContains "2021%20Hike"
      leadsTo "2022-06" "images/grid/0?q=2022-06"
    it "finds the folders and the pictures of a date, and of a span of days" $ do
      injectYears
      login
      -- A date alone is about the folder as a whole, as a year is.
      leadsTo "date:2021-06" "folders/covers?q=date%3A2021-06"
      followRedirectOK
      bodyContains "2021%20Hike"
      bodyNotContains "2023%20Walk"
      -- From the day after the first folder's picture to the day of
      -- the second folder's picture.
      leadsTo "date:2021-06-02..2023-06-01"
        "folders/covers?q=date%3A2021-06-02..2023-06-01"
      followRedirectOK
      bodyContains "2023%20Walk"
      bodyNotContains "2021%20Hike"
      leadsTo "date<2023 person=Ann" "images/grid/0?q=date%3C2023%20person%3DAnn"
      followRedirectOK
      bodyContains "/view/2021%20Hike/1?q=date%3C2023%20person%3DAnn\""
      bodyNotContains "2023%20Walk"
    it "finds the pictures of a day of the year, in every year" $ do
      injectYears
      login
      -- A day of every year is about the shot, as a month is.
      leadsTo "on:june-1" "images/grid/0?q=on%3Ajune-1"
      followRedirectOK
      bodyContains "/view/2021%20Hike/1?q=on%3Ajune-1\""
      bodyContains "/view/2023%20Walk/1?q=on%3Ajune-1\""
      -- A span over the end of the year, which ends on that day.
      leadsTo "on:december-24..june-1 year:2023"
        "images/grid/0?q=on%3Adecember-24..june-1%20year%3A2023"
      followRedirectOK
      bodyContains "2023%20Walk"
      bodyNotContains "2021%20Hike"
      leadsTo "on:june-2..december"
        "images/grid/0?q=on%3Ajune-2..december-31"
      followRedirectOK
      bodyNotContains "2021%20Hike"
      bodyNotContains "2023%20Walk"
    it "writes the days of the year in a search as a month when they \
       \are exactly one" $ do
      login
      leadsTo "on:june-1..june-30" "images/grid/0?q=on%3Ajune"
    it "writes a day of the year with the long name of its month, in \
       \small letters, and without a zero before the day" $ do
      login
      leadsTo "on:Dec-05" "images/grid/0?q=on%3Adecember-5"
      leadsTo "on:JUN..aug" "images/grid/0?q=on%3Ajune..august"
    it "writes a date in a search as the shortest one for its days" $ do
      login
      leadsTo "date:2021-01-01..2021-12-31" "folders/covers?q=date%3A2021"
      leadsTo "date>=2021-06-01" "folders/covers?q=date%3E%3D2021-06"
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
    it "is the only search of its address" $ do
      login
      get (SearchR, [ ("q", "year:2015"), ("country", "Spain")
                    , ("anything", "else") ])
      statusIs 303
      assertHeader "Location"
        "http://localhost:3000/search/folders/covers?q=year%3A2015"
    it "is not in the other parameters of an address, as it once was" $ do
      injectYears
      login
      -- A search as the addresses had it in the stack notation, of
      -- one year: it leads where the search for everything does.
      get (SearchR, [("year", "2021")])
      statusIs 303
      assertHeader "Location" "http://localhost:3000/search/images/grid/0?q"
      -- That one, one of no year at all and one of nothing known: the
      -- page shows the pictures of both years, and its links keep
      -- none of the parameters.
      forM_ [ [("year", "2021")], [("year", "x")]
            , [("no-such", "1"), ("and", "")] ] $ \former -> do
        get (ListImagesR, former)
        statusIs 200
        bodyContains "/view/2021%20Hike/1?q\""
        bodyContains "/view/2023%20Walk/1?q\""
        bodyNotContains "year="
        bodyNotContains "no-such"
    it "is refused with the sentence of its mistake" $ do
      login
      refuses [("q", "(country:spain")]
        [asSentence (mistakeText UnclosedParenthesis)]
    it "is refused with the sentence of its misuse of a field" $ do
      login
      refuses [("q", "countri:spain")] ["countri", "country"]
      -- A date in a spelling that is not read: the sentence shows
      -- the ones that are.
      refuses [("q", "date:06/2021")]
        [asSentence (misuseText (UnreadableDate "date" "06/2021"))]
      refuses [("q", "on:12")]
        [asSentence (misuseText (UnreadableCalendarDay "on" "12"))]
    it "is refused when it is too large, with the largest size" $ do
      login
      refuses
        [("q", "year:" <> intercalate "," (map tshow [1 .. maxSearchSize]))]
        [tshow maxSearchSize]
    it "is read by every page that takes a search" $ do
      injectYears
      login
      -- Such a page says what is wrong in a text that is no search.
      forM_ searchPages $ \route -> do
        get (route, [("q", "(country:spain")])
        statusIs 400
        bodyContains (unpack (asSentence (mistakeText UnclosedParenthesis)))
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
      forM_ (SearchR : views) $ \route -> do
        get (route, [("q", "year:2015"), ("q", "year:2016")])
        statusIs 400
        bodyContains "(q)"
    it "is refused with a page that has it as it was typed, to be corrected" $ do
      login
      let typed = "Countri:italy  2021"
      forM_ (SearchR : views) $ \route -> do
        get (route, [("q", typed)])
        statusIs 400
        htmlCount "#search-mistake" 1
        htmlAllContain "#search-mistake-what" "countri"
        -- In the box of the navigation bar and in the page's own, both
        -- of which search again.
        htmlCount "#search-mistake form[action$=/search] #search-again" 1
        checkSearchBoxes [typed, typed]
    it "is refused in JSON when that is asked for" $ do
      login
      request $ do
        setUrl ListImagesR
        addGetParam "q" "countri:italy"
        addRequestHeader ("Accept", "application/json")
      statusIs 400
      assertHeader "Content-Type" "application/json; charset=utf-8"
      -- As an invalid request is answered, with what is wrong.
      bodyContains "\"message\":\"Invalid Arguments\""
      bodyContains "\"errors\""
      bodyContains "countri"
      bodyNotContains "search-mistake"
    it "is refused with its own words shown as text, not as markup" $ do
      login
      forM_ (SearchR : views) $ \route -> do
        get (route, [("q", "year:\"<b>soon</b>\"")])
        statusIs 400
        htmlAnyContain "#search-mistake-what" "<b>soon"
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
    it "is what the links of its pages carry" $ do
      injectYears
      login
      forM_ views $ \route -> do
        get (route, [("q", "person:ann")])
        statusIs 200
        bodyContains "q=person%3Aann"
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
    it "is described in words when it has no text to show" $ do
      injectYears
      login
      -- The search for everything is the empty text, and what a page
      -- without a search shows.
      forM_ [[("q", "")], []] $ \params -> do
        get (ListImagesR, params)
        statusIs 200
        bodyContains "<i>any and all pictures</i>"
    it "fills the search box of its pages, to be changed there" $ do
      injectYears
      login
      forM_ (views ++ [ImageR hike "1", ViewR hike "1", FolderR hike]) $ \route -> do
        get (route, [("q", "ann 2021")])
        statusIs 200
        checkSearchBoxes ["ann 2021"]
      -- As the address has it, whatever else the address has.
      get (ListImagesR, [("q", "Ann   AND 2021"), ("country", "Spain")])
      statusIs 200
      checkSearchBoxes ["Ann   AND 2021"]
      -- As text, not as markup, also on a page that reads no search.
      let marked = "title:\"<b>soon</b>\""
      forM_ [ListImagesR, AboutR] $ \route -> do
        get (route, [("q", marked)])
        statusIs 200
        checkSearchBoxes [marked]
        bodyNotContains "<b>soon"
    it "fills the search box when it can't be read, as it was typed" $ do
      login
      get (SearchR, [("q", "Countri:italy  AND (")])
      statusIs 400
      -- Also in the box of the page that says what is wrong.
      checkSearchBoxes (replicate 2 "Countri:italy  AND (")
    it "leaves the search box empty on a page that has no search" $ do
      injectYears
      login
      -- The home page has a second box, which is never filled.
      forM_ [HomeR, CurateR, ListImagesR] $ \route -> do
        checkRoute route
        checkSearchBoxes [""]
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

  describe "the help of the search language" $ do
    it "has examples that are all searches, each a link that runs it" $ do
      forM_ searchExamples $ \(typed, _) ->
        liftIO $ (typed, void (readSearch typed)) `shouldBe` (typed, Right ())
      login
      checkRoute SearchHelpR
      htmlCount "#search-help-examples tbody tr" (length searchExamples)
      htmlCount "#search-help-examples tbody a[href*=/search]"
        (length searchExamples)
      bodyContains "/search?q=rating%3E%3D4\""
      forM_ searchExamples $ \(typed, _) -> do
        get (SearchR, [("q", typed)])
        statusIs 303
    it "lists every field, with a link to its values" $ do
      let (technical, others) = partition fhTechnical fieldsHelp
          tables = [ ("#search-help-fields", others)
                   , ("#search-help-technical-fields", technical) ]
      -- Both tables have rows, or the test checks one of them only.
      liftIO $ map (null . snd) tables `shouldBe` [False, False]
      login
      checkRoute SearchHelpR
      forM_ tables $ \(table, fields) -> do
        htmlCount (table <> " tbody tr") (length fields)
        htmlCount (table <> " tbody a[href*=/list/]") (length fields)
        htmlCount (table <> " .field-name code") (length fields)
        forM_ fields $ \field ->
          htmlAnyContain (table <> " .field-name code")
            (unpack (fhName field))
    it "lists the technical fields in a table of their own" $ do
      login
      checkRoute SearchHelpR
      htmlAnyContain "#search-help-technical-fields .field-name code"
        "flash-source"
      htmlNoneContain "#search-help-fields .field-name code" "flash-source"
      htmlAnyContain "#search-help-fields .field-name code" "country"
      htmlNoneContain "#search-help-technical-fields .field-name code"
        "country"
    it "says that the field of dates takes dates, and how one is written" $ do
      login
      checkRoute SearchHelpR
      bodyContains "<td>dates</td>"
      forM_ ["2019-06-15", "2019-06", "2019"] $ \date ->
        bodyContains ("<code>" <> date <> "</code>")
    it "says that the field of days of the year takes them, and how one \
       \is written" $ do
      login
      checkRoute SearchHelpR
      bodyContains "<td>days of the year</td>"
      forM_ ["december-23", "december", "december-24..january-6"] $ \value ->
        bodyContains ("<code>" <> value <> "</code>")
    it "names the fields of a plain word, and those that can't be missing" $ do
      login
      checkRoute SearchHelpR
      let named place chosen = do
            htmlCount (place <> " code") (length chosen)
            forM_ chosen $ \field ->
              htmlAnyContain (place <> " code") (unpack (fhName field))
      named "#search-help-word-fields" (filter fhPlainWord fieldsHelp)
      named "#search-help-never-lacking" (filter (not . fhCanLack) fieldsHelp)
    it "writes its lists of names as a sentence does" $ do
      login
      checkRoute SearchHelpR
      -- Commas, then a word before the last; no two names with only a
      -- space between them.
      bodyContains "</code>, <code>"
      bodyContains "</code> and <code>"
      bodyContains "</code></a> or <a"
      bodyNotContains "</code> <code>"
      bodyNotContains "</code><code>"
      bodyNotContains "</a> <a"
    it "names the words that follow is:" $ do
      login
      checkRoute SearchHelpR
      htmlCount "#search-help-is-words code" (length isExtraWords)
      forM_ isExtraWords $
        htmlAnyContain "#search-help-is-words code" . unpack
    it "leaves out the fields that an anonymous visitor can't search by" $ do
      page <- anonymousPage [] getSearchHelpR
      liftIO $ do
        page `shouldSatisfy` ("<code>country</code>" `isInfixOf`)
        page `shouldSatisfy` not . ("<code>problem</code>" `isInfixOf`)
    it "is where the home page and the page of a mistake link to" $ do
      login
      checkRoute HomeR
      htmlCount "a[href$=/search/help]" 1
      get (SearchR, [("q", "countri:italy")])
      statusIs 400
      htmlCount "#search-mistake a[href$=/search/help]" 1
  describe "the suggestions for a search that is being typed" $ do
    let -- Three pictures of a folder: two of a city, one of another.
        injectCities = do
          config <- ctxConfig . appContext <$> getTestYesod
          injectImages
            [ exifImage config "2021 Hike" name $ \e ->
                e { exifCountry = Just (mkSym "Canada")
                  , exifCity = Just (mkSym city) }
            | (name, city) <- [ ("1", "New York"), ("2", "New York")
                              , ("3", "Yorkton") ] ]
        suggest :: Text -> YesodExample App ()
        suggest typed = void $ getPart SearchCompleteR [("q", typed)]
        isList = htmlCount "ul.search-suggestions[role=listbox]" 1
        rows = htmlCount "li[role=option]"
        -- The rows are these many, and each in turn has its pieces of
        -- markup.
        rowsHold :: [[LByteString]] -> YesodExample App ()
        rowsHold pieces = do
          found <- htmlQuery "li[role=option]"
          liftIO $ do
            length found `shouldBe` length pieces
            forM_ (zip found pieces) $ \(row, expected) ->
              forM_ expected $ \piece ->
                (piece, row) `shouldSatisfy` uncurry isInfixOf
        -- The list that a visitor gets who isn't logged in, on a public
        -- site.
        anonymousList :: Text -> YesodExample App Text
        anonymousList typed = do
          reply <- anonymousPage [("q", typed)] getSearchCompleteR
          case eitherDecodeStrict (encodeUtf8 reply) >>=
               parseEither (.: "html") of
            Right html -> return html
            Left err   -> liftIO . throwIO $ userError err
        inSpan :: LByteString -> LByteString -> LByteString
        inSpan part inside =
          "<span class=\"suggestion-" <> part <> "\">" <> inside <> "</span>"
    it "need a login where the search does, without a redirect to it" $ do
      requestPart SearchCompleteR [("q", "cou")]
      statusIs 401
      bodyNotContains "role=\"option\""
    it "are a list without a page around it" $ do
      login
      suggest "cou"
      isList
      htmlCount "ul" 1
      bodyNotContains "<html"
      bodyNotContains "<nav"
      bodyNotContains "<script"
    it "offer a field with what a search by it is for" $ do
      login
      suggest "cou"
      rowsHold [[ inSpan "field" "country:"
                , inSpan "note" "search by country name" ]]
      htmlCount ".suggestion-value" 0
      bodyContains "data-writes=\"country:\""
    it "have no ids, which the lists of two boxes on a page would share" $ do
      injectCities
      login
      suggest "york"
      rows 2
      bodyNotContains " id="
    it "offer the values of the library, each with its count" $ do
      injectCities
      login
      suggest "york"
      -- First the value that starts with the word.
      rowsHold
        [ [inSpan "field" "city", "ton</span>", inSpan "note" "1 picture"]
        , [inSpan "field" "city", ">New <", inSpan "note" "2 pictures"] ]
    it "mark the typed text in a value, and nothing else of it" $ do
      injectCities
      login
      suggest "york"
      bodyContains "><mark>York</mark>ton<"
      bodyContains ">New <mark>York</mark><"
      suggest "city:"
      htmlCount "mark" 0
      rowsHold [[inSpan "value" "New York"], [inSpan "value" "Yorkton"]]
    it "count the folders of an event" $ do
      injectCities
      changeFolder "2021 Hike" $ \dir ->
        dir { pdEvent = declaredEvent VacationEvent }
      login
      suggest "outing"
      rowsHold [[ inSpan "field" "event", ">An <mark>outing</mark><"
                , inSpan "note" "1 folder" ]]
    it "say what a picked row writes, which is a search for its value" $ do
      injectCities
      login
      suggest "-new"
      rows 1
      bodyContains "data-writes=\"-city=&quot;New York&quot; \""
      get (ListImagesR, [("q", "city=\"New York\" ")])
      statusIs 200
      forM_ [("1", True), ("2", True), ("3", False)] $ \(name, found) ->
        (if found then bodyContains else bodyNotContains)
          ("/view/2021%20Hike/" <> name <> "?q")
    it "offer the words of a field, without a note" $ do
      login
      suggest "month:ju"
      rowsHold [ [inSpan "field" "month:", inSpan "value" "june"]
               , [inSpan "field" "month:", inSpan "value" "july"] ]
      htmlCount ".suggestion-note" 0
      htmlCount "mark" 0
      bodyContains "data-writes=\"month:june \""
    it "are an empty list where there is nothing to offer" $ do
      login
      forM_ [ [], [("q", "")], [("q", "c")], [("q", "zzzz")]
            , [("q", "iso:")], [("q", "(((")] ] $ \params -> do
        _ <- getPart SearchCompleteR params
        isList
        rows 0
    it "are none for a text that is too long" $ do
      login
      let filled size = replicate (size - 3) ' ' <> "cou"
      suggest (filled maxCompletedLength)
      rows 1
      suggest (filled (maxCompletedLength + 1))
      rows 0
    it "leave out what an anonymous visitor can't search by" $ do
      login
      suggest "pro"
      rows 2
      htmlAnyContain ".suggestion-field" "problem:"
      suggest "has:pro"
      htmlAnyContain ".suggestion-value" "problem"
      forM_ ["pro", "has:pro"] $ \typed -> do
        page <- anonymousList typed
        liftIO $ do
          page `shouldSatisfy` ("province" `isInfixOf`)
          page `shouldSatisfy` not . ("problem" `isInfixOf`)
      page <- anonymousList "problem:"
      liftIO $ page `shouldSatisfy` not . ("<li" `isInfixOf`)

    it "have their address in the search boxes of a page" $ do
      login
      checkRoute HomeR
      htmlCount "nav input#entry[name=q][data-suggest-url$=/search/complete]" 1
      htmlCount "#main input#home-entry[data-suggest-url$=/search/complete]" 1
      get (SearchR, [("q", "countri:italy")])
      statusIs 400
      htmlCount "nav input#entry[data-suggest-url$=/search/complete]" 1
      htmlCount "input#search-again[data-suggest-url$=/search/complete]" 1

    it "have no address in a page for a visitor who must log in first" $ do
      get $ AuthR LoginR
      statusIs 200
      htmlCount "nav input#entry[name=q]" 1
      htmlCount "[data-suggest-url]" 0

  describe "problems" $ do
    it "searches by them for logged in users" $ do
      injectProblemImage
      login
      get (ListImagesR, [("q", "problem:\"bad format\"")])
      statusIs 200
      htmlAllContain "h1" "Listing images"
      bodyNotContains "Nothing found"
    it "refuses searches using them to anonymous users" $ do
      injectProblemImage
      forM_ [ [("q", "problem:\"bad format\"")]
            , [("q", "no:problem")]
            , [("q", "country=Spain or -problem:bad")]
            ] $ \params -> do
        r <- runAnonymousHandler params getListImagesR
        liftIO $ void r `shouldSatisfy` isPermissionDenied "problem"
      page <- anonymousPage [("q", "country=Spain")] getListImagesR
      liftIO $ page `shouldSatisfy` ("Listing images" `isInfixOf`)
    it "refuses them in all searches for anonymous users" $ do
      injectProblemImage
      let params = [("q", "problem:\"bad format\"")]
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
    it "searches by them in a typed search for logged in users" $ do
      injectProblemImage
      login
      get (SearchR, [("q", "problem:format")])
      statusIs 303
      location <- responseLocation
      liftIO $ location `shouldSatisfy`
        maybe False ("q=problem%3Aformat" `isInfixOf`)
      -- And it finds the picture.
      followRedirectOK
      bodyNotContains "Nothing found"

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
        get (route, [("q" :: Text, "no:folder")])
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
          allparams = ("q", "")
      liftIO $ (seResults <$> getSearchResults ctx (const results)
                                (const Nothing) ConstTrue)
        `shouldReturn` results
      login
      request $ do
        uncurry addGetParam allparams
        setMethod "GET"
        setUrl SearchViewR
      checkRedirect
