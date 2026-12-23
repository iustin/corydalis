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

module Handler.BrowseSpec (spec) where

import           Data.Aeson        (Object, Value (..))
import qualified Data.Aeson.KeyMap as KeyMap

import           Exif              (Exif (..))
import           TestImport

import           Indexer
import           Repository        (Image)
import           SearchLanguage    (writeSearch)

spec :: Spec
spec = parallel $ withApp $ do
  describe "checks folder browsing" $
    it "checks invalid page request" $ do
      login
      checkRouteIs (BrowseImagesR (-1)) 400
  describe "checks image browsing" $ do
    it "checks invalid page request" $ do
      login
      checkRouteIs (BrowseImagesR (-1)) 400
      checkRouteIs (GridPageR (-1)) 400
    it "checks empty search on page 0" $ do
      login
      checkRoute $ BrowseImagesR 0
      htmlAnyContain "div.card-header" "Nothing found"
      htmlAnyContain "div.card-body" "doesn't match any images"
      bodyContains "data-page-index=\"0\""
      bodyContains "data-initial-count=\"0\""
      htmlCount ".grid-loading" 0
    it "shows the image grid with the messages for its script to show" $ do
      ctx <- appContext <$> getTestYesod
      injectImages [simpleRawImage (ctxConfig ctx)]
      login
      checkRoute $ BrowseImagesR 0
      bodyContains "data-initial-count=\"1\""
      -- The pictures on the page, not the size of a page.
      bodyContains "<span id=\"howmany\">1</span>"
      htmlCount ".grid > a.grid-item > img.grid-item-image" 1
      htmlAnyContain ".grid-loading[hidden]" "Loading"
      htmlAnyContain ".grid-end[hidden]" "No more images"
      htmlAnyContain ".grid-failed[hidden]" "Failed to load more images"
    it "leads to the nearest years with pictures" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      let dated y = exifImage config (tshow y) "1" $ \e -> e { exifCreateDate = Just (exifDate y 6 1) }
      injectImages [dated 2022, dated 2024]
      login
      checkRouteIsWithParams (BrowseImagesR 0) [("q", "year:2023")] 200
      htmlCount ".search-head .search-steps a" 2
      htmlCount ".search-head .search-steps a[href$=/search/images/grid/0?q=year%3A2022]" 1
      htmlCount ".search-head .search-steps a[href$=/search/images/grid/0?q=year%3A2024]" 1
      -- From a later page of the grid, to the first.
      checkRouteIsWithParams (BrowseImagesR 2) [("q", "year:2023")] 200
      htmlCount ".search-head .search-steps a[href$=/search/images/grid/0?q=year%3A2022]" 1
    it "sends a browser all the pages up to the requested one" $ do
      (pageSize, total) <- injectPageAndABit
      login
      checkRoute $ BrowseImagesR 0
      htmlCount ".grid > .grid-item" pageSize
      htmlCount ".pagination-next" 1
      bodyContains $ "data-page-size=\"" <> show pageSize <> "\""
      checkRoute $ BrowseImagesR 1
      htmlCount ".grid > .grid-item" total
      bodyContains "data-page-index=\"1\""
      bodyContains $ "data-initial-count=\"" <> show total <> "\""
      bodyContains $ "<span id=\"howmany\">" <> show total <> "</span>"
      htmlCount ".pagination-next" 0
    it "sends the script only the requested page, and where the next is" $ do
      (pageSize, total) <- injectPageAndABit
      login
      scriptPage 0 >>= shouldLeadTo (Just "/search/images/grid-page/1?q")
      htmlCount "a.grid-item > img.grid-item-image" pageSize
      bodyContains $ imageNamed pageSize
      bodyNotContains $ imageNamed (pageSize + 1)
      scriptPage 1 >>= shouldLeadTo Nothing
      htmlCount ".grid-item" (total - pageSize)
      bodyNotContains $ imageNamed pageSize
      bodyContains $ imageNamed (pageSize + 1)
      scriptPage 2 >>= shouldLeadTo Nothing
      htmlCount ".grid-item" 0
    it "sends the script nothing but the items" $ do
      _ <- injectPageAndABit
      login
      fields <- scriptPage 0
      liftIO $ sort (KeyMap.keys fields) `shouldBe` ["html", "next"]
      forM_ ["class=\"grid\"", "<html", "<nav", "<script"] bodyNotContains
    it "leads nowhere from a last page that is full" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      let pageSize = cfgPageSize config
      injectImages $ map (pageImage config) [1..pageSize]
      login
      checkRoute $ BrowseImagesR 0
      htmlCount ".grid > .grid-item" pageSize
      htmlCount "[data-next-page]" 0
      htmlCount ".pagination-next" 0
      scriptPage 0 >>= shouldLeadTo Nothing
      htmlCount ".grid-item" pageSize
    it "keeps the search in the script's pages" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      let pageSize = cfgPageSize config
          dated y n = exifImage config (tshow y) (pack $ imageNamed n) $
            \e -> e { exifCreateDate = Just (exifDate y 6 1) }
      injectImages $ dated 2022 1 : map (dated 2023) [1..pageSize + 1]
      login
      let search = [("q", "year:2023")]
      checkRouteIsWithParams (BrowseImagesR 0) search 200
      bodyContains
        "data-next-page=\"http://localhost:3000/search/images/grid-page/1?q=year%3A2023\""
      getPart (GridPageR 0) search >>=
        shouldLeadTo (Just "/search/images/grid-page/1?q=year%3A2023")
      htmlCount ".grid-item" pageSize
      bodyNotContains "/view/2022/"
      bodyContains "?q=year%3A2023"
      getPart (GridPageR 1) search >>= shouldLeadTo Nothing
      htmlCount ".grid-item" 1
    it "gives the script the page after the document's" $ do
      _ <- injectPageAndABit
      login
      checkRoute $ BrowseImagesR 0
      -- Not the grid's address, which has all the pages up to the one in
      -- it: a browser could answer a request for it with what it kept
      -- for that address.
      bodyContains "data-path-url=\"http://localhost:3000/search/images/grid/0?q"
      bodyContains "data-next-page=\"http://localhost:3000/search/images/grid-page/1?q"
      -- The last page has none after it.
      checkRoute $ BrowseImagesR 1
      htmlCount "[data-next-page]" 0
    it "answers the grid's address with all its pages, whatever the headers" $ do
      (_, total) <- injectPageAndABit
      login
      -- As the script's requests used to say that they wanted a page
      -- alone.
      request $ do
        setMethod "GET"
        setUrl $ BrowseImagesR 1
        addRequestHeader ("X-Requested-With", "XMLHttpRequest")
      statusIs 200
      htmlCount ".grid > .grid-item" total
    it "sends all the images for a page past the end, even a huge one" $ do
      (_, total) <- injectPageAndABit
      login
      -- The index of the huge one (page times page size) doesn't fit in
      -- an Int.
      forM_ [2, maxBound] $ \page -> do
        checkRoute $ BrowseImagesR page
        htmlCount ".grid > .grid-item" total
        htmlCount ".pagination-next" 0
        htmlCount "[data-next-page]" 0
        -- And none to the script, as the page itself has none.
        scriptPage page >>= shouldLeadTo Nothing
        htmlCount ".grid-item" 0
    it "checks empty search on page 3" $ do
      login
      checkRoute $ BrowseImagesR 3
      htmlAnyContain "div.card-header" "Nothing found"
      htmlAnyContain "div.card-body" "doesn't match any images"
      bodyContains "data-page-index=\"3\""
      bodyContains "data-initial-count=\"0\""
  describe "checks that wrong filter image search shows search impossible" $
    forM_ [minBound..maxBound] $ \fclass ->
      it ("validates folder class " ++ show fclass) $ do
        login
        checkRouteIsWithParams (BrowseImagesR 0) [("q", writeSearch (FClass fclass))] 200
        bodyContains "not able to match files"

-- | Adds a page of images and a few more to the repository, returning
-- the size of a page and the number of images.
injectPageAndABit :: YesodExample App (Int, Int)
injectPageAndABit = do
  config <- ctxConfig . appContext <$> getTestYesod
  let pageSize = cfgPageSize config
      total = pageSize + 4
  injectImages $ map (pageImage config) [1..total]
  return (pageSize, total)

-- | The n-th image of the grid.
pageImage :: Config -> Int -> Image
pageImage config n = exifImage config "browse" (pack $ imageNamed n) id

-- | The name of the n-th image of the grid.
imageNamed :: Int -> String
imageNamed n = "pic-" <> replicate (3 - length digits) '0' <> digits
  where digits = show n

-- | Gets a page of the image grid as its script does.
scriptPage :: Int -> YesodExample App Object
scriptPage page = getPart (GridPageR page) []

-- | Checks where the page after one of the script's pages is: the start
-- of its address within the site, if there is one.
shouldLeadTo :: HasCallStack => Maybe Text -> Object -> YesodExample App ()
shouldLeadTo expected fields = liftIO $
  case (expected, KeyMap.lookup "next" fields) of
    (Nothing, next) -> next `shouldBe` Just Null
    (Just start, Just (String next)) ->
      unpack next `shouldStartWith` unpack ("http://localhost:3000" <> start)
    (Just _, next) -> expectationFailure $ "No next page: " <> show next
