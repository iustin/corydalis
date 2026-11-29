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

import           TestImport

import qualified Data.Text        as Text
import           Network.Wai.Test (simpleHeaders)

import           Indexer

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
    it "checks empty search on page 0" $ do
      login
      checkRoute $ BrowseImagesR 0
      htmlAnyContain "div.card-header" "Nothing found"
      htmlAnyContain "div.card-body" "doesn't match any images"
      bodyContains "data-page-index=\"0\""
      bodyContains "data-initial-count=\"0\""
      htmlCount ".page-load-status" 0
    it "shows the image grid with page load status messages" $ do
      ctx <- appContext <$> getTestYesod
      injectImages [simpleRawImage (ctxConfig ctx)]
      login
      checkRoute $ BrowseImagesR 0
      bodyContains "data-initial-count=\"1\""
      -- The pictures on the page, not the size of a page.
      bodyContains "<span id=\"howmany\">1</span>"
      htmlCount ".grid > a.grid-item > img.grid-item-image" 1
      htmlCount ".page-load-status" 1
      htmlAnyContain ".page-load-status .infinite-scroll-request" "Loading"
      htmlAnyContain ".page-load-status .infinite-scroll-last" "No more images"
      htmlAnyContain ".page-load-status .infinite-scroll-error"
        "Failed to load more images"
    it "sends a browser all the pages up to the requested one" $ do
      (pageSize, total) <- injectPageAndABit
      login
      checkRoute $ BrowseImagesR 0
      htmlCount ".grid > .grid-item" pageSize
      htmlCount ".pagination-next" 1
      bodyContains $ "data-page-size=\"" <> show pageSize <> "\""
      -- The script's request for a page has the same address.
      variesByScript
      checkRoute $ BrowseImagesR 1
      htmlCount ".grid > .grid-item" total
      bodyContains "data-page-index=\"1\""
      bodyContains "data-first-page=\"0\""
      bodyContains $ "data-initial-count=\"" <> show total <> "\""
      bodyContains $ "<span id=\"howmany\">" <> show total <> "</span>"
      htmlCount ".pagination-next" 0
    it "sends the script only the requested page" $ do
      (pageSize, total) <- injectPageAndABit
      login
      scriptPage 0
      htmlCount ".grid > .grid-item" pageSize
      htmlCount ".pagination-next" 1
      bodyContains $ imageNamed pageSize
      bodyNotContains $ imageNamed (pageSize + 1)
      variesByScript
      scriptPage 1
      bodyContains "data-first-page=\"1\""
      htmlCount ".grid > .grid-item" (total - pageSize)
      htmlCount ".pagination-next" 0
      bodyNotContains $ imageNamed pageSize
      bodyContains $ imageNamed (pageSize + 1)
      scriptPage 2
      htmlCount ".grid-item" 0
    it "takes other requests with the script's header as a browser's" $ do
      (_, total) <- injectPageAndABit
      login
      -- As from a browser embedded in an application, which sends the
      -- name of the application with every request.
      request $ do
        setMethod "GET"
        setUrl $ BrowseImagesR 1
        addRequestHeader ("X-Requested-With", "com.example.app")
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
        -- And none to the script, as the page itself has none.
        scriptPage page
        htmlCount ".grid-item" 0
        htmlCount ".pagination-next" 0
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
        checkRouteIsWithParams (BrowseImagesR 0) (atomToParams (FClass fclass)) 200
        bodyContains "not able to match files"

-- | Adds a page of images and a few more to the repository, returning
-- the size of a page and the number of images.
injectPageAndABit :: YesodExample App (Int, Int)
injectPageAndABit = do
  config <- ctxConfig . appContext <$> getTestYesod
  let pageSize = cfgPageSize config
      total = pageSize + 4
  injectImages [ exifImage config "browse" (pack $ imageNamed i) id
               | i <- [1..total] ]
  return (pageSize, total)

-- | The name of the n-th image of 'injectPageAndABit', in the order of
-- the grid.
imageNamed :: Int -> String
imageNamed n = "pic-" <> replicate (3 - length digits) '0' <> digits
  where digits = show n

-- | Checks that the response says that it depends on the header the
-- script sends (among the others it depends on).
variesByScript :: YesodExample App ()
variesByScript = withResponse $ \response -> liftIO $
  [ Text.strip v | (name, values) <- simpleHeaders response, name == "Vary"
                 , v <- Text.splitOn "," (decodeUtf8 values) ]
    `shouldSatisfy` elem "X-Requested-With"

-- | Requests a page of the image grid as its script does.
scriptPage :: Int -> YesodExample App ()
scriptPage page = do
  request $ do
    setMethod "GET"
    setUrl $ BrowseImagesR page
    addRequestHeader ("X-Requested-With", "XMLHttpRequest")
  statusIs 200
