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
{-# LANGUAGE RecordWildCards   #-}
{-# LANGUAGE TemplateHaskell   #-}

module Handler.Browse ( getBrowseImagesR
                      ) where

import           Data.Aeson.Text (encodeToLazyText)
import qualified Data.CaseInsensitive as CI
import qualified Data.Map.Strict as Map

import           Handler.Utils
import           Handler.Widgets
import           Import
import           Indexer

-- | The request header, and its value, with which the image grid's
-- script asks for the images of one page only: the usual ones for
-- requests made by scripts. Only this value counts, as some browsers
-- embedded in applications send the header with every request, with
-- the name of the application.
onlyPageHeader :: CI.CI ByteString
onlyPageHeader = "X-Requested-With"

onlyPageValue :: ByteString
onlyPageValue = "XMLHttpRequest"

-- | The image grid of a search.
--
-- A page loaded by a browser has all the images up to the end of the
-- requested page, so that reloading the grid, or coming back to it,
-- after scrolling shows what was there before, at the same place: the
-- address follows the scrolling (see @js/grid.ts@), and the rows of
-- the grid have their place before the pictures load. The script
-- itself asks only for the images of one page, to add to the ones it
-- has, which it says with the header in 'onlyPageHeader'.
getBrowseImagesR :: Int -> Handler Html
getBrowseImagesR page = do
  when (page < 0) $
    invalidArgs ["Negative page index"]
  (ctx, config, params, atom, search_string, _) <- searchContext
  foldersR <- getFoldersRoute
  onlyPage <- (== Just onlyPageValue) <$> lookupHeader onlyPageHeader
  -- The two answers have the same address, so a cache must not give
  -- one for the other (e.g. the script's page when going back in the
  -- history). A precaution: pages are sent as not to be reused without
  -- asking (see Application), and Chromium asks again for this one
  -- when going back, also without this header.
  addHeader "Vary" (decodeUtf8 $ CI.original onlyPageHeader)
  elems' <- liftIO $ Map.elems . fst <$> searchImages ctx atom
  let pageSize = cfgPageSize config
      -- Computed as Integers, as page times page size can be past the
      -- largest Int (for a crafted page number); they are only turned
      -- back into Ints once within the list. A page past the last
      -- image has no images of its own.
      pageStart = toInteger page * toInteger pageSize
      pageEnd = min (pageStart + toInteger pageSize)
                    (toInteger $ length elems')
      (upToPage, remElems) = splitAt (fromInteger pageEnd) elems'
      elems
        | not onlyPage = upToPage
        | pageStart >= pageEnd = []
        | otherwise = drop (fromInteger pageStart) upToPage
      -- The first page among the images sent.
      firstPage = if onlyPage then page else 0
      imagesize = cfgBrowsingSize config
      nextPage = page + 1
      can_find_elems = atomFindsFiles atom
  debug <- encodeToLazyText . appShouldLogAll . appSettings <$> getYesod
  defaultLayout $ do
    setHtmlTitle "browsing images"
    $(widgetFile "browse")
