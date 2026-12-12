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
                      , getGridPageR
                      ) where

import           Data.Aeson.Text (encodeToLazyText)
import qualified Data.Map.Strict as Map

import           Handler.Utils
import           Handler.Widgets
import           Import
import           Indexer

-- | The image grid of a search, as loaded by a browser.
--
-- The page has all the images up to the end of the requested page, so
-- that reloading the grid, or coming back to it, after scrolling shows
-- what was there before, at the same place: the address follows the
-- scrolling (see @js/grid.ts@), and the rows of the grid have their
-- place before the pictures load.
getBrowseImagesR :: Int -> Handler Html
getBrowseImagesR = browseImages False

-- | One page of the image grid of a search, which the grid's script
-- adds to the ones it has (see 'getBrowseImagesR').
--
-- It has an address of its own, which a browser never loads as a
-- document, and the script never asks for the grid's: the answer
-- depends on the address alone, not on a request header that a
-- browser, cache or proxy could leave out, add or mix up (see the
-- design record of the image grid).
getGridPageR :: Int -> Handler Html
getGridPageR = browseImages True

-- | The image grid of a search: all the images up to the end of the
-- requested page, or (for the script) that page alone.
browseImages :: Bool -> Int -> Handler Html
browseImages onlyPage page = do
  when (page < 0) $
    invalidArgs ["Negative page index"]
  (ctx, config, params, atom, search_string, _) <- searchContext
  foldersR <- getFoldersRoute
  (results, searchSteps') <- liftIO $ searchImagesAndSteps ctx atom
  let elems' = Map.elems (fst results)
      pageSize = cfgPageSize config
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
      nextPage = page + 1
      can_find_elems = atomFindsFiles atom
      -- Only the whole page has the links (the script takes the
      -- grid's items alone from one page).
      steps = if onlyPage then Nothing else searchSteps'
  debug <- encodeToLazyText . appShouldLogAll . appSettings <$> getYesod
  defaultLayout $ do
    setHtmlTitle "browsing images"
    $(widgetFile "browse")
