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

import qualified Data.Map.Strict as Map

import           Handler.PageKeys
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
getBrowseImagesR page = do
  checkPageIndex page
  (ctx, config, params, atom, search_string, _) <- searchContext
  foldersR <- getFoldersRoute
  (results, steps) <- liftIO $ searchImagesAndSteps ctx atom
  let elems' = Map.elems (fst results)
      pageSize = cfgPageSize config
      (before, own, after) = aroundPage pageSize page elems'
      elems = before ++ own
      hasNext = not $ null after
      nextPage = page + 1
      can_find_elems = atomFindsFiles atom
      shortcuts = do
        viewerKey can_find_elems params
        listKey can_find_elems params
        foldersKey params
  defaultLayout $ do
    setHtmlTitle "browsing images"
    $(widgetFile "browse")

-- | One page of the image grid of a search, which the grid's script
-- adds to the ones it has (see 'getBrowseImagesR'): the page's images
-- alone, with where the next page is in @next@, if there is one. A page
-- past the last image has no images.
--
-- It has an address of its own, so that the answer doesn't depend on a
-- request header (see the design record of the image grid).
getGridPageR :: Int -> Handler Value
getGridPageR page = do
  checkPageIndex page
  (ctx, config, params, atom, _, _) <- searchContext
  results <- liftIO $ searchImages ctx atom
  render <- getUrlRenderParams
  let (_, own, after) =
        aroundPage (cfgPageSize config) page (Map.elems $ fst results)
      next | null after = Nothing
           | otherwise  = Just $ render (GridPageR (page + 1)) params
  partReply (imageGridItems config params own) ["next" .= next]

-- | Refuses a negative index of a page.
checkPageIndex :: Int -> Handler ()
checkPageIndex page =
  when (page < 0) $
    invalidArgs ["Negative page index"]

-- | Splits the images of a search at one of its pages, given the size
-- of a page and the page's index: the images before the page, its own,
-- and those after it.
aroundPage :: Int -> Int -> [a] -> ([a], [a], [a])
aroundPage pageSize page images = (before, own, after)
  where
    -- Computed as Integers, as page times page size can be past the
    -- largest Int (for a crafted page number); it is only turned back
    -- into an Int once within the list.
    start = min (toInteger page * toInteger pageSize)
                (toInteger $ length images)
    (before, rest) = splitAt (fromInteger start) images
    (own, after) = splitAt pageSize rest
