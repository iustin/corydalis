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
{-# LANGUAGE QuasiQuotes       #-}
{-# LANGUAGE TemplateHaskell   #-}


module Handler.Search ( getQuickSearchR
                      , getSearchFoldersByYearR
                      , getSearchFoldersNoYearR
                      , getSearchR
                      , getSearchViewR
                      , getBestHandler
                      ) where

import qualified Data.Map.Strict as Map

import           Handler.Utils
import           Handler.Widgets (noItemsFound)
import           Import
import           Indexer
import           Repository (imgName, imgParent)

-- | Dispatch for folders. It always goes to the List handler, until we
-- have a better one.
handlerFolders :: Route App
handlerFolders = ListFoldersR

-- | Dispatch for images.
handlerImages :: Route App
handlerImages = BrowseImagesR 0

-- | Computes the best handler, given a potential view mode and
-- presence of files in the results.
getBestHandler :: Maybe ViewMode  -- ^ View mode, if already selected
               -> Bool            -- ^ Whether images (True) or folders are desired
               -> Route App       -- ^ Best handler
getBestHandler Nothing True                 = handlerImages
getBestHandler Nothing False                = handlerFolders
getBestHandler (Just ViewSingleImage) False = handlerFolders
getBestHandler (Just ViewSingleImage) True  = SearchViewR
getBestHandler (Just ViewFoldersList) _     = handlerFolders
getBestHandler (Just ViewImagesList) False  = handlerFolders
getBestHandler (Just ViewImagesGrid) False  = handlerFolders
getBestHandler (Just ViewImagesList) True   = ListImagesR
getBestHandler (Just ViewImagesGrid) True   = handlerImages

getSearchViewR :: Handler Html
getSearchViewR = do
    (ctx, _, search_params, atom, search_string, _) <- searchContext
    images <- fst <$> liftIO (searchImages ctx atom)
    case Map.minView images of
      Just (i, _) -> do
        -- Redirects to the viewer, which then tells about the skipped
        -- filters, so they are passed on.
        skipped <- requestSkippedParams
        redirect (ViewR (imgParent i) (imgName i), search_params ++ skipped)
      Nothing     -> defaultLayout $ do
        setHtmlTitle "Searching images"
        [whamlet|
          <h1>Image search failed
          ^{noItemsFound search_string True}
         |]

getQuickSearchR :: Handler Html
getQuickSearchR = do
  q <- lookupGetParam "q"
  search <- case q of
    Nothing -> invalidArgs ["Missing search parameter ('q')"]
    Just "" -> invalidArgs ["Empty search parameter"]
    Just q' -> return q'
  pics <- getPics
  allowed <- getSymbolAccess
  (skipped, atom) <- case genQuickSearchParams allowed pics search of
    Left err -> invalidArgs [err]
    Right p' -> return p'
  case atom of
    Nothing -> defaultLayout $ do
      setHtmlTitle "quick search"
      $(widgetFile "quicksearchfail")
    Just atom' -> do
      viewMode <- getLastViewMode
      let handler = getBestHandler viewMode (atomFindsFiles atom')
      -- The page tells about the skipped filters, see 'getAtomParams'.
      redirect (handler, atomToParams atom' ++ skippedParams skipped)

getSearchFoldersByYearR :: Text -> Handler Html
getSearchFoldersByYearR year = do
  -- Folders go to list directly, not browse.
  redirect (ListFoldersR, [(symbolName TYear, year)])

getSearchFoldersNoYearR :: Handler Html
getSearchFoldersNoYearR = do
  -- Folders go to list directly, not browse.
  redirect (ListFoldersR, [(negSymbolName TYear, "")])

getSearchR :: Handler Html
getSearchR = do
  (_, _, params, atom, _, _) <- searchContext
  viewMode <- getLastViewMode
  let findsImages = atomFindsFiles atom
      handler = getBestHandler viewMode findsImages
  redirect (handler, params)
