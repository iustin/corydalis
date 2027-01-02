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

-- | The keys of a page that lead to other pages.
--
-- A page has them as links that aren't shown. The page's script (see
-- @js\/shortcuts.ts@) follows a link when its key is pressed, and lists
-- the links in its help. The viewer has a script and addresses of its own
-- (see "Handler.View"), but its keys mean the same.
module Handler.PageKeys
  ( pageKeys
  , keyTo
  , noKey
  , viewerKey
  , gridKey
  , listKey
  , foldersKey
  , folderGridKey
  , folderListKey
  , everythingKeys
  , foldersOnlyMessage
  ) where

import           Import

-- | The place of a page's keys.
pageKeys :: Widget -> Widget
pageKeys shortcuts = [whamlet|
  <nav #page-keys hidden>
    ^{shortcuts}
  |]

-- | A key that leads to a page, and what the help says about it.
keyTo :: Text -> Text -> (Route App, UrlParams) -> Widget
keyTo key label target =
  [whamlet|<a data-shortcut=#{key} href=@?{target}>#{label}|]

-- | A key that leads nowhere on this page, what it does on others, and
-- why it doesn't here, which pressing it says.
noKey :: Text -> Text -> Text -> Widget
noKey key label reason =
  [whamlet|<span data-shortcut=#{key} data-unavailable=#{reason}>#{label}|]

-- | Says why a search leads to no pictures.
foldersOnlyMessage :: Text
foldersOnlyMessage = "This search can't find pictures, only folders"

-- | A key that leads to the pictures of a search, if it can find any
-- (see 'Indexer.atomFindsFiles'), and otherwise says that it can't.
picturesKey :: Text -> Text -> Route App -> Bool -> UrlParams -> Widget
picturesKey key label route True params = keyTo key label (route, params)
picturesKey key label _ False _ = noKey key label foldersOnlyMessage

-- | The keys to the views of the pictures of a search, given whether it
-- can find any, and its parameters.
viewerKey, gridKey, listKey :: Bool -> UrlParams -> Widget
viewerKey = picturesKey "v" "The pictures of the search, one by one" SearchViewR
gridKey   = picturesKey "b" "The pictures of the search, as a grid" (BrowseImagesR 0)
listKey   = picturesKey "l" "The pictures of the search, as a list" ListImagesR

-- | The key to the folders of a search, in the view shown last.
foldersKey :: UrlParams -> Widget
foldersKey params = do
  foldersR <- handlerToWidget getFoldersRoute
  keyTo "d" "The folders of the search" (foldersR, params)

-- | The keys to the pictures of a single folder.
folderGridKey, folderListKey :: ShortText -> UrlParams -> Widget
folderGridKey folder params =
  keyTo "B" "The pictures of the folder, as a grid" (FolderR folder, params)
folderListKey folder params =
  keyTo "L" "The pictures of the folder, as a list" (FolderListR folder, params)

-- | The keys of a page that is not about a search, to the views of all
-- the pictures and folders.
everythingKeys :: Widget
everythingKeys = do
  foldersR <- handlerToWidget getFoldersRoute
  keyTo "v" "All pictures, one by one" (SearchViewR, [])
  keyTo "b" "All pictures, as a grid" (BrowseImagesR 0, [])
  keyTo "l" "All pictures, as a list" (ListImagesR, [])
  keyTo "d" "All folders" (foldersR, [])
