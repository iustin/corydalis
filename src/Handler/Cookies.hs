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
{-# LANGUAGE NoCPP             #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Handler.Cookies
  ( viewCookieName
  , lastViewCookie
  , foldersViewCookieName
  , foldersViewCookie
  , folderViewCookieName
  , folderViewCookie
  ) where

import           Import.NoFoundation

import           Data.Time
import           Web.Cookie

-- | Name of the last view cookie.
viewCookieName :: Text
viewCookieName = "corydalis.last-view"

-- | Template for the view cookie.
baseViewCookie :: SetCookie
baseViewCookie =
  def { setCookieName = encodeUtf8 viewCookieName
      , setCookiePath = Just $ encodeUtf8 ("/"::Text)
      , setCookieMaxAge = Just . secondsToDiffTime $ 86400 * 7 * 52
      , setCookieDomain = Nothing
      , setCookieHttpOnly = True
      , setCookieSecure = True
      , setCookieSameSite = Just sameSiteStrict
      }

-- | Actual view cookie for a view mode.
lastViewCookie :: Bool -> ViewMode -> SetCookie
lastViewCookie secureCookies vm =
  baseViewCookie { setCookieValue  = formatViewMode vm
                 , setCookieSecure = secureCookies
                 }

-- | Name of the cookie keeping the last view of the folders list.
foldersViewCookieName :: Text
foldersViewCookieName = "corydalis.folders-view"

-- | The cookie keeping the last view of the folders list: a cookie of
-- its own, as the folders list is on the way to the image views, and
-- would otherwise replace the last of those.
foldersViewCookie :: Bool -> FoldersView -> SetCookie
foldersViewCookie secureCookies view =
  baseViewCookie { setCookieName   = encodeUtf8 foldersViewCookieName
                 , setCookieValue  = formatFoldersView view
                 , setCookieSecure = secureCookies
                 }

-- | Name of the cookie keeping the last view of a folder's page.
folderViewCookieName :: Text
folderViewCookieName = "corydalis.folder-view"

-- | The cookie keeping the last view of a folder's page, which is the
-- view that links to a folder lead to.
folderViewCookie :: Bool -> FolderView -> SetCookie
folderViewCookie secureCookies view =
  baseViewCookie { setCookieName   = encodeUtf8 folderViewCookieName
                 , setCookieValue  = formatFolderView view
                 , setCookieSecure = secureCookies
                 }
