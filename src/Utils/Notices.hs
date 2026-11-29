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

-- | Notices to the user about the request, shown by the page as
-- transient notifications (toasts, see @js/notices.ts@).
--
-- Notices only live for the request: the page layout passes those of
-- the page being rendered to its scripts, and JSON replies carry their
-- own. Nothing is kept in the session (and so in its cookie) for a
-- later page; a notice that must outlive a redirect is told to the next
-- page by its URL, as part of what the page is about (e.g. the filters
-- skipped by a quick search).
module Utils.Notices ( NoticeKind(..)
                     , Notice(..)
                     , addNotice
                     , pageNotices
                     , noticesJson
                     , noticeKindName
                     ) where

import           Data.Aeson          (encode)

import           Import.NoFoundation

-- | The kinds of notices, as Bootstrap names them (see
-- @js/toast.ts@).
data NoticeKind = NoticeSuccess
                | NoticeInfo
                | NoticeWarning
                | NoticeDanger
                deriving (Eq, Show, Enum, Bounded)

-- | The name of a kind of notice, as Bootstrap's.
noticeKindName :: NoticeKind -> Text
noticeKindName NoticeSuccess = "success"
noticeKindName NoticeInfo    = "info"
noticeKindName NoticeWarning = "warning"
noticeKindName NoticeDanger  = "danger"

instance ToJSON NoticeKind where
  toJSON = toJSON . noticeKindName

-- | A notice: its kind, and its (plain) text.
data Notice = Notice { noticeKind :: !NoticeKind
                     , noticeText :: !Text
                     } deriving (Eq, Show)

instance ToJSON Notice where
  toJSON (Notice kind msg) = object [ "kind" .= kind
                                    , "text" .= msg
                                    ]

-- | The request's notices, newest first.
newtype PageNotices = PageNotices [Notice]

-- | Adds a notice for the page rendered by this request; adding the
-- same notice again (e.g. as the code adding it runs twice) does
-- nothing.
addNotice :: MonadHandler m => NoticeKind -> Text -> m ()
addNotice kind msg = do
  PageNotices notices <- fromMaybe (PageNotices []) <$> cacheGet
  let notice = Notice kind msg
  unless (notice `elem` notices) .
    cacheSet . PageNotices $ notice:notices

-- | The request's notices, in the order they were added.
pageNotices :: MonadHandler m => m [Notice]
pageNotices = maybe [] (\(PageNotices n) -> reverse n) <$> cacheGet

-- | The notices as JSON, for the page's scripts.
noticesJson :: [Notice] -> Text
noticesJson = decodeUtf8 . toStrict . encode
