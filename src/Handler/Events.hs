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

{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NoCPP                 #-}
{-# LANGUAGE NoImplicitPrelude     #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE QuasiQuotes           #-}
{-# LANGUAGE TemplateHaskell       #-}
{-# LANGUAGE TypeFamilies          #-}

-- | The Curate page for folder events: the folders that look like an
-- event but declare nothing, and the ones with a @corydalis.yaml@.
module Handler.Events
  ( getCurateEventsR
  , suggestedFolders
  , declaredFolders
  , byYear
  , hintReason
  , folderDays
  ) where

import qualified Data.Map.Strict  as Map
import qualified Data.Text.Short  as TS
import           Data.Time        (LocalTime (..), diffDays)

import           Handler.Utils
import           Import
import           Repository
import           Repository.Build (folderHint, hintMinPics)

-- | The folders that declare nothing, but look like an event, with
-- why.
suggestedFolders :: Repository -> [(PicDir, EventHint)]
suggestedFolders pics =
  [ (dir, hint)
  | dir <- Map.elems (repoDirs pics)
  , Unreviewed <- [pdEvent dir]
  , Just hint <- [folderHint dir]
  ]

-- | The folders with a @corydalis.yaml@ (declaring an event, or that
-- the folder is day-to-day), with the file's path.
declaredFolders :: Repository -> [(PicDir, ShortText)]
declaredFolders pics =
  [ (dir, file)
  | dir <- Map.elems (repoDirs pics)
  , Just file <- [curationFile (pdEvent dir)]
  ]

-- | Groups folders by year, oldest first, and the folders of a year
-- by date (then name); folders without a year come last.
byYear :: [(PicDir, a)] -> [(Maybe Integer, [(PicDir, a)])]
byYear rows =
  map (\(_, (year, folders)) -> (year, sortOn (folderOrder . fst) folders)) .
  Map.toAscList $
  Map.fromListWith (\new old -> (fst old, snd old ++ snd new))
    [ (yearOrder (pdYear dir), (pdYear dir, [row])) | row@(dir, _) <- rows ]
  where
    yearOrder y = (isNothing y, y)
    folderOrder dir = (isNothing (pdTimestamp dir), pdTimestamp dir, pdName dir)

-- | Why a folder looks like an event, as a short sentence.
hintReason :: EventHint -> Text
hintReason SeveralDays  = "Its pictures span more than two days."
hintReason AWeekOrMore  = "Its pictures span a week or more."
hintReason ManyPictures = "It has at least " <> tshow hintMinPics <> " pictures."

-- | The number of days a folder's pictures span, counting the first
-- and the last one.
folderDays :: PicDir -> Maybe Integer
folderDays dir = do
  (start, end) <- sDateRange (pdStats dir)
  pure $ diffDays (localDay end) (localDay start) + 1

-- | The dates of a folder's pictures, as text.
folderDates :: PicDir -> Text
folderDates dir =
  case sDateRange (pdStats dir) of
    Nothing -> "unknown"
    Just (start, end)
      | localDay start == localDay end -> day start
      | otherwise -> day start <> " to " <> day end
  where day = pack . formatTime defaultTimeLocale "%Y-%m-%d"

yearLabel :: Maybe Integer -> Text
yearLabel = maybe "Unknown year" tshow

-- | The label of what a folder's file declares.
declaredLabel :: EventCuration -> Text
declaredLabel (Tagged _ ev) = fst (eventKindInfo (eventKind ev))
declaredLabel DayToDay {}   = "Day-to-day"
declaredLabel Unreviewed    = ""

-- | The name of the event a folder's file declares, if any.
declaredName :: EventCuration -> Maybe Text
declaredName = fmap (TS.toText . eventName) . taggedEvent

getCurateEventsR :: Handler Html
getCurateEventsR = do
  pics <- getPics
  showPath <- getStoragePathRenderer
  let suggested = suggestedFolders pics
      declared = declaredFolders pics
  defaultLayout $ do
    setHtmlTitle "folder events"
    $(widgetFile "curate-events")
