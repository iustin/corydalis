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
{-# LANGUAGE RecordWildCards       #-}
{-# LANGUAGE TemplateHaskell       #-}
{-# LANGUAGE TupleSections         #-}
{-# LANGUAGE TypeFamilies          #-}
{-# LANGUAGE ViewPatterns          #-}

module Handler.Items
  ( itemDiv
  , eventsDiv
  , allPicsDiv
  ) where

import qualified Data.Text.Short     as TS
import           Data.Time.Calendar
import           Data.Time.Clock
import           Data.Time.LocalTime (LocalTime (localDay), getTimeZone,
                                      utcToLocalTime)
import           Exif                (formatPerson)
import           Handler.Utils
import           Import
import           Indexer
import           Repository          (Image (..))

divClassForNoAtom :: Symbol -> Text
divClassForNoAtom TProblem = "border-info"
divClassForNoAtom _        = "border-warning"

divClassForAtom :: Symbol -> Text
divClassForAtom TProblem = "border-warning"
divClassForAtom _        = ""

formatter :: Symbol -> (Text -> Text)
formatter TPerson = formatPerson True . TS.fromText
formatter _       = id

localToday :: IO Day
localToday = do
  utc <- getCurrentTime
  zone <- getTimeZone utc
  let localTime = utcToLocalTime zone utc
  return . localDay $ localTime

itemHeader :: Symbol -> Widget
itemHeader symbol =
  [whamlet|
          <div .card-header .py-2>
            <span class="#{atomIcon symbol}">
            #{symbolPlCap symbol}
          |]

itemDiv :: Symbol -> Bool -> ([Text], [Text]) -> Widget
itemDiv symbol buttons (items, length -> rcount) = do
  foldersR <- handlerToWidget getFoldersRoute
  let dclass = if null items
               then divClassForNoAtom
               else divClassForAtom
      atom = symbolName symbol
      route = case symbol of
        TYear     -> foldersR
        TCountry  -> foldersR
        TProvince -> foldersR
        TCity     -> foldersR
        TLocation -> foldersR
        _         -> SearchR
  $(widgetFile "itemdiv")

-- | The card of the folder events: a search for each of the given
-- kinds of event (the kinds that folders declare), named by its
-- plural, and links to the lists of the events and of their kinds.
eventsDiv :: [EventKind] -> Widget
eventsDiv kinds = $(widgetFile "eventsdiv")

allPicsDiv :: Maybe Image -> Widget
allPicsDiv randomImage = do
  today <- liftIO localToday
  let (_, thisMonth, thisDay) = toGregorian today
      dow = dayOfWeek today
      -- It's unlikely that we can't resolve the month, but…
      thisMonthOp = fromMaybe Indexer.January (intToMonth thisMonth)
      onThisDate = atomToParams $ And (Month thisMonthOp) (Day (MonthDay thisDay))
      -- We're lucky here that the Data.Time.Calendar days of week enum
      -- indices are the same as ours.
      onThisDoW = atomToParams . Day . fromMaybe Indexer.Monday . intToWeekDay . fromEnum $ dow
  $(widgetFile "alldiv")
