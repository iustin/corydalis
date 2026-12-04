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
{-# LANGUAGE TupleSections     #-}

{-|

How the folders list presents its folders: their kinds, their names,
and their grouping by year and month; and how a folder's page presents
its pictures: by sub-folder, and the days they are from. No handler
code, so that it can be tested on its own.

-}

module Handler.FolderGroups
  ( folderKinds
  , FolderKind(..)
  , kindName
  , kindPlural
  , kindIcon
  , kindData
  , folderDisplayName
  , YearGroup(..)
  , MonthGroup(..)
  , mgShown
  , mgFolded
  , groupFolders
  , foldMinFolders
  , foldMinDayToDay
  , monthFolders
  , yearFolders
  , imageSubFolder
  , imageBaseName
  , groupBySubFolder
  , showDayRange
  ) where

import           Data.Char           (isDigit)
import qualified Data.Map.Strict     as Map
import qualified Data.Text           as Text
import qualified Data.Text.Short     as TS
import           Data.Time.Calendar  (fromGregorianValid)

import           AtomTypes           (eventKindOp, showEventKind)
import           Import.NoFoundation

-- | What the pages show a folder as: an event of some kind, or a
-- folder without one (a "day-to-day" folder). It is not what the
-- folder declares: a folder that declares nothing is shown as the
-- kind of event that it looks like, if any (see
-- 'Handler.List.folderKind').
data FolderKind
  = EventFolder !EventKind
  | DayToDayFolder
  deriving (Show, Eq, Ord)

-- | The kinds of folders, in the order the folders list offers them:
-- the kinds of events (the vacations first, the events of any other
-- kind last), then the day-to-day folders.
folderKinds :: [FolderKind]
folderKinds =
  [ EventFolder GrandVacationEvent
  , EventFolder GetawayEvent
  , EventFolder BirthdayEvent
  , EventFolder WorkTripEvent
  , EventFolder GenericEvent
  , DayToDayFolder
  ]

-- | The name of a folder's kind, for one folder.
kindName :: FolderKind -> Text
kindName (EventFolder GrandVacationEvent) = "Grand vacation"
kindName (EventFolder GetawayEvent)       = "Getaway"
kindName (EventFolder BirthdayEvent)      = "Birthday"
kindName (EventFolder WorkTripEvent)      = "Work trip"
kindName (EventFolder GenericEvent)       = "Event"
kindName DayToDayFolder                   = "Day-to-day"

-- | The name of a folder's kind, for a set of folders.
kindPlural :: FolderKind -> Text
kindPlural (EventFolder GrandVacationEvent) = "Grand vacations"
kindPlural (EventFolder GetawayEvent)       = "Getaways"
kindPlural (EventFolder BirthdayEvent)      = "Birthdays"
kindPlural (EventFolder WorkTripEvent)      = "Work trips"
kindPlural (EventFolder GenericEvent)       = "Other events"
kindPlural DayToDayFolder                   = "Day-to-day"

-- | The icon (as Font Awesome classes) of a folder's kind.
kindIcon :: FolderKind -> Text
kindIcon (EventFolder GrandVacationEvent) = "fa-solid fa-mountain-sun"
kindIcon (EventFolder GetawayEvent)       = "fa-solid fa-car-side"
kindIcon (EventFolder BirthdayEvent)      = "fa-solid fa-cake-candles"
kindIcon (EventFolder WorkTripEvent)      = "fa-solid fa-briefcase"
kindIcon (EventFolder GenericEvent)       = "fa-regular fa-calendar-check"
kindIcon DayToDayFolder                   = "fa-regular fa-folder"

-- | The name of a folder's kind in the data of the pages (their
-- @data-kind@ attributes), which the scripts of the folders list
-- filter by: the name that searches have for a kind of event, and a
-- name of the pages' own for the folders that are no event
-- (@DAY_TO_DAY@ in @js/folders-logic.ts@).
kindData :: FolderKind -> Text
kindData (EventFolder kind) = showEventKind (eventKindOp kind)
kindData DayToDayFolder     = "day-to-day"

-- | The name to show for a folder where its date is shown next to
-- it: the folder's name without the dates it starts with
-- (@2024-07-11 Norway@ gives @Norway@, and so does
-- @2024-07-11_2024-07-19 Norway@).
--
-- The dates are dropped only if the first of them is a day of the
-- folder's pictures (from the first to the last, as given): only then
-- does the date shown next to the name say the same thing. A folder
-- named after another date than its pictures', or one without dated
-- pictures, keeps its name, and so does a name that is nothing but
-- dates, or doesn't start with one.
folderDisplayName :: Maybe (Day, Day)  -- ^ The days of the first and
                                       -- of the last picture.
                  -> Text
                  -> Text
folderDisplayName range name =
  case stripDate name of
    Just (day, rest)
      | maybe False (\(begin, end) -> begin <= day && day <= end) range
      , let title = go rest
      , not (Text.null title) -> title
    _ -> name
  where
    go t = let t' = Text.dropWhile isSeparator t
           in maybe t' (go . snd) $ stripDate t'
    stripDate t = do
      let (date, rest) = Text.splitAt 10 t
      [year, month, day] <- Just $ Text.splitOn "-" date
      guard $ map Text.length [year, month, day] == [4, 2, 2]
      guard $ Text.all isDigit (year <> month <> day)
      valid <- fromGregorianValid <$> readMay year <*> readMay month <*> readMay day
      (, rest) <$> valid
    isSeparator c = c `elem` (" -_.,"::String)

-- | The folders of a year, month by month. The year is missing for
-- the folders without a date, which are in a single group, at the
-- end.
data YearGroup a = YearGroup
  { ygYear   :: !(Maybe Integer)
  , ygMonths :: ![MonthGroup a]
  } deriving (Show, Eq)

-- | The folders of a month, in the order of their dates, each with
-- whether it is folded: shown together with the other folded ones as
-- a single item (the day-to-day folders of a month, in a year with
-- many folders), and not on its own.
data MonthGroup a = MonthGroup
  { mgMonth   :: !(Maybe Int)  -- ^ From 1 to 12; missing with the year.
  , mgFolders :: ![(a, Bool)]
  } deriving (Show, Eq)

-- | The folders of a month shown each on its own.
mgShown :: MonthGroup a -> [a]
mgShown mg = [ f | (f, False) <- mgFolders mg ]

-- | The folders of a month shown together, as a single item.
mgFolded :: MonthGroup a -> [a]
mgFolded mg = [ f | (f, True) <- mgFolders mg ]

-- | All the folders of a month.
monthFolders :: MonthGroup a -> [a]
monthFolders = map fst . mgFolders

-- | All the folders of a year.
yearFolders :: YearGroup a -> [a]
yearFolders = concatMap monthFolders . ygMonths

-- | The number of folders from which a year is too long to show every
-- folder on its own: the day-to-day folders of such a year are folded,
-- month by month. A guess: ten folders per month, which the covers
-- view still shows as a row or two of covers.
foldMinFolders :: Int
foldMinFolders = 120

-- | The number of day-to-day folders from which a month (of a year
-- with many folders) folds them: a single one takes no more room than
-- the item standing for it.
foldMinDayToDay :: Int
foldMinDayToDay = 2

-- | Groups folders by year and month, in the order of their dates
-- (the oldest first), the folders without a date last. Folders of the
-- same date keep their order.
--
-- In a year with at least 'foldMinFolders' folders, the folders that
-- aren't events are folded in every month that has at least
-- 'foldMinDayToDay' of them. The folders without a date count as a
-- year of a single month.
groupFolders :: (a -> Maybe Day)  -- ^ The date of a folder.
             -> (a -> Bool)       -- ^ Whether a folder is an event.
             -> [a]
             -> [YearGroup a]
groupFolders date isEvent =
  map yearGroup . groupOn (fmap fst . fst) .
  map (\f -> (yearMonth <$> date f, f)) .
  sortOn (\f -> (isNothing (date f), date f))
  where
    yearMonth day = let (y, m, _) = toGregorian day in (y, m)
    groupOn key = groupBy ((==) `on` key)
    yearGroup [] = YearGroup Nothing []
    yearGroup fs@((ym, _):_) =
      let folding = length fs >= foldMinFolders
      in YearGroup { ygYear = fst <$> ym
                   , ygMonths = map (monthGroup folding . map snd) $
                                groupOn fst fs
                   }
    monthGroup folding fs =
      let month = listToMaybe fs >>= date >>= Just . snd . yearMonth
          others = length $ filter (not . isEvent) fs
          folded f = folding && others >= foldMinDayToDay && not (isEvent f)
      in MonthGroup month [ (f, folded f) | f <- fs ]

-- | The sub-folder that an image is in, below its folder: an image is
-- named by the path of its files from the folder, so this is that
-- path without its last part (@day1\/morning@ for the image
-- @day1\/morning\/img_0001@). Empty for an image of the folder
-- itself.
imageSubFolder :: ImageName -> Text
imageSubFolder =
  Text.dropEnd 1 . fst . Text.breakOnEnd "/" . TS.toText . unImageName

-- | The name of an image without its sub-folder (see
-- 'imageSubFolder').
imageBaseName :: ImageName -> Text
imageBaseName = snd . Text.breakOnEnd "/" . TS.toText . unImageName

-- | The images of a folder by sub-folder (see 'imageSubFolder'), each
-- sub-folder's in the order given: the folder's own images first, then
-- the sub-folders by name (see 'naturalKey'), part by part, so that a
-- sub-folder's own sub-folders follow it. Not by the dates of their
-- pictures: pictures without good dates (screenshots, pictures
-- received from others) would move a sub-folder anywhere, while the
-- names are what one chooses.
groupBySubFolder :: (a -> ImageName) -> [a] -> [(Text, [a])]
groupBySubFolder name images =
  map (second reverse) . sortOn (byName . fst) . Map.toList $
  Map.fromListWith (++) [ (imageSubFolder (name image), [image]) | image <- images ]
  where byName sub =
          (not (Text.null sub), map naturalKey (Text.splitOn "/" sub), sub)

-- | A part of a name, for ordering names (see 'naturalKey').
data NamePart = NameNumber !Integer | NameText !Text
  deriving (Eq, Ord, Show)

-- | What orders names as people do: the numbers in them by their
-- values (@day2@ before @day10@), the rest ignoring case. Names equal
-- this way need another order after it.
naturalKey :: Text -> [NamePart]
naturalKey name
  | Text.null name = []
  | otherwise =
      let (part, rest) = Text.span isDigit name
      in if Text.null part
           then let (letters, rest') = Text.break isDigit name
                in NameText (Text.toCaseFold letters) : naturalKey rest'
           else NameNumber (fromMaybe 0 (readMay part)) : naturalKey rest

-- | The days from a first to a last one, with their weekdays, saying
-- once what they share: @Thu 11 Jul 2024@, @Thu 11 – Sun 14 Jul
-- 2024@, @Fri 28 Jun – Wed 3 Jul 2024@, @Mon 30 Dec 2024 – Thu 2 Jan
-- 2025@. Without the year if so asked, for where the year is known,
-- unless the days are of two years.
showDayRange :: Bool  -- ^ Whether to show the year.
             -> Day
             -> Day
             -> Text
showDayRange withYear begin end
  | begin == end           = fmt (day <> month <> year) begin
  | (by, bm) == (ey, em)   = fmt day begin <> to <> fmt (day <> month <> year) end
  | by == ey               = fmt (day <> month) begin <> to <> fmt (day <> month <> year) end
  | otherwise              = fmt (day <> month <> " %Y") begin <> to <> fmt (day <> month <> " %Y") end
  where
    (by, bm, _) = toGregorian begin
    (ey, em, _) = toGregorian end
    fmt :: String -> Day -> Text
    fmt f = pack . formatTime defaultTimeLocale f
    day = "%a %-d"
    month = " %b"
    year = if withYear then " %Y" else ""
    to = " – "
