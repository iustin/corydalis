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

{-|

How the folders list presents its folders: their kinds, their names,
and their grouping by year and month; and how a folder's page presents
its pictures: by sub-folder, and the days they are from. No handler
code, so that it can be tested on its own.

-}

module Handler.FolderGroups
  ( folderKinds
  , FolderKind(..)
  , folderKindName
  , folderKindPlural
  , folderKindIcon
  , folderKindData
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
  , showDay
  , showDayRange
  ) where

import           Data.Char           (isDigit)
import           Data.List.NonEmpty  (NonEmpty (..))
import qualified Data.List.NonEmpty  as NonEmpty
import qualified Data.Map.Strict     as Map
import qualified Data.Text           as Text
import qualified Data.Text.Short     as TS

import           Import.NoFoundation
import           Repository.Build    (leadingDate)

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
-- the kinds of events from the biggest to the smallest, which is
-- their own order backwards (see 'EventKind'), then the day-to-day
-- folders.
folderKinds :: [FolderKind]
folderKinds =
  map EventFolder (reverse [minBound .. maxBound]) ++ [DayToDayFolder]

-- | The name of a folder's kind, for one folder.
folderKindName :: FolderKind -> Text
folderKindName (EventFolder kind) = kdLabel (kindDef kind)
folderKindName DayToDayFolder     = "Day-to-day"

-- | The name of a folder's kind, for a set of folders.
folderKindPlural :: FolderKind -> Text
folderKindPlural (EventFolder kind) = kdPlural (kindDef kind)
folderKindPlural DayToDayFolder     = "Day-to-day"

-- | The icon (as Font Awesome classes) of a folder's kind.
folderKindIcon :: FolderKind -> Text
folderKindIcon (EventFolder kind) = kdIcon (kindDef kind)
folderKindIcon DayToDayFolder     = "fa-regular fa-folder"

-- | The name of a folder's kind in the data of the pages (their
-- @data-kind@ attributes), which the scripts of the folders list
-- filter by: the keyword of a kind of event, and for the folders
-- that are no event the keyword that says so in a @corydalis.yaml@,
-- which is the keyword of no kind (@DAY_TO_DAY@ in
-- @js/folders-logic.ts@).
folderKindData :: FolderKind -> Text
folderKindData (EventFolder kind) = eventKindKeyword kind
folderKindData DayToDayFolder     = dayToDayKeyword

-- | The name to show for a folder where its date is shown next to
-- it: the folder's name without the dates it starts with
-- (@2024-07-11 Norway@ gives @Norway@, and so does
-- @2024-07-11_2024-07-19 Norway@).
--
-- The dates are dropped only if the first of them is a day of the
-- folder (see 'folderDaySpan'): only then does the date shown next to
-- the name say the same thing. A folder named after another date than
-- its pictures' keeps its name, and so does a name that is nothing but
-- dates, or doesn't start with one.
folderDisplayName :: (Day, Day)  -- ^ The first and the last day of the
                                 -- folder (see 'folderDaySpan').
                  -> Text
                  -> Text
folderDisplayName (begin, end) name =
  case leadingDate name of
    Just (day, rest)
      | begin <= day && day <= end
      , let title = go rest
      , not (Text.null title) -> title
    _ -> name
  where
    go t = let t' = Text.dropWhile isSeparator t
           in maybe t' (go . snd) $ leadingDate t'
    isSeparator c = c `elem` (" -_.,"::String)

-- | The folders of a year, month by month.
data YearGroup a = YearGroup
  { ygYear   :: !Integer
  , ygMonths :: ![MonthGroup a]
  } deriving (Show, Eq)

-- | The folders of a month, in the order of their dates, each with
-- whether it is folded: shown together with the other folded ones as
-- a single item (the day-to-day folders of a month, in a year with
-- many folders), and not on its own.
data MonthGroup a = MonthGroup
  { mgMonth   :: !Int  -- ^ From 1 to 12.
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
-- (the oldest first). Folders of the same date keep their order.
--
-- In a year with at least 'foldMinFolders' folders, the folders that
-- aren't events are folded in every month that has at least
-- 'foldMinDayToDay' of them.
groupFolders :: (a -> Day)   -- ^ The date of a folder.
             -> (a -> Bool)  -- ^ Whether a folder is an event.
             -> [a]
             -> [YearGroup a]
groupFolders date isEvent =
  map yearGroup . groupOn (fst . fst) .
  map (\f -> (yearMonth (date f), f)) .
  sortOn date
  where
    yearMonth day = let (y, m, _) = toGregorian day in (y, m)
    groupOn key = NonEmpty.groupBy ((==) `on` key)
    yearGroup fs@(((year, _), _) :| _) =
      YearGroup { ygYear = year
                , ygMonths = map (monthGroup (length fs >= foldMinFolders)) $
                             groupOn fst fs
                }
    monthGroup folding fs@(((_, month), _) :| _) =
      let folders = map snd (toList fs)
          others = length $ filter (not . isEvent) folders
          folded f = folding && others >= foldMinDayToDay && not (isEvent f)
      in MonthGroup month [ (f, folded f) | f <- folders ]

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

-- | The days from a first to a last one, in American English, saying
-- once what they share: a single day with its weekday, @Thursday,
-- July 11, 2024@, and several without: @July 11–14, 2024@, @June 28 –
-- July 3, 2024@, @December 30, 2024 – January 2, 2025@. The dash has
-- spaces around it only between two dates that both name their month.
-- Without the year if so asked, for where the year is known, unless
-- the days are of two years.
showDayRange :: Bool  -- ^ Whether to show the year.
             -> Day
             -> Day
             -> Text
showDayRange withYear begin end
  | begin == end         = fmt "%A, " begin <> showDay withYear begin
  | (by, bm) == (ey, em) = showDay False begin <> "–" <> fmt ("%-d" <> year) end
  | by == ey             = showDay False begin <> " – " <> showDay withYear end
  | otherwise            = showDay True begin <> " – " <> showDay True end
  where
    (by, bm, _) = toGregorian begin
    (ey, em, _) = toGregorian end
    fmt :: String -> Day -> Text
    fmt f = pack . formatTime defaultTimeLocale f
    year = if withYear then ", %Y" else ""

-- | A day in American English, without its weekday: @July 11, 2024@,
-- or @July 11@ without the year, for where the year is known.
showDay :: Bool  -- ^ Whether to show the year.
        -> Day
        -> Text
showDay withYear =
  pack . formatTime defaultTimeLocale ("%B %-d" <> if withYear then ", %Y" else "")
