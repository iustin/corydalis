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

{-# LANGUAGE GADTs              #-}
{-# LANGUAGE StandaloneDeriving #-}

-- | The atoms that a search is made of: a term for each search
-- symbol, and the atoms that join others.
--
-- They are apart from "Indexer", which says what each atom means and
-- how it is matched, so that the modules below it can name a search:
-- the cache of the searches (see "Repository.State") keeps, with the
-- results of a search, the searches one step away from it.

module Indexer.Atom
  ( Atom (..)
  , StrOp (..)
  , NumOp (..)
  , FuzzyText (..)
  , makeFuzzy
  , unFuzzyToText
  ) where

import           Data.Text                   (Text)
import           Data.Text.Short             (ShortText)
import qualified Data.Text.Short             as TS
import           Data.Time.Calendar          (Day)

import           AtomTypes
import           Exif.EquivalentFocalLength
import           Exif.Exposure
import           Exif.MegapixelCount
import           Indexer.CalendarDay         (CalendarOp)
import           Repository                  (MediaType)
import           Types                       (FolderClass, ImageAspect,
                                              ImageShape, ImageStatus,
                                              RoleName)
import           Utils.TextFolding           (foldText)

-- | A text to look for inside values, whatever their case and the
-- accents on their letters: the text as 'foldText' folds it.
newtype FuzzyText = FuzzyText { unFuzzy :: ShortText }
  deriving (Show, Eq)

makeFuzzy :: Text -> FuzzyText
makeFuzzy = FuzzyText . TS.fromText . foldText

unFuzzyToText :: FuzzyText -> Text
unFuzzyToText = TS.toText . unFuzzy

data StrOp = OpEqual ShortText
           | OpFuzzy FuzzyText
           | OpMissing
           deriving (Show, Eq)

data NumOp a where
  OpEq :: (Eq a) => a -> NumOp a
  OpNe :: (Eq a) => a -> NumOp a
  OpNa :: NumOp a
  OpLt :: (Ord a) => a -> NumOp a
  OpLe :: (Ord a) => a -> NumOp a
  OpGe :: (Ord a) => a -> NumOp a
  OpGt :: (Ord a) => a -> NumOp a
  -- | A value from the first to the second, both included; the first
  -- is below the second (see @numRange@ of "Indexer", which builds
  -- it).
  OpRange :: (Ord a) => a -> a -> NumOp a

deriving instance Show a => Show (NumOp a)
deriving instance Eq   a => Eq   (NumOp a)

data Atom = Country  StrOp
          | Province StrOp
          | City     StrOp
          | Location StrOp
          | Person   StrOp
          | Keyword  StrOp
          | Title    StrOp
          | Caption  StrOp
          | Year     (NumOp Integer)
          | Season   SeasonOp
          | Month    MonthOp
          | Day      DayOp
          -- | Matches the day that a picture was taken on; a span of
          -- days is a range.
          | Date     (NumOp Day)
          -- | Matches the day of the year that a picture was taken
          -- on, whatever the year.
          | EveryYear CalendarOp
          | Camera   StrOp
          | Lens     StrOp
          | FStop    (NumOp ApertureStop)
          | ShutterSpeed (NumOp ShutterStop)
          | Iso      (NumOp IsoStop)
          | FocalLength (NumOp EquivalentFocalLength)
          | PhysicalFocalLength (NumOp Double)
          | Problem  StrOp
          | Type     MediaType
          | Folder   StrOp
          | FileName StrOp
          | Status   ImageStatus
          | FClass   FolderClass
          | Rating   (NumOp Int)
          | PplCnt   (NumOp Int)
          | KwdCnt   (NumOp Int)
          | FlashSrc FlashOp
          | FlashMode StrOp
          | Megapixels (NumOp MegapixelQuery)
          -- | Matches the shape that a picture is shown in (see
          -- 'Repository.imageShape'), or with 'Nothing' the images
          -- that have no shape.
          | Shape (Maybe ImageShape)
          -- | Matches the aspect ratio that a picture is shown in
          -- (see 'Repository.imageAspect'), or with 'Nothing' the
          -- images that have none.
          | Aspect (Maybe ImageAspect)
          -- | Matches the role that an image has with composite
          -- images (see 'Repository.roleName').
          | Role RoleName
          | Event StrOp       -- ^ Matches the name of the declared event
          | EventKind KindOp  -- ^ Matches the declared event's kind, or its category
          -- Meta atoms below
          | Not Atom
          | All [Atom]
          | Any [Atom]
          | ConstTrue
          deriving (Show, Eq)
