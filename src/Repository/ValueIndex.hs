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

-- | An index of the distinct values of the library's text fields,
-- for the question that a search asks of a whole field: whether any
-- of its values contains a text.
--
-- A word typed in the search box asks that of twelve text fields,
-- and most of them answer no. Asked of the folders, or of the
-- statistics of the library, each answer folds the case of every
-- value of the field again. The index keeps the values of a field
-- with their case already folded, as one text, so that an answer is
-- one search in that text.
--
-- The index is built from what a library already has (its statistics
-- and its folders, see 'Repository.setRepoExif' and
-- 'Repository.setRepoDirs'), and is not stored with it.

module Repository.ValueIndex
  ( FoldedValues
  , foldedValues
  , valuesContain
  , ValueIndex (..)
  , indexStatistics
  , indexFolderNames
  , indexEventNames
  ) where

import           Control.DeepSeq (NFData (..))
import           Data.Default    (Default (..))
import qualified Data.Map.Strict as Map
import           Data.Text       (Text)
import qualified Data.Text       as Text
import           Data.Text.Short (ShortText)
import qualified Data.Text.Short as TS

import           Exif            (GroupExif (..), NameStats)
import           Types           (SymbolizedItem, deSymbolizeItem')

-- | The values of one field: each with its case folded as a search
-- folds the values that it compares ('Text.toCaseFold'), and with a
-- line break after it.
newtype FoldedValues = FoldedValues Text
  deriving (Show, Eq)

instance NFData FoldedValues where
  rnf (FoldedValues values) = rnf values

-- | The given values of a field, which may be in any order; a value
-- given twice is kept twice.
foldedValues :: [ShortText] -> FoldedValues
foldedValues =
  FoldedValues . Text.unlines . map (Text.toCaseFold . TS.toText)

-- | Whether any of the values contains a text, which must have its
-- case folded as the values have.
--
-- There is no answer ('Nothing') for a text with a line break in it.
-- The line breaks between the values are what keeps any other text
-- from being found across two values, and a value may have line
-- breaks of its own, so nothing tells whether such a text is inside
-- one value.
valuesContain :: Text -> FoldedValues -> Maybe Bool
valuesContain folded (FoldedValues values)
  | Text.any (== '\n') folded = Nothing
    -- Every value contains the empty text.
  | Text.null folded          = Just (not (Text.null values))
  | otherwise                 = Just (folded `Text.isInfixOf` values)

-- | The values of each text field in which a plain word is searched,
-- for a whole library.
data ValueIndex = ValueIndex
  { viCountries :: !FoldedValues
  , viProvinces :: !FoldedValues
  , viCities    :: !FoldedValues
  , viLocations :: !FoldedValues
  , viPeople    :: !FoldedValues
  , viKeywords  :: !FoldedValues
  , viTitles    :: !FoldedValues
  , viCaptions  :: !FoldedValues
  , viCameras   :: !FoldedValues
  , viLenses    :: !FoldedValues
    -- ^ The names of the lenses and their specifications: a search
    -- for a lens looks in both.
  , viFolders   :: !FoldedValues
    -- ^ The names of the folders.
  , viEvents    :: !FoldedValues
    -- ^ The names of the events that the folders declare.
  } deriving (Show, Eq)

instance NFData ValueIndex where
  -- The fields are strict, and each is a strict text.
  rnf ValueIndex{} = ()

-- | The index of a library with no pictures and no folders.
instance Default ValueIndex where
  def = ValueIndex none none none none none none none none none none
          none none
    where none = foldedValues []

-- | The values that the statistics of a field count: those that some
-- picture has.
countedValues :: NameStats SymbolizedItem -> [ShortText]
countedValues stats =
  [ deSymbolizeItem' value | (Just value, count) <- Map.toList stats
                           , count > 0 ]

-- | Sets the fields whose values come from the statistics of the
-- pictures, and leaves the others.
indexStatistics :: GroupExif -> ValueIndex -> ValueIndex
indexStatistics exif index =
  index { viCountries = values gExifCountries
        , viProvinces = values gExifProvinces
        , viCities    = values gExifCities
        , viLocations = values gExifLocations
        , viPeople    = values gExifPeople
        , viKeywords  = values gExifKeywords
        , viTitles    = values gExifTitles
        , viCaptions  = values gExifCaptions
        , viCameras   = values gExifCameras
        , viLenses    = foldedValues (countedValues (gExifLenses exif) ++
                                      countedValues (gExifLensSpecs exif))
        }
  where values field = foldedValues (countedValues (field exif))

-- | Sets the names of the folders, and leaves the other fields.
indexFolderNames :: [ShortText] -> ValueIndex -> ValueIndex
indexFolderNames names index = index { viFolders = foldedValues names }

-- | Sets the names of the events that the folders declare, and leaves
-- the other fields.
indexEventNames :: [ShortText] -> ValueIndex -> ValueIndex
indexEventNames names index = index { viEvents = foldedValues names }
