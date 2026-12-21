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
-- For the fields whose values are offered while a search is typed,
-- the index also keeps where each value starts in that text, how the
-- value is spelled, and how many pictures (or folders) have it.
--
-- The index is built from what a library already has (its statistics
-- and its folders, see 'Repository.setRepoExif' and
-- 'Repository.setRepoDirs'), and is not stored with it.

module Repository.ValueIndex
  ( FoldedValues
  , foldedValues
  , valuesContain
  , CountedValues
  , countedValues
  , valuesAsFolded
  , valuesWithCounts
  , ValueIndex (..)
  , indexStatistics
  , indexFolderNames
  , indexEventNames
  ) where

import           Control.DeepSeq     (NFData (..))
import           Data.Default        (Default (..))
import qualified Data.Map.Strict     as Map
import           Data.Text           (Text)
import qualified Data.Text           as Text
import           Data.Text.Short     (ShortText)
import qualified Data.Text.Short     as TS
import qualified Data.Text.Unsafe    as Unsafe
import qualified Data.Vector.Strict  as Strict
import qualified Data.Vector.Unboxed as Unboxed

import           Exif                (GroupExif (..), NameStats)
import           Types               (SymbolizedItem, deSymbolizeItem')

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

-- | The values of one field whose values are offered while a search
-- is typed: the text of the folded values, and of each value, in the
-- order of that text, what an offer of it needs.
data CountedValues = CountedValues
  { cvFolded  :: !FoldedValues
  , cvStarts  :: !(Unboxed.Vector Int)
    -- ^ Where each value starts in the text of the folded values,
    -- counted as that text's own search counts
    -- ('Data.Text.Internal.Search.indices'): in the units of its
    -- encoding, not in characters. One more entry, the last, is
    -- where the text ends.
  , cvSpelled :: !(Strict.Vector ShortText)
    -- ^ Each value as it is spelled, which a search for exactly that
    -- value has to write. The vector points at the texts that it was
    -- given, which the library has in any case.
  , cvCounts  :: !(Unboxed.Vector Int)
    -- ^ How many pictures (or, for the name of an event, folders)
    -- have each value.
  } deriving (Show, Eq)

instance NFData CountedValues where
  -- The fields are strict; the vectors are unboxed or strict in
  -- their elements, which are strict texts.
  rnf CountedValues{} = ()

-- | The given values of a field, each with how many pictures (or
-- folders) have it. They may be in any order, which is kept; a value
-- given twice is kept twice.
countedValues :: [(ShortText, Int)] -> CountedValues
countedValues counted =
  CountedValues
    { cvFolded  = FoldedValues (Text.unlines folded)
    , cvStarts  = Unboxed.fromList (scanl (+) 0 sizes)
    , cvSpelled = Strict.fromList (map fst counted)
    , cvCounts  = Unboxed.fromList (map snd counted)
    }
  where
    folded = map (Text.toCaseFold . TS.toText . fst) counted
    -- Each value is followed by its line break.
    sizes = map ((+ 1) . Unsafe.lengthWord8) folded

-- | The values with their case folded, for the question whether any
-- of them contains a text ('valuesContain').
valuesAsFolded :: CountedValues -> FoldedValues
valuesAsFolded = cvFolded

-- | The values as they were given, each with its count.
valuesWithCounts :: CountedValues -> [(ShortText, Int)]
valuesWithCounts values =
  zip (Strict.toList (cvSpelled values)) (Unboxed.toList (cvCounts values))

-- | The values of each text field in which a plain word is searched,
-- for a whole library. The titles and the captions are only asked
-- whether one of them contains a text; the values of the other fields
-- are also offered while a search is typed, and so are counted.
data ValueIndex = ValueIndex
  { viCountries :: !CountedValues
  , viProvinces :: !CountedValues
  , viCities    :: !CountedValues
  , viLocations :: !CountedValues
  , viPeople    :: !CountedValues
  , viKeywords  :: !CountedValues
  , viTitles    :: !FoldedValues
  , viCaptions  :: !FoldedValues
  , viCameras   :: !CountedValues
  , viLenses    :: !CountedValues
    -- ^ The names of the lenses and their specifications: a search
    -- for a lens looks in both. A text that is the name of one lens
    -- and the specification of the same or of another is one value.
  , viFolders   :: !CountedValues
    -- ^ The names of the folders, each counted with its pictures.
  , viEvents    :: !CountedValues
    -- ^ The names of the events that the folders declare, each
    -- counted with the folders that declare it.
  } deriving (Show, Eq)

instance NFData ValueIndex where
  -- The fields are strict, and so is all that they hold.
  rnf ValueIndex{} = ()

-- | The index of a library with no pictures and no folders.
instance Default ValueIndex where
  def = ValueIndex none none none none none none (foldedValues [])
          (foldedValues []) none none none none
    where none = countedValues []

-- | The values that the statistics of a field count, each with its
-- count: those that some picture has.
statisticsValues :: NameStats SymbolizedItem -> [(ShortText, Int)]
statisticsValues stats =
  [ (deSymbolizeItem' value, fromInteger count)
  | (Just value, count) <- Map.toList stats, count > 0 ]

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
        , viTitles    = uncounted gExifTitles
        , viCaptions  = uncounted gExifCaptions
        , viCameras   = values gExifCameras
        , viLenses    = countedValues (Map.toList lenses)
        }
  where values field = countedValues (statisticsValues (field exif))
        -- A lens without a name of its own is named by its
        -- specification, so a text can be in both statistics. The
        -- pictures that it then counts as a name are, for such a
        -- lens, among those that it counts as a specification: the
        -- greater count is that of the pictures that a search for
        -- the text finds.
        lenses = Map.fromListWith max
                   (statisticsValues (gExifLenses exif) ++
                    statisticsValues (gExifLensSpecs exif))
        uncounted field = foldedValues (map fst (statisticsValues (field exif)))

-- | Sets the names of the folders, each given with the number of its
-- pictures, and leaves the other fields.
indexFolderNames :: [(ShortText, Int)] -> ValueIndex -> ValueIndex
indexFolderNames names index = index { viFolders = countedValues names }

-- | Sets the names of the events that the folders declare, each given
-- with the number of folders that declare it, and leaves the other
-- fields.
indexEventNames :: [(ShortText, Int)] -> ValueIndex -> ValueIndex
indexEventNames names index = index { viEvents = countedValues names }
