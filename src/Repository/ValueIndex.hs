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
-- statistics of the library, each answer folds every value of the
-- field again ('foldText': its case, and the accents on its letters).
-- The index keeps the values of a field already folded, as one text,
-- so that an answer is one search in that text.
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
  , canBeOffered
  , valuesAsFolded
  , valuesWithCounts
  , Place (..)
  , HeldValue (..)
  , valuesHolding
  , valuesHoldingWithin
  , maxPlacesRead
  , ValueIndex (..)
  , indexStatistics
  , indexFolderNames
  , indexEventNames
  ) where

import           Control.DeepSeq           (NFData (..))
import           Data.Char                 (isAlphaNum)
import           Data.Default              (Default (..))
import           Data.Function             (on)
import           Data.List                 (insert)
import qualified Data.List.NonEmpty        as NonEmpty
import qualified Data.Map.Strict           as Map
import           Data.Ord                  (Down (..))
import           Data.Text                 (Text)
import qualified Data.Text                 as Text
import           Data.Text.Internal.Search (indices)
import           Data.Text.Short           (ShortText)
import qualified Data.Text.Short           as TS
import qualified Data.Text.Unsafe          as Unsafe
import qualified Data.Vector.Strict        as Strict
import qualified Data.Vector.Unboxed       as Unboxed

import           Exif                      (GroupExif (..), NameStats)
import           Types                     (SymbolizedItem, deSymbolizeItem')
import           Utils.TextFolding         (foldText)

-- | The values of one field: each folded as a search folds the
-- values that it compares ('foldText'), and with a line break after
-- it.
newtype FoldedValues = FoldedValues Text
  deriving (Show, Eq)

instance NFData FoldedValues where
  rnf (FoldedValues values) = rnf values

-- | The given values of a field, which may be in any order; a value
-- given twice is kept twice.
foldedValues :: [ShortText] -> FoldedValues
foldedValues =
  FoldedValues . Text.unlines . map (foldText . TS.toText)

-- | Whether any of the values contains a text, which must be folded
-- as the values are ('foldText').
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
  , cvOffered :: !(Unboxed.Vector Bool)
    -- ^ Whether each value can be offered ('canBeOffered').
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
    , cvOffered = Unboxed.fromList (map (canBeOffered . fst) counted)
    }
  where
    folded = map (foldText . TS.toText . fst) counted
    -- Each value is followed by its line break.
    sizes = map ((+ 1) . Unsafe.lengthWord8) folded

-- | Whether a value can be offered while a search is typed. The
-- empty text can't: a list would show it as a row of nothing. Neither
-- can a text with a line break: the box that a search is typed in
-- holds one line, and drops the line breaks of a text that is put
-- into it, so the search would be for another value. A search that
-- comes another way finds both, as any value.
canBeOffered :: ShortText -> Bool
canBeOffered value =
  not (TS.null value) && not (TS.any (`elem` ['\n', '\r']) value)

-- | The values as they are folded, for the question whether any of
-- them contains a text ('valuesContain').
valuesAsFolded :: CountedValues -> FoldedValues
valuesAsFolded = cvFolded

-- | The values as they were given, each with its count.
valuesWithCounts :: CountedValues -> [(ShortText, Int)]
valuesWithCounts values =
  zip (Strict.toList (cvSpelled values)) (Unboxed.toList (cvCounts values))

-- | Where a text is in a value that holds it, from the best place
-- for an offer of the value to the worst: someone who types @ro@
-- more likely means Rome than Verona.
data Place
  = AtValueStart
    -- ^ The value starts with the text.
  | AtWordStart
    -- ^ A later word of the value starts with it: the text follows
    -- something that is no letter and no digit.
  | InsideWord
    -- ^ The text follows a letter or a digit.
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | A value that holds a text.
data HeldValue = HeldValue
  { hvPlace :: !Place
    -- ^ The best of the places where the value holds the text.
  , hvCount :: !Int
  , hvValue :: !ShortText
    -- ^ The value as it is spelled.
  , hvAhead :: !Int
    -- ^ How many characters of the value, as it is folded, are ahead
    -- of the text at that place (at the first such place, if the
    -- value holds the text at several as good).
  } deriving (Show, Eq)

-- | How many places of a text 'valuesHolding' reads in the values of
-- one field. A short text is in many places of a field with many
-- values, and the answer is for someone who is still typing: it has
-- to come at once, and may then miss a better value among those that
-- were not reached.
maxPlacesRead :: Int
maxPlacesRead = 20000

-- | The best few of the values that hold a text, which must be
-- folded as the values are: at most as many as wanted, those that
-- hold the text in a better place first, among them those that more
-- pictures have, and among those the ones that were given earlier. A
-- value that holds the text in several places counts with its best
-- one.
--
-- Every value holds the empty text at its start, so for it these are
-- the values that the most pictures have. No value is given for a
-- text with a line break, which 'valuesContain' has no answer for,
-- and a value that can't be offered ('canBeOffered') is never given,
-- so that the best few are all values to offer.
--
-- The places are those that a search of the text gives, which don't
-- overlap, and only the first 'maxPlacesRead' of them are read. For
-- the empty text there are no places to read: every value of the
-- field is looked at once, however many there are.
valuesHolding :: Int -> Text -> CountedValues -> [HeldValue]
valuesHolding = valuesHoldingWithin maxPlacesRead

-- | 'valuesHolding' with a number of places to read at most, given
-- before the number of values that are wanted. The number doesn't
-- bound the answer for the empty text.
valuesHoldingWithin :: Int -> Int -> Text -> CountedValues -> [HeldValue]
valuesHoldingWithin most wanted folded values
  | Text.any (== '\n') folded = []
  | Text.null folded          =
      best [ (number, (AtValueStart, startOf number))
           | number <- [0 .. Strict.length (cvSpelled values) - 1]
           , isOffered number ]
  | otherwise                 =
      best . map bestPlace . NonEmpty.groupBy ((==) `on` fst) $
        [ (number, (placeIn number offset, offset))
        | offset <- take most (indices folded text)
        , let number = valueAt (cvStarts values) offset
        , isOffered number ]
  where
    FoldedValues text = cvFolded values
    isOffered number = cvOffered values Unboxed.! number
    startOf number = cvStarts values Unboxed.! number
    -- The places of one value follow each other; the best one, and
    -- of several as good the first.
    bestPlace found = (fst (NonEmpty.head found), minimum (fmap snd found))
    placeIn number offset
      | offset == startOf number                 = AtValueStart
      | isAlphaNum (characterBefore text offset) = InsideWord
      | otherwise                                = AtWordStart
    best = map held . foldl' (keepBest wanted) [] . map ranked
    ranked (number, (place, offset)) =
      (place, Down (cvCounts values Unboxed.! number), number, offset)
    held (place, Down count, number, offset) =
      HeldValue place count (cvSpelled values Strict.! number)
        (charactersBetween text (startOf number) offset)

-- | A value that was found, as what orders the found values: its
-- place, its count (more is first), and its number among the values
-- of its field. The last part is where the text was found in the
-- text of the folded values; the numbers differ, so it orders
-- nothing.
type Found = (Place, Down Int, Int, Int)

-- | Adds a found value to the best few so far, which are in order and
-- at most as many as wanted. Most values are no better than the last
-- of a full list, and leave it as it is.
keepBest :: Int -> [Found] -> Found -> [Found]
keepBest wanted kept found
  | isFull && all (< found) (lastOf kept) = kept
  | otherwise = let longer = take wanted (insert found kept)
                in length longer `seq` longer
  where isFull = length kept >= wanted
        lastOf = take 1 . reverse

-- | The number of the value that a place of the text of the folded
-- values is in: the last of the values that start at or before it.
-- The starts have one more entry than there are values, for where
-- the text ends.
valueAt :: Unboxed.Vector Int -> Int -> Int
valueAt starts offset = between 0 (Unboxed.length starts - 1)
  where
    -- The value is among those from the first number to before the
    -- second.
    between from upTo
      | upTo - from <= 1                  = from
      | starts Unboxed.! middle <= offset = between middle upTo
      | otherwise                         = between from middle
      where middle = (from + upTo) `div` 2

-- | The character that ends just before a place of a text, which
-- must not be the text's start. The place is counted as the text's
-- own search counts ('indices').
characterBefore :: Text -> Int -> Char
characterBefore text offset =
  case Unsafe.reverseIter text (offset - 1) of
    Unsafe.Iter character _ -> character

-- | How many characters a text has between two of its places, which
-- are counted as the text's own search counts ('indices').
charactersBetween :: Text -> Int -> Int -> Int
charactersBetween text from upTo =
  Text.length (Unsafe.takeWord8 (upTo - from) (Unsafe.dropWord8 from text))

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
