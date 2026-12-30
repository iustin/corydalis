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
{-# LANGUAGE PatternSynonyms   #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module IndexerSpec (spec) where

import           Data.Default
import qualified Data.List           as List
import qualified Data.Map            as Map
import qualified Data.Set            as Set
import qualified Data.Text           as Text
import qualified Data.Text.Short     as TS
import           Data.Time.Calendar.Month (Month, pattern YearMonth)
import           Data.Time.Calendar.WeekDate (toWeekDate)
import           Data.Time.LocalTime
import           Formatting          (fixed, int, sformat)
import qualified Types

import           Yesod.Core          (fromPathPiece, toPathPiece)

import           GHC.Stack           ()
import           Test.QuickCheck     (Arbitrary (..), Gen, checkCoverage,
                                      choose, chooseEnum, conjoin,
                                      counterexample, cover, elements, forAll,
                                      frequency, listOf, oneof, resize, sized,
                                      sublistOf, suchThat, suchThatMap,
                                      vectorOf, withMaxSuccess, (===), (==>))

import           AtomTypes
import           CanonicalSearches
import           Exif
import           Exif.EquivalentFocalLength
import           Exif.Exposure
import           Exif.MegapixelCount
import           Indexer
import           Indexer.CalendarDay
import           Repository
import           Repository.Build    (finishFolder, folderHint, hintMinPics)
import           SearchLanguage      (readSearch, writeSearch)
import           TestImport          hiding (Event (Event))
import           Utils.Parsing       (parseDecimal, parseReal)

instance Arbitrary FolderClass where
  arbitrary = chooseEnum (minBound, maxBound)

missingAtomSymbols :: [Symbol]
missingAtomSymbols =
  filter (`notElem` [ TFolder, TFileName, TStatus, TFClass, TPplCnt, TKwdCnt
                    , TRole, TEventKind ])
         [minBound .. maxBound]

-- | Values to build atoms from: each symbol reads at least one.
symbolValues :: [Text]
symbolValues = [ "x", "1", "2..3", "f/2.8", "winter", "movie", "processed", "raw"
               , "none", "birthday", "2019-06", "june-15", "portrait", "3:2"
               , "composite" ]

-- | Checks that a search is in its canonical form already: built
-- again from its terms, it is the same.
staysAsItIs :: HasCallStack => Atom -> Expectation
staysAsItIs atom = canonicalForm atom `shouldBe` atom

-- | The atom of a symbol, given by its name, for the text of a value
-- (see 'buildAtom').
namedAtom :: Text -> Text -> Maybe Atom
namedAtom name value = parseSymbol name >>= (`buildAtom` value)

withDate :: Integer -> Int -> Int -> Exif -> Exif
withDate y m d exif =
  let day = LocalTime (fromGregorian y m d) (TimeOfDay 12 0 0)
  in exif { exifCreateDate = Just (zonedExifTime (ZonedTime day utc)) }

mkImg :: Text -> ShortText -> Exif -> Image
mkImg name parent exif =
  Image { imgName = ImageName (TS.fromText name)
        , imgParent = parent
        , imgStatus = ImageStandalone
        , imgType = MediaImage
        , imgExif = exif
        , imgRawPath = Nothing
        , imgSidecarPath = Nothing
        , imgJpegPath = [simpleFile name]
        , imgMasterMov = Nothing
        , imgMovs = []
        , imgUntracked = []
        , imgRole = PlainImage
        , imgFlags = def
        }

-- | A file with its width, height and orientation set, which
-- 'imageShape' reads.
sizedFile :: Int -> Int -> Orientation -> File -> File
sizedFile width height orientation file =
  file { fileExif = (fileExif file) { exifWidth = Just width
                                    , exifHeight = Just height
                                    , exifOrientation = orientation } }

-- | A picture whose file is of a width and a height, upright.
sizedImg :: Text -> ShortText -> Int -> Int -> Image
sizedImg name parent width height =
  let img = mkImg name parent def
  in img { imgJpegPath = map (sizedFile width height OrientationTopLeft)
                             (imgJpegPath img) }

-- | The texts of the exif fields that folders search through their
-- statistics, from a small pool, so that pictures share values.
statsTexts :: [Text]
statsTexts = ["Ann", "Bob", "Zoe"]

-- | Any short text.
anyShortText :: Gen Text
anyShortText = Text.pack <$> resize 3 arbitrary

-- | An exif with the fields that folders search through their
-- statistics, with the texts, the real numbers (megapixels and camera
-- settings) and the ISO values of the generators given.
genStatsExif :: Gen Text -> Gen Double -> Gen Integer -> Gen Exif
genStatsExif genText genReal genIso = do
  let text = oneof [return Nothing, Just . mkSym <$> genText]
      texts = Set.fromList . map mkSym <$> resize 3 (listOf genText)
  country <- text
  province <- text
  city <- text
  location <- text
  title <- text
  caption <- text
  camera <- text
  lensName <- mkSym <$> genText
  lensSpec <- mkSym <$> genText
  people <- texts
  keywords <- texts
  source <- elements [ Nothing, Just FlashSourceNone, Just FlashSourceInternal
                     , Just FlashSourceExternal ]
  mode <- text
  let maybeOf gen = oneof [return Nothing, Just <$> gen]
  megapixels <- maybeOf genReal
  aperture <- maybeOf genReal
  shutterSpeed <- maybeOf genReal
  iso <- maybeOf genIso
  focalLength <- maybeOf genReal
  focalLength35 <- maybeOf genReal
  rating <- maybeOf (choose (-1, 5))
  return def { exifCountry = country, exifProvince = province, exifCity = city
             , exifLocation = location, exifTitle = title, exifCaption = caption
             , exifCamera = camera, exifPeople = people, exifKeywords = keywords
             , exifLens = def { liName = lensName, liSpec = lensSpec }
             , exifFlashInfo = FlashInfo source mode, exifMegapixels = megapixels
             , exifAperture = aperture, exifSSpeedVal = shutterSpeed
             , exifISO = iso, exifFocalLength = focalLength, exifFL35mm = focalLength35
             , exifRating = rating }

-- | A folder of zero to four pictures with exifs of a generator.
genStatsFolder :: Gen Exif -> Gen PicDir
genStatsFolder = genNamedFolder "f"

-- | A folder of a name, of zero to four pictures with exifs of a
-- generator.
genNamedFolder :: ShortText -> Gen Exif -> Gen PicDir
genNamedFolder name genExif = do
  exifs <- choose (0, 4) >>= flip vectorOf genExif
  let imgs = [ mkImg ("p" <> tshow i) name e | (i, e) <- zip [1 :: Int ..] exifs ]
  return $ finishFolder (createTestPicDir name)
    { pdImages = Map.fromList [ (imgName i, i) | i <- imgs ] }

-- | The texts in a folder's pictures that 'genStatsExif' sets.
folderTexts :: PicDir -> [Text]
folderTexts dir =
  [ deSymbolizeItem' t
  | img <- Map.elems (pdImages dir)
  , let e = imgExif img
  , t <- catMaybes [ exifCountry e, exifProvince e, exifCity e, exifLocation e
                   , exifTitle e, exifCaption e, exifCamera e
                   , fiMode (exifFlashInfo e) ]
         ++ [liName (exifLens e), liSpec (exifLens e)]
         ++ Set.toList (exifPeople e) ++ Set.toList (exifKeywords e) ]

-- | Where the values of the searched atoms come from: texts compared
-- whole, parts of texts, counts (and ratings), real numbers
-- (megapixels and camera settings) and ISO values.
data StatsValues = StatsValues
  { svWhole :: Gen Text
  , svPart  :: Gen Text
  , svCount :: Gen Int
  , svReal  :: Gen Double
  , svIso   :: Gen Integer
  }

-- | Values from the pools of the pictures, and a few others.
pooledValues :: StatsValues
pooledValues = StatsValues
  { svWhole = elements ("Nobody" : statsTexts)
  , svPart  = elements ["an", "o", "x"]
  , svCount = elements [0 .. 3]
  , svReal  = elements (20 : pooledReals)
  , svIso   = elements (200 : pooledIsos)
  }

-- | The real numbers (megapixels and camera settings) of the pictures,
-- from a small pool.
pooledReals :: [Double]
pooledReals = [2.8, 12, 24]

-- | The ISO values of the pictures, from a small pool.
pooledIsos :: [Integer]
pooledIsos = [100, 400]

-- | Any value, or one of those given, if any.
anyOr :: Arbitrary a => [a] -> Gen a
anyOr []     = arbitrary
anyOr values = oneof [arbitrary, elements values]

-- | Any values, and the texts and numbers of a folder's pictures.
anyValues :: PicDir -> StatsValues
anyValues dir = StatsValues
  { svWhole = case folderTexts dir of
                []    -> anyShortText
                texts -> oneof [anyShortText, elements texts]
  , svPart  = Text.pack <$> resize 2 arbitrary
  , svCount = choose (0, 4)
  , svReal  = anyOr $ concat [ catMaybes [ exifMegapixels e, exifAperture e
                                         , exifSSpeedVal e, exifFocalLength e, exifFL35mm e ]
                             | e <- exifs ]
  , svIso   = anyOr $ mapMaybe exifISO exifs
  }
  where exifs = map imgExif (Map.elems (pdImages dir))

-- | For each symbol that folders search through their statistics, its
-- atoms with any operator, from values of a source: a value compared
-- whole, a part of one, or none.
statsAtomGens :: StatsValues -> [(String, Gen Atom)]
statsAtomGens values =
  [ ("country", Country <$> str), ("province", Province <$> str)
  , ("city", City <$> str), ("location", Location <$> str)
  , ("title", Title <$> str), ("caption", Caption <$> str)
  , ("camera", Camera <$> str), ("lens", Lens <$> str)
  , ("person", Person <$> str)
  , ("keyword", Keyword <$> str), ("flash mode", FlashMode <$> str)
  , ("megapixels", Megapixels <$> genNumOp (genMegapixelQuery (svReal values)))
  , ("f-stop", FStop <$> genNumOp (genStep apertureStop (svReal values)))
  , ("shutter speed", ShutterSpeed <$> genNumOp (genStep shutterStop (svReal values)))
  , ("iso", Iso <$> genNumOp (genStep isoStop (svIso values)))
  , ("focal length", FocalLength <$> genNumOp (genStep equivalentFocalLength (svReal values)))
  , ("rating", Rating <$> genNumOp (svCount values))
  , ("people count", PplCnt <$> genNumOp (svCount values))
  , ("keyword count", KwdCnt <$> genNumOp (svCount values))
  , ("flash source", FlashSrc <$> elements [minBound .. maxBound]) ]
  where
    str = oneof [ OpEqual . TS.fromText <$> svWhole values
                , OpFuzzy . makeFuzzy <$> svPart values
                , return OpMissing ]

-- | The step of an exposure setting (see "Exif.Exposure"), from the
-- values of a generator that have one.
genStep :: (v -> Maybe a) -> Gen v -> Gen a
genStep step genValue = (step <$> genValue) `suchThatMap` id

-- | A megapixel count as typed in a search (see
-- "Exif.MegapixelCount"): a value of a generator, typed as a whole
-- number or with its tenth, if it is a count.
genMegapixelQuery :: Gen Double -> Gen MegapixelQuery
genMegapixelQuery genValue =
  (typed <$> genValue <*> arbitrary) `suchThatMap` (either (const Nothing) Just . parseMegapixelQuery)
  where typed v whole
          | whole = sformat int (round v :: Integer)
          | otherwise = sformat (fixed 1) v

-- | A numeric operator, with a value of a generator.
genNumOp :: (Ord a) => Gen a -> Gen (NumOp a)
genNumOp genValue = do
  v <- genValue
  w <- genValue
  elements [OpEq v, OpNe v, OpLt v, OpLe v, OpGe v, OpGt v, OpNa, numRange v w]

-- | A day from a few years, so that pictures share years, months and
-- days, and fall on the first and last days of months.
pooledDay :: Gen Day
pooledDay = fromGregorian <$> choose (2019, 2021) <*> choose (1, 12) <*> choose (1, 31)

-- | Any day, over a few centuries.
anyDay :: Gen Day
anyDay = ModifiedJulianDay <$> choose (-150000, 150000)

-- | An exif taken on a day of a generator, or with no date, at any time
-- of the day and in any time zone: the searches by date read the day
-- in the picture's own time.
genDateExif :: Gen Day -> Gen Exif
genDateExif genDay = do
  day <- genDay
  hour <- elements [0, 12, 23]
  zone <- minutesToTimeZone <$> choose (-720, 840)
  let time = zonedExifTime (ZonedTime (LocalTime day (TimeOfDay hour 0 0)) zone)
  date <- elements [Nothing, Just time]
  return def { exifCreateDate = date }

-- | The weekday of a picture, from its exif: the definitions that the
-- searches and statistics by date had when they read each picture, as
-- a reference.
picDay :: Image -> Maybe DayOp
picDay img = do
  d <- exifLocalCreateDate $ imgExif img
  let (_, _, wd) = toWeekDate $ localDay d
  intToWeekDay wd

-- | The day of the month of a picture.
picMonthDay :: Image -> Maybe DayOp
picMonthDay img = do
  d <- exifLocalCreateDate $ imgExif img
  let (_, _, md) = toGregorian $ localDay d
  return $ MonthDay md

-- | The month of a picture.
picMonth :: Image -> Maybe MonthOp
picMonth img = do
  d <- exifLocalCreateDate $ imgExif img
  let (_, m, _) = toGregorian $ localDay d
  intToMonth m

-- | The month of the year of a picture.
picMonthOfYear :: Image -> Maybe Month
picMonthOfYear img = do
  d <- exifLocalCreateDate $ imgExif img
  let (y, m, _) = toGregorian $ localDay d
  return $ YearMonth y m

-- | The day of the year of a picture, whatever the year.
picCalendarDay :: Image -> Maybe CalendarDay
picCalendarDay img =
  calendarDayOf . localDay <$> exifLocalCreateDate (imgExif img)

-- | The season of a picture.
picSeason :: Image -> Maybe SeasonOp
picSeason img = picMonth img >>= monthToSeason

-- | Whether a picture matches a search by date, from the definitions
-- above.
matchesDate :: Atom -> Image -> Bool
matchesDate (Year y) = evalNum y . imageYear
matchesDate (Season SeasonUnknown) = isNothing . picSeason
matchesDate (Season s) = (== Just s) . picSeason
matchesDate (Month MonthUnknown) = isNothing . picMonth
matchesDate (Month m) = (== Just m) . picMonth
matchesDate (Day DayUnknown) = isNothing . picMonthDay
matchesDate (Day md@(MonthDay _)) = (== Just md) . picMonthDay
matchesDate (Day Weekday) = (== Just Weekday) . fmap weekdayToEnd . picDay
matchesDate (Day Weekend) = (== Just Weekend) . fmap weekdayToEnd . picDay
matchesDate (Day d) = (== Just d) . picDay
matchesDate (Date d) = evalNum d . fmap localDay . exifLocalCreateDate . imgExif
matchesDate (EveryYear OnUnknownDay) = isNothing . picCalendarDay
matchesDate (EveryYear (OnDays days)) =
  maybe False (inSpan days) . picCalendarDay
matchesDate atom = error $ "not a search by date: " <> show atom

-- | The warnings that 'genSearchExif' gives pictures, from which
-- their problems are named (see 'imgProblems').
searchWarnings :: [ShortText]
searchWarnings = ["bad", "truncated"]

-- | An exif with the fields of 'genStatsExif' (from its pools), a date
-- of 'genDateExif' and some of 'searchWarnings'.
genSearchExif :: Gen Exif
genSearchExif = do
  exif <- genStatsExif (elements statsTexts) (elements pooledReals) (elements pooledIsos)
  dated <- genDateExif pooledDay
  warnings <- sublistOf searchWarnings
  return exif { exifCreateDate = exifCreateDate dated
              , exifWarning = Set.fromList warnings }

-- | An exif with any warnings, of any texts.
genWarningsExif :: Gen Exif
genWarningsExif = do
  warnings <- resize 4 (listOf anyShortText)
  return def { exifWarning = Set.fromList (map TS.fromText warnings) }

-- | A folder of a name, of pictures with exifs of 'genSearchExif', of
-- any type and status, of any shape or of none, with any event, and
-- with or without untracked files. The last picture of two or more
-- is sometimes a composite image of the others, which then are its
-- components (but the movies), hidden if they have only a raw file.
genSearchFolder :: ShortText -> Gen PicDir
genSearchFolder name = do
  dir <- genNamedFolder name genSearchExif
  let pictures = pdImages dir
      -- The pictures are named p1, p2 and so on ('genNamedFolder').
      others = ImageRange "p" 1 (Map.size pictures - 1) 1
      asComposite img = img { imgRole = CompositeOf others [] }
  linked <- elements $ pictures :
    [ Map.insert (imgName final) (asComposite final) pictures
    | Map.size pictures >= 2, Just (final, _) <- [Map.maxView pictures] ]
  images <- mapM withAnyKind linked
  untracked <- elements [[], [simpleFile "notes.txt"]]
  curation <- genEventCuration
  return (finishFolder dir { pdImages = images, pdUntracked = untracked })
           { pdEvent = curation }
  where withAnyKind img = do
          mediaType <- elements [MediaUnknown, MediaImage, MediaMovie]
          status <- elements [minBound .. maxBound]
          keptAs <- elements [asJpegs, asRawFile, asMovie]
          withSize <- elements
            [ id, sizedFile 600 400 OrientationTopLeft
            , sizedFile 400 600 OrientationTopLeft
            , sizedFile 500 500 OrientationTopLeft
            , sizedFile 540 500 OrientationTopLeft
            , sizedFile 1600 900 OrientationTopLeft
            , sizedFile 300 900 OrientationTopLeft
            , sizedFile 800 500 OrientationTopLeft
            , sizedFile 1000 2400 OrientationTopLeft
            , sizedFile 1000 800 OrientationTopLeft
            , sizedFile 800 600 OrientationTopLeft
            , sizedFile 600 400 OrientationRightTop ]
          let files = map withSize (imgJpegPath img)
          return (keptAs files img) { imgType = mediaType, imgStatus = status }
        -- The files of the picture as its only files of one kind:
        -- processed files, a raw file, or a movie.
        asJpegs files img = img { imgRawPath = Nothing, imgJpegPath = files }
        asRawFile files img = img { imgRawPath = listToMaybe files, imgJpegPath = [] }
        asMovie files img = img { imgRawPath = Nothing, imgJpegPath = []
                                , imgMasterMov = listToMaybe files }

-- | A search of terms of most symbols, combined in any way.
genSearchAtom :: Gen Atom
genSearchAtom = genSearchOf genSearchTerm

-- | A term of most symbols.
genSearchTerm :: Gen Atom
genSearchTerm = oneof $
  map snd (statsAtomGens pooledValues)
  ++ map snd (dateAtomGens (choose (2018, 2022)))
  ++ [ Folder . OpEqual <$> elements ["a", "b", "z"]
     , FClass <$> arbitrary
     , Type <$> elements [MediaUnknown, MediaImage, MediaMovie]
     , Event <$> oneof [ OpEqual <$> elements eventWords
                       , OpFuzzy . makeFuzzy <$> elements ["o", "x"]
                       , return OpMissing ]
     , EventKind <$> elements kindOps
     , PhysicalFocalLength <$> genNumOp (svReal pooledValues)
     , Status <$> elements [minBound .. maxBound]
     , Shape <$> elements (Nothing : map Just [minBound .. maxBound])
     , Aspect <$> elements (Nothing : map Just [minBound .. maxBound])
     , Role <$> elements [minBound .. maxBound]
     -- A problem is found by its name, which the warning alone is
     -- not: "bad" finds nothing.
     , Problem <$> oneof [ OpEqual <$> elements ["exif: bad", "exif: truncated", "bad"]
                         , OpFuzzy . makeFuzzy <$> elements ["trunc", "x"]
                         , return OpMissing ] ]

-- | A search of the terms of a generator, combined in any way.
genSearchOf :: Gen Atom -> Gen Atom
genSearchOf term = sized go
  where
    go 0 = term
    go n = let sub = go (n `div` 2)
           in frequency [ (4, term)
                        , (2, All <$> vectorOf 2 sub)
                        , (2, Any <$> vectorOf 2 sub)
                        , (2, Not <$> sub)
                        , (1, All <$> resize 3 (listOf sub))
                        , (1, Any <$> resize 3 (listOf sub))
                        , (1, return ConstTrue) ]

-- | For each symbol searched by the days of the pictures, its atoms,
-- the years from a generator.
dateAtomGens :: Gen Integer -> [(String, Gen Atom)]
dateAtomGens genYear =
  [ ("year", Year <$> genNumOp genYear)
  , ("season", Season <$> elements [minBound .. maxBound])
  , ("month", Month <$> elements [minBound .. maxBound])
  , ("day", Day <$> oneof [ elements [ Monday, Tuesday, Wednesday, Thursday
                                     , Friday, Saturday, Sunday, Weekday
                                     , Weekend, DayUnknown ]
                          , MonthDay <$> choose (0, 32) ])
  , ("date", Date <$> genNumOp genDay)
  , ("day of the year", EveryYear <$> oneof
       [ return OnUnknownDay
       , OnDays <$> (CalendarSpan <$> genCalendarDay <*> genCalendarDay) ]) ]
  where
    genCalendarDay = calendarDayOf <$> genDay
    -- A day of the years of the generator, often at an end of a year
    -- or of a month. A day that a month doesn't have is its last.
    genDay = fromGregorian <$> genYear
               <*> frequency [(1, elements [1, 12]), (2, choose (1, 12))]
               <*> frequency [(1, elements [1, 31]), (2, choose (1, 31))]

testRepo :: [PicDir] -> Repository
testRepo dirs = mkRepository $ Map.fromList [(pdName d, d) | d <- dirs]

explicitEvent :: ShortText -> [ShortText] -> Types.Event
explicitEvent name people =
  Types.Event { eventKind = Types.GenericEvent
              , eventName = name
              , eventPeople = people
              }

richExif :: Exif
richExif = withDate 2020 7 15 $ def
  { exifCountry = Just (mkSym "Spain")
  , exifProvince = Just (mkSym "Andalusia")
  , exifCity = Just (mkSym "Seville")
  , exifLocation = Just (mkSym "Alcazar")
  , exifPeople = Set.fromList [mkSym "John", mkSym "Jane"]
  , exifKeywords = Set.fromList [mkSym "travel", mkSym "castle"]
  , exifTitle = Just (mkSym "Summer trip")
  , exifCaption = Just (mkSym "A hot day")
  , exifCamera = Just (mkSym "Nikon Z6")
  , exifLens = def { liName = mkSym "Summicron", liSpec = mkSym "50mm f/2" }
  , exifAperture = Just 2.8
  , exifFocalLength = Just 50
  , exifFL35mm = Just 75
  , exifISO = Just 200
  , exifSSpeedVal = Just 0.004
  , exifRating = Just 4
  , exifFlashInfo = FlashInfo (Just FlashSourceInternal) (Just (mkSym "On"))
  , exifMegapixels = Just 24.2
  , exifWarning = Set.singleton "truncated"
  }

richImg :: Image
richImg = mkImg "rich.jpg" "spain" richExif

blankImg :: Image
blankImg = mkImg "blank.jpg" "blank" def

onePersonImg :: Image
onePersonImg = mkImg "one.jpg" "blank" $ def
  { exifPeople = Set.singleton (mkSym "Ada")
  , exifKeywords = Set.singleton (mkSym "portrait")
  , exifFlashInfo = FlashInfo (Just FlashSourceExternal) Nothing
  , exifMegapixels = Just 12
  }

noFlashImg :: Image
noFlashImg = mkImg "noflash.jpg" "blank" $ def
  { exifFlashInfo = FlashInfo (Just FlashSourceNone) Nothing
  }

spainDir :: PicDir
spainDir = (picDirWith "spain" [richImg])
  { pdYear = 2020
  , pdEvent = Tagged "c.yaml" Types.Event
      { eventKind = BirthdayEvent
      , eventName = "John"
      , eventPeople = ["John"]
      }
  }

blankDir :: PicDir
blankDir = picDirWith "blank" [blankImg, onePersonImg, noFlashImg]

-- | The words that the generated events are named after and list as
-- people: few, so that a word is often the name of one event and a
-- person of another.
eventWords :: [ShortText]
eventWords = ["Ann", "Bob", "Eve", "Rome", "Zed"]

-- | An event of any kind, with a name and any number of people (none
-- included).
genEvent :: Gen Types.Event
genEvent =
  Types.Event <$> chooseEnum (minBound, maxBound)
              <*> elements eventWords
              <*> sublistOf eventWords

-- | What a folder says about its event: nothing, that it is none, or
-- an event.
genEventCuration :: Gen EventCuration
genEventCuration =
  oneof [ pure Unreviewed
        , pure (DayToDay "c.yaml")
        , Tagged "c.yaml" <$> genEvent
        ]

-- | A folder with the given curation.
curatedDir :: EventCuration -> PicDir
curatedDir curation = (createTestPicDir "curated") { pdEvent = curation }

getawayDir :: PicDir
getawayDir = (createTestPicDir "getaway")
  { pdEvent = Tagged "c.yaml" Types.Event
      { eventKind = GetawayEvent
      , eventName = "Paris"
      , eventPeople = ["Eve"]
      }
  }

vacationDir :: PicDir
vacationDir = (createTestPicDir "vacation")
  { pdEvent = Tagged "c.yaml" Types.Event
      { eventKind = VacationEvent
      , eventName = "Japan"
      , eventPeople = ["Osamu"]
      }
  }

workDir :: PicDir
workDir = (createTestPicDir "work")
  { pdEvent = Tagged "c.yaml" Types.Event
      { eventKind = WorkTripEvent
      , eventName = "Berlin"
      , eventPeople = ["Ada"]
      }
  }

occasionDir :: PicDir
occasionDir = (createTestPicDir "occasion")
  { pdEvent = Tagged "c.yaml" (explicitEvent "Meetup" ["Bob"])
  }

populatedRepo :: Repository
populatedRepo = testRepo
  [spainDir, blankDir, getawayDir, vacationDir, workDir, occasionDir]

spec :: Spec
spec = parallel $ do
  describe "Symbol" $ do
    it "converts to PathPiece and back" $ do
      let symbols = [minBound..maxBound] :: [Symbol]
      let pathPieces = map toPathPiece symbols
      map fromPathPiece pathPieces `shouldBe` map Just symbols

    it "converts to Text and back" $ do
      let symbols = [minBound..maxBound] :: [Symbol]
      let texts = map symbolName symbols
      map parseSymbol texts `shouldBe` map Just symbols

    it "symbolName returns the correct names" $ do
      symbolName TCountry `shouldBe` "country"
      symbolName TPerson `shouldBe` "person"
      symbolName TYear `shouldBe` "year"

  describe "buildAtom" $ do
    it "takes a text as the whole value, whatever its characters" $ do
      namedAtom "country" "Spain" `shouldBe` Just (Country (OpEqual "Spain"))
      namedAtom "country" "~Spain" `shouldBe` Just (Country (OpEqual "~Spain"))
      namedAtom "country" "" `shouldBe` Just (Country (OpEqual ""))
    it "has no atom of a missing value for the symbols which always have one" $
      forM_ (filter (`notElem` missingAtomSymbols) [minBound .. maxBound]) $ \s ->
        buildMissingAtom s `shouldBe` Nothing

    it "builds, for each symbol, atoms of that symbol" $
      forM_ [minBound .. maxBound] $ \s -> do
        let parsed = [ a | v <- symbolValues, Just a <- [buildAtom s v] ]
        parsed `shouldSatisfy` (not . null)
        forM_ parsed $ \a -> atomSymbols a `shouldBe` [s]

    it "parses numeric atoms" $ do
      namedAtom "year" "2020" `shouldBe` Just (Year (OpEq 2020))
      namedAtom "year" "<2020" `shouldBe` Just (Year (OpLt 2020))
      namedAtom "year" ">=2020" `shouldBe` Just (Year (OpGe 2020))

    it "reads a date as all its days" $ do
      let day = fromGregorian
      namedAtom "date" "2019"
        `shouldBe` Just (Date (OpRange (day 2019 1 1) (day 2019 12 31)))
      namedAtom "date" "2019-06"
        `shouldBe` Just (Date (OpRange (day 2019 6 1) (day 2019 6 30)))
      namedAtom "date" "2019-06-15" `shouldBe` Just (Date (OpEq (day 2019 6 15)))

    it "reads no comparison, no range and no other spelling of a date" $
      forM_ [">2019", "=2019", "2018..2019", "2019-6", "june", ""] $ \value ->
        (value, namedAtom "date" value) `shouldBe` (value, Nothing)

    it "reads a month or a day of the year as its days in every year" $ do
      let day month = calendarDayOf . fromGregorian 2000 month
          everyYear from to = Just (EveryYear (OnDays (CalendarSpan from to)))
      namedAtom "on" "june" `shouldBe` everyYear (day 6 1) (day 6 30)
      namedAtom "on" "feb" `shouldBe` everyYear (day 2 1) (day 2 29)
      namedAtom "on" "june-15" `shouldBe` everyYear (day 6 15) (day 6 15)

    it "reads no range and no other spelling of a day of the year" $
      forM_ [ "june..august", "june-15..june-20", "06", "06-15", "6"
            , "2019-06", "today", "" ] $ \value ->
        (value, namedAtom "on" value) `shouldBe` (value, Nothing)

    it "parses f-stop atoms" $ do
      namedAtom "f-stop" "2.8" `shouldBe` Just (FStop (OpEq (apertureAt 2.8)))
      namedAtom "f-stop" ">4" `shouldBe` Just (FStop (OpGt (apertureAt 4.0)))

    it "parses season atoms" $ do
      namedAtom "season" "winter" `shouldBe` Just (Season Winter)
      namedAtom "season" "summer" `shouldBe` Just (Season Summer)

    it "parses month atoms" $ do
      namedAtom "month" "january" `shouldBe` Just (Month January)
      namedAtom "month" "12" `shouldBe` Just (Month December)

    it "parses day atoms" $ do
      namedAtom "day" "monday" `shouldBe` Just (Day Monday)
      namedAtom "day" "weekend" `shouldBe` Just (Day Weekend)
      namedAtom "day" "1st" `shouldBe` Just (Day (MonthDay 1))
      namedAtom "day" "31" `shouldBe` Just (Day (MonthDay 31))

    it "parses flash source atoms" $ do
      namedAtom "flash-source" "none" `shouldBe` Just (FlashSrc FlashNone)
      namedAtom "flash-source" "internal" `shouldBe` Just (FlashSrc FlashInternal)
      namedAtom "flash-source" "ext" `shouldBe` Just (FlashSrc FlashExternal)

    it "parses physical focal length atoms, with or without the unit" $ do
      namedAtom "physical-focal-length" "4.3" `shouldBe` Just (PhysicalFocalLength (OpEq 4.3))
      namedAtom "physical-focal-length" "4.3mm" `shouldBe` Just (PhysicalFocalLength (OpEq 4.3))
      namedAtom "physical-focal-length" "<24mm" `shouldBe` Just (PhysicalFocalLength (OpLt 24))
      namedAtom "physical-focal-length" "4mm..6mm" `shouldBe` Just (PhysicalFocalLength (OpRange 4 6))

    it "parses megapixels atoms" $ do
      namedAtom "megapixels" "24.2" `shouldBe` Just (Megapixels (OpEq (mpTyped "24.2")))
      namedAtom "megapixels" ">20" `shouldBe` Just (Megapixels (OpGt (mpTyped "20")))
      namedAtom "megapixels" ">=12MP" `shouldBe` Just (Megapixels (OpGe (mpTyped "12")))
      namedAtom "megapixels" "12MP..24.2"
        `shouldBe` Just (Megapixels (OpRange (mpTyped "12") (mpTyped "24.2")))
      namedAtom "megapixels" "twelve" `shouldBe` Nothing

  describe "symbolMissingText" $ do
    it "has the words of a list for what has no value" $ do
      symbolMissingText TCountry `shouldBe` Just "has no country information"
      symbolMissingText TKeyword `shouldBe` Just "not tagged with any keywords"
      symbolMissingText TRating `shouldBe` Just "unrated"

    it "has none for a symbol that always has a value" $
      symbolMissingText TFolder `shouldBe` Nothing

  describe "symbolSearchBy" $ do
    it "says in a few words what a search by a symbol is by" $ do
      symbolSearchBy TProvince `shouldBe` "province or state"
      symbolSearchBy TPerson `shouldBe` "who is in the picture"
      symbolSearchBy TFStop `shouldBe` "aperture"

    it "says something of every symbol, and of each something else" $ do
      let said = map symbolSearchBy [minBound .. maxBound]
      filter Text.null said `shouldBe` []
      said `shouldBe` List.nub said

    it "says it as a part of a sentence, with no full stop" $
      forM_ [minBound .. maxBound] $ \s -> do
        let said = symbolSearchBy s
        (s, said) `shouldSatisfy` (not . ("." `Text.isSuffixOf`) . snd)
        (s, said) `shouldBe` (s, Text.strip said)

  describe "atomSymbols" $ do
    it "names the symbol of each simple atom" $
      forM_ [minBound .. maxBound] $ \s -> do
        let atom = case buildMissingAtom s of
              Just a -> a
              Nothing -> case s of
                TFolder    -> Folder (OpEqual "f")
                TFileName  -> FileName (OpEqual "f")
                TStatus    -> Status ImageProcessed
                TFClass    -> FClass FolderRaw
                TPplCnt    -> PplCnt (OpEq 1)
                TKwdCnt    -> KwdCnt (OpEq 1)
                TShape     -> Shape (Just ShapePortrait)
                TAspect    -> Aspect (Just Aspect3x2)
                TRole      -> Role CompositeRole
                TEventKind -> EventKind (KindIs BirthdayEvent)
                _          -> error ("no atom for " <> show s)
        atomSymbols atom `shouldBe` [s]
    it "names the symbols of all sub-atoms" $ do
      let country = Country (OpEqual "Spain")
          problem = Problem OpMissing
          year = Year (OpEq 2020)
      atomSymbols ConstTrue `shouldBe` []
      atomSymbols (Not problem) `shouldBe` [TProblem]
      atomSymbols (All [country, Any [year, Not problem]])
        `shouldBe` [TCountry, TYear, TProblem]
      atomSymbols (Any []) `shouldBe` []

  describe "atomFindsFiles" $ do
    it "returns True for most atoms" $ do
      atomFindsFiles (Country (OpEqual "Spain")) `shouldBe` True
      atomFindsFiles (Year (OpEq 2020)) `shouldBe` True
      atomFindsFiles (Type MediaImage) `shouldBe` True
      atomFindsFiles (Type MediaUnknown) `shouldBe` False

    prop "returns False for folder class atoms" $ \fclass ->
      atomFindsFiles (FClass fclass) `shouldBe` False

    it "answers as the symbol, for the atoms of a symbol" $
      forM_ [minBound .. maxBound] $ \s -> do
        let atoms = mapMaybe (buildAtom s) symbolValues
        atoms `shouldSatisfy` (not . null)
        forM_ atoms $ \a -> (s, atomFindsFiles a) `shouldBe`
                            (s, symbolFindsFiles s)

    it "properly handles combined atoms" $ do
      atomFindsFiles (All [Country (OpEqual "Spain"), Year (OpEq 2020)]) `shouldBe` True
      atomFindsFiles (All [Country (OpEqual "Spain"), FClass FolderStandalone]) `shouldBe` False
      atomFindsFiles (Any [FClass FolderMixed, Year (OpEq 2020)]) `shouldBe` True
      atomFindsFiles (Any [FClass FolderMixed, FClass FolderEmpty]) `shouldBe` False
      atomFindsFiles (Not (Year (OpEq 2020))) `shouldBe` True
      atomFindsFiles (Not (FClass FolderMixed)) `shouldBe` False
      atomFindsFiles ConstTrue `shouldBe` True
      -- No alternative can find pictures, as there is none.
      atomFindsFiles (Any []) `shouldBe` False

  describe "atomShowsPictures" $ do
    let spain = Country (OpEqual "Spain")
        ann = Person (OpEqual "Ann")
        vacation = EventKind (KindIs VacationEvent)
        ofFolders = all symbolAsFolders . atomSymbols
    it "shows a search about the folder as a whole alone as folders" $ do
      atomShowsPictures (Year (OpEq 2015)) `shouldBe` False
      atomShowsPictures (Date (OpEq (fromGregorian 2015 6 1))) `shouldBe` False
      atomShowsPictures spain `shouldBe` False
      -- Alternatives, of which one can find pictures.
      atomShowsPictures (Any [vacation, spain]) `shouldBe` False
      atomShowsPictures (All [Year (OpEq 2015), Folder (OpFuzzy (makeFuzzy "hike"))])
        `shouldBe` False
      atomShowsPictures (Any [spain, City (OpEqual "Rome")]) `shouldBe` False
      atomShowsPictures (Not spain) `shouldBe` False

    it "shows a search with a term about the shot as pictures" $ do
      atomShowsPictures ann `shouldBe` True
      -- A day of the year: a month and a day.
      atomShowsPictures (All [Month June, Day (MonthDay 15)]) `shouldBe` True
      atomShowsPictures <$> namedAtom "on" "june-15" `shouldBe` Just True
      atomShowsPictures (All [spain, Rating (OpEq 5)]) `shouldBe` True
      atomShowsPictures (All [ann, Year (OpEq 2015)]) `shouldBe` True
      atomShowsPictures (Any [spain, Keyword (OpEqual "Spain")]) `shouldBe` True
      atomShowsPictures (All [spain, Not ann]) `shouldBe` True
      -- Wherever the term is: also next to one that can't find
      -- pictures, among alternatives of which another can.
      atomShowsPictures (Any [vacation, ann]) `shouldBe` True
      atomShowsPictures (Any [All [vacation, ann], spain]) `shouldBe` True

    it "shows the search for everything as pictures" $ do
      atomShowsPictures ConstTrue `shouldBe` True
      atomShowsPictures (All []) `shouldBe` True

    it "shows a search that can't find pictures as folders" $ do
      atomShowsPictures (All [vacation, ann]) `shouldBe` False
      atomShowsPictures (Type MediaUnknown) `shouldBe` False

    it "counts the symbols that can't find pictures as about the folder" $
      forM_ [minBound .. maxBound] $ \s ->
        (s, symbolFindsFiles s || symbolAsFolders s) `shouldBe` (s, True)

    prop "shows as pictures only what can find pictures" $
      forAll genSearchAtom $ \atom ->
        atomShowsPictures atom ==> atomFindsFiles atom

    prop "shows no search of terms about the folder as a whole as pictures" $
      forAll (genSearchOf (genSearchTerm `suchThat` ofFolders)) $ \atom ->
        not (null (atomSymbols atom)) ==> not (atomShowsPictures atom)

    prop "shows as pictures a search that finds pictures, with a term about the shot" $
      forAll genSearchAtom $ \atom ->
      forAll (genSearchTerm `suchThat` (\t -> atomFindsFiles t && not (ofFolders t))) $ \shot ->
        atomFindsFiles atom ==>
          map atomShowsPictures [All [atom, shot], All [shot, atom]]
            `shouldBe` [True, True]

  describe "foundAlternatives" $ do
    let chile = Country (OpEqual "Chile")
        peru = Country (OpEqual "Peru")
        laos = Country (OpEqual "Laos")
        year = Year . OpEq
        -- Folders of the year of their pictures, each in a country.
        repo = yearsRepo [ (2014, [(2014, "Chile")]), (2015, [(2015, "Chile")])
                         , (2017, [(2017, "Peru")]) ]
        folders r a = Map.keys (buildFolderMap a r)
        images r a = Map.keys . fst $ buildImageMap a r
        -- The folders and the pictures of a library that a search
        -- matches, each asked by itself.
        matched r a =
          ( [ pdName dir | dir <- Map.elems (repoDirs r)
                         , folderSearchFunction a dir ]
          , [ (pdName dir, imgName img)
            | dir <- Map.elems (repoDirs r), img <- Map.elems (pdImages dir)
            , imageSearchFunction a img ] )
        finds r a = matched r a /= ([], [])
        genLibrary = testRepo <$> mapM genSearchFolder ["a", "b"]
        -- A list of alternatives, of any searches.
        genList = anyAtom <$> listOf genCanonical
        withAlternatives a = case atomParts a of
          AnyOf alternatives -> Just (a, alternatives)
          _                  -> Nothing
        genCanonical = canonicalForm <$> genSearchAtom
        -- The symbols whose values are text that the statistics keep.
        textStatistics = [ TCountry, TProvince, TCity, TLocation, TPerson
                         , TKeyword, TTitle, TCaption, TCamera, TLens
                         , TFlashMode ]
        genTextTerm values = oneof (map snd (statsAtomGens values))
          `suchThat` (any (`elem` textStatistics) . atomSymbols)
        -- A list of alternatives, of terms on these fields.
        genTextList values =
          (anyAtom <$> listOf (genTextTerm values))
            `suchThatMap` withAlternatives
        -- The fields that the library's index of values has.
        indexedFields = [ Country, Province, City, Location, Person
                        , Keyword, Title, Caption, Camera, Lens, Folder
                        , Event ]
        -- A list of alternatives, of terms that ask one of these
        -- fields to contain a text of a generator.
        genContainsList genText =
          (anyAtom <$> listOf (elements indexedFields <*>
                               (OpFuzzy . makeFuzzy <$> genText)))
            `suchThatMap` withAlternatives
        -- A folder whose name, event and pictures' values are texts
        -- of a generator.
        genFolderOf genText = do
          name <- TS.fromText <$> genText
          dir <- genNamedFolder name
                   (genStatsExif genText arbitrary arbitrary)
          curation <- oneof
            [ genEventCuration
            , Tagged "c.yaml" . (`explicitEvent` []) . TS.fromText
                <$> genText ]
          return dir { pdEvent = curation }
        -- A short text of two letters and a line break, so that such
        -- texts often contain each other, line breaks included.
        genOfFew = Text.pack <$> resize 3 (listOf (elements "ab\n"))
        -- The names of folders, the names of their events and the
        -- texts of their pictures.
        libraryTexts dirs =
          concat [ TS.toText (pdName dir)
                   : maybe [] (pure . TS.toText . eventName)
                       (taggedEvent (pdEvent dir))
                   ++ folderTexts dir
                 | dir <- dirs ]
        -- A part of one of the given texts, in the same case or in
        -- another, or any short text.
        genPartOf texts = oneof $
          anyShortText :
          [ do text <- elements texts
               part <- elements (Text.inits text) >>= elements . Text.tails
               recase <- elements [id, Text.toUpper, Text.toLower]
               return (recase part)
          | not (null texts) ]
        leavesFound library (atom, alternatives) =
          foundAlternatives library atom ===
            case filter (finds library) alternatives of
              []      -> atom
              finding -> anyAtom finding
    it "drops the alternatives that find nothing" $ do
      foundAlternatives repo (Any [chile, laos, peru])
        `shouldBe` Any [chile, peru]
      foundAlternatives repo (Any [year 2014, year 2016, year 2030])
        `shouldBe` year 2014
    it "keeps all the alternatives when none finds anything" $
      foundAlternatives repo (Any [laos, year 2030])
        `shouldBe` Any [laos, year 2030]
    it "asks each alternative on its own, whatever the other terms are" $
      -- Peru is not found in 2014, but it is found.
      foundAlternatives repo (All [year 2014, Any [peru, laos]])
        `shouldBe` All [year 2014, peru]
    it "looks into the terms that must all match, and into a negation" $ do
      foundAlternatives repo
        (All [Not (Any [laos, chile]), Any [year 2017, laos]])
        `shouldBe` All [Not chile, year 2017]
      foundAlternatives repo
        (Not (All [chile, Any [laos, year 2014]]))
        `shouldBe` Not (All [chile, year 2014])
    it "leaves a list of alternatives inside an alternative as it is" $ do
      foundAlternatives repo
        (Any [All [chile, Any [year 2014, year 2016]], laos])
        `shouldBe` All [chile, Any [year 2014, year 2016]]
      foundAlternatives repo
        (Any [Not (Any [laos, year 2030]), All [laos, peru]])
        `shouldBe` Not (Any [laos, year 2030])
    it "keeps an alternative that finds folders alone" $ do
      let hike = Event (OpEqual "hike")
          walk = Event (OpEqual "walk")
          events = testRepo
            [eventDir "d" (2021, 5, 1) Types.GenericEvent "hike"]
      folders events hike `shouldBe` ["d"]
      images events hike `shouldBe` []
      foundAlternatives events (Any [walk, hike, chile]) `shouldBe` hike
    it "keeps an alternative that finds pictures alone" $ do
      -- No folder is without Chile, but a picture is.
      let mixed = yearsRepo [(2014, [(2014, "Chile"), (2014, "Peru")])]
      folders mixed (Not chile) `shouldBe` []
      images mixed (Not chile) `shouldSatisfy` (not . null)
      foundAlternatives mixed (Any [Not chile, laos]) `shouldBe` Not chile
    it "asks the library's statistics about a text field, and the folders about a year" $ do
      -- With the statistics of another library, which has Laos alone,
      -- in 2020.
      let elsewhere = yearsRepo [(2020, [(2020, "Laos")])]
          mismatched = setRepoExif (repoExif elsewhere) repo
      foundAlternatives mismatched (Any [chile, laos, peru]) `shouldBe` laos
      foundAlternatives mismatched (Any [chile, year 2014, year 2020])
        `shouldBe` year 2014
    it "asks the library's statistics about each text field that they keep" $ do
      -- With the statistics of another library, of one picture that
      -- has a value of its own in each of these fields.
      let rich = testRepo [yearsDir "rich" 2020 [richExif]]
          mismatched = setRepoExif (repoExif rich) repo
          fields =
            [ (Country, ["Spain"]), (Province, ["Andalusia"])
            , (City, ["Seville"]), (Location, ["Alcazar"])
            , (Person, ["Jane"]), (Keyword, ["castle"])
            , (Title, ["Summer trip"]), (Caption, ["A hot day"])
            , (Camera, ["Nikon Z6"]), (Lens, ["Summicron", "50mm f/2"])
            , (FlashMode, ["On"]) ]
          -- Also the country of the folders, which is not found.
          values = "Chile" : concatMap snd fields
      forM_ fields $ \(field, own) ->
        foundAlternatives mismatched (Any (map (field . OpEqual) values))
          `shouldBe` anyAtom (map (field . OpEqual) own)
    it "asks the folders about a file name, a problem and a status" $ do
      let rich = testRepo [yearsDir "rich" 2020 [richExif]]
          named = FileName . OpFuzzy . makeFuzzy
          problem = Problem . OpFuzzy . makeFuzzy
      foundAlternatives rich (Any [named "1.jpg", named "nine", laos])
        `shouldBe` named "1.jpg"
      foundAlternatives rich (Any [problem "truncated", problem "blurry", laos])
        `shouldBe` problem "truncated"
      foundAlternatives rich
        (Any [Status ImageStandalone, Status ImageOrphaned, laos])
        `shouldBe` Status ImageStandalone
    prop "leaves of the terms on the text fields of the statistics those that find something, or all" $
      forAll genLibrary $ \library ->
      forAll (genTextList pooledValues) (leavesFound library)
    prop "does the same for any values of these fields" $
      let genAnyExif = genStatsExif anyShortText arbitrary arbitrary
      in forAll (mapM (`genNamedFolder` genAnyExif) ["a", "b"]) $ \dirs ->
         forAll (elements dirs >>= genTextList . anyValues)
           (leavesFound (testRepo dirs))
    it "asks the library's own values whether a field contains a text" $ do
      -- With the statistics of another library, and so with the
      -- index of their values: of one picture that has a value of its
      -- own in each of these fields. Each text is a part of one of
      -- them, in any case.
      let rich = testRepo [yearsDir "rich" 2020 [richExif]]
          mismatched = setRepoExif (repoExif rich) repo
          containing = OpFuzzy . makeFuzzy
          fields =
            [ (Country, ["PAI"]), (Province, ["dalus"])
            , (City, ["SEVILLE"]), (Location, ["zar"])
            , (Person, ["jan"]), (Keyword, ["CAST"])
            , (Title, ["mer t"]), (Caption, ["HOT"])
            , (Camera, ["z6"]), (Lens, ["cron", "MM F/"]) ]
          -- Also a part of the country of the folders, which is not
          -- found.
          parts = "hil" : concatMap snd fields
      forM_ fields $ \(field, own) ->
        foundAlternatives mismatched (Any (map (field . containing) parts))
          `shouldBe` anyAtom (map (field . containing) own)
    it "finds a part of the name of a folder and of an event, in any case" $ do
      let named = Folder . OpFuzzy . makeFuzzy
          event = Event . OpFuzzy . makeFuzzy
          library = testRepo [spainDir, blankDir]
      foundAlternatives library
        (Any [named "PAI", named "joh", named "lan", laos])
        `shouldBe` Any [named "PAI", named "lan"]
      foundAlternatives library (Any [event "JOH", event "pai", laos])
        `shouldBe` event "JOH"
    it "finds a text with a line break in a value that has it, and not across two values" $ do
      let caption = Caption . OpFuzzy . makeFuzzy
          named = Folder . OpFuzzy . makeFuzzy
          event = Event . OpFuzzy . makeFuzzy
          lines2 = def { exifCaption = Just (mkSym "At dusk\nby the sea") }
          -- A folder and an event with a line break in their names,
          -- and two more folders, of which one has an event.
          tomAndJerry = Tagged "c.yaml" (explicitEvent "Tom\nJerry" [])
          broken = (yearsDir "up\ndown" 2020 [lines2])
                     { pdEvent = tomAndJerry }
          library = testRepo [ broken, yearsDir "b" 2020 [richExif]
                             , spainDir ]
      -- The other caption is "A hot day": the second and the third
      -- text are found in no caption, but from the end of one to the
      -- start of the other, in either order.
      foundAlternatives library
        (Any [ caption "DUSK\nby", caption "sea\na hot"
             , caption "day\nat dusk", caption "sea" ])
        `shouldBe` Any [caption "DUSK\nby", caption "sea"]
      -- The other folders are "2020-01-01 b" and "spain".
      foundAlternatives library
        (Any [named "UP\ndo", named "down\n2020", named "b\n2020", laos])
        `shouldBe` named "UP\ndo"
      foundAlternatives library
        (Any [named "down\nspain", named "b\nspain", laos])
        `shouldBe` Any [named "down\nspain", named "b\nspain", laos]
      -- The other event is "John".
      foundAlternatives library
        (Any [event "TOM\nj", event "jerry\njohn", event "john\ntom", laos])
        `shouldBe` event "TOM\nj"
    prop "leaves, of terms that ask a field to contain a text, those that find something, or all" $
      forAll genLibrary $ \library ->
      forAll (genContainsList
                (elements ["an", "o", "x", "A", "RO", "b", "", "b\n", "n\n"]))
        (leavesFound library)
    prop "does the same for any folders, events and values, and parts of them" $
      forAll (listOf (genFolderOf anyShortText)) $ \dirs ->
      forAll (genContainsList (genPartOf (libraryTexts dirs)))
        (leavesFound (testRepo dirs))
    prop "does the same for texts with line breaks that often contain each other" $
      forAll (listOf (genFolderOf genOfFew)) $ \dirs ->
      forAll (genContainsList genOfFew) (leavesFound (testRepo dirs))
    it "keeps a search without alternatives, whatever it finds" $
      forM_ [ConstTrue, laos, Not laos, All [laos, year 2030], Any []] $
        \atom -> foundAlternatives repo atom `shouldBe` atom
    it "doesn't look at the library for a search without alternatives" $
      forM_ [ConstTrue, laos, All [laos, Not chile], Any []] $ \atom ->
        foundAlternatives (error "the library was read") atom
          `shouldBe` atom
    prop "matches the same pictures and folders as the search" $
      forAll genLibrary $ \library ->
      forAll genCanonical $ \atom ->
        matched library (foundAlternatives library atom)
          === matched library atom
    prop "leaves of a list the alternatives that find something, or all" $
      forAll genLibrary $ \library ->
      forAll (genList `suchThatMap` withAlternatives) $
        \(atom, alternatives) ->
          foundAlternatives library atom ===
            case filter (finds library) alternatives of
              []      -> atom
              finding -> anyAtom finding
    prop "does the same to a list under a negation and among other terms" $
      forAll genLibrary $ \library ->
      forAll (genList `suchThatMap` withAlternatives) $ \(list, _) ->
      forAll genSearchTerm $ \term ->
        let left = foundAlternatives library list
        in conjoin
             [ foundAlternatives library (allAtom [term, notAtom list])
                 === allAtom [term, notAtom left]
             , foundAlternatives library (notAtom (allAtom [term, list]))
                 === notAtom (allAtom [term, left]) ]
    prop "drops alternatives from searches of countries and years" $
      -- With few values, so that some are found and some are not.
      forAll genPicturesDirs $ \dirs ->
      forAll (canonicalForm <$> genRest 3) $ \atom ->
        let library = picturesRepo dirs
            left = foundAlternatives library atom
        in conjoin [ matched library left === matched library atom
                   , matched library (withoutUnfound library atom)
                       === matched library atom
                   , (folders library left, images library left)
                       === (folders library atom, images library atom)
                   , counterexample "not canonical" (isCanonical left) ]
    prop "gives a search in the canonical form" $
      forAll genLibrary $ \library ->
      forAll genCanonical $ \atom ->
        foundAlternatives library atom `shouldSatisfy` isCanonical

    describe "withoutUnfound" $ do
      it "drops the alternatives that find nothing" $
        withoutUnfound repo (Any [chile, laos, peru])
          `shouldBe` Any [chile, peru]
      it "leaves no alternative when none finds anything" $ do
        withoutUnfound repo (Any [laos, year 2030]) `shouldBe` Any []
        withoutUnfound repo (All [year 2014, Any [laos, year 2030]])
          `shouldBe` All [year 2014, Any []]
        withoutUnfound repo (Not (Any [laos, year 2030]))
          `shouldBe` Not (Any [])
      prop "leaves of a list the alternatives that find something" $
        forAll genLibrary $ \library ->
        forAll (genList `suchThatMap` withAlternatives) $
          \(atom, alternatives) ->
            withoutUnfound library atom ===
              anyAtom (filter (finds library) alternatives)
      it "doesn't work out a term that nothing gets to" $ do
        -- Nothing is in Laos or of 2030, and Peru and Chile are in no
        -- folder together.
        let unasked = Any [chile, error "a term was worked out"]
            unreached = [ All [Any [laos, year 2030], unasked]
                        , All [peru, chile, unasked] ]
        forM_ unreached $ \atom -> do
          folders repo atom `shouldBe` []
          images repo atom `shouldBe` []
          map pdName (foldersFoundByDay atom repo) `shouldBe` []
        -- A folder of Chile gets to it.
        evaluate (folders repo (All [chile, unasked]))
          `shouldThrow` anyErrorCall
      prop "matches the same pictures and folders as the search" $
        forAll genLibrary $ \library ->
        forAll (oneof [genCanonical, genList]) $ \atom ->
          matched library (withoutUnfound library atom)
            === matched library atom
      it "is what the searches for pictures and for folders run" $ do
        -- With the statistics of another library, which has Laos
        -- alone: Chile, which the folders have, is then left out.
        let elsewhere = yearsRepo [(2020, [(2020, "Laos")])]
            mismatched = setRepoExif (repoExif elsewhere) repo
            either2014 = Any [chile, year 2014]
        folders repo (Any [chile, laos])
          `shouldBe` ["2014-01-01 d1", "2015-01-01 d2"]
        folders mismatched (Any [chile, laos]) `shouldBe` []
        folders mismatched either2014 `shouldBe` ["2014-01-01 d1"]
        map pdName (foldersFoundByDay either2014 mismatched)
          `shouldBe` ["2014-01-01 d1"]
        images mismatched (Any [chile, laos]) `shouldBe` []
        length (images mismatched either2014) `shouldBe` 1
        -- Within a folder too: of its two pictures of Chile, the one
        -- of 2014.
        let twoYears = yearsRepo [(2014, [(2014, "Chile"), (2015, "Chile")])]
        length (images twoYears either2014) `shouldBe` 2
        length (images (setRepoExif (repoExif elsewhere) twoYears) either2014)
          `shouldBe` 1
      prop "finds the folders that match the search as it was asked, in both orders" $
        forAll genLibrary $ \library ->
        forAll genSearchAtom $ \atom ->
          let asked = fst (matched library atom)
          in conjoin
               [ folders library atom === asked
               , sort (map pdName (foldersFoundByDay atom library)) === asked ]


  describe "pictureDay and the parts of a day" $ do
    let testDate = LocalTime
                    { localDay = fromGregorian 2020 7 15
                    , localTimeOfDay = TimeOfDay 12 0 0
                    }
        testExifTime = zonedExifTime $ ZonedTime testDate utc
    let testExif = def { exifCreateDate = Just testExifTime }
    let testImage = Image
                      { imgName = ImageName "test.jpg"
                      , imgParent = "test"
                      , imgStatus = ImageStandalone
                      , imgType = MediaImage
                      , imgExif = testExif
                      , imgRawPath = Nothing
                      , imgSidecarPath = Nothing
                      , imgJpegPath = [simpleFile "test.jpg"]
                      , imgMasterMov = Nothing
                      , imgMovs = []
                      , imgUntracked = []
                      , imgRole = PlainImage
                      , imgFlags = def
                      }

    it "takes a picture's day from its local creation date" $ do
      pictureDay testImage `shouldBe` Just (fromGregorian 2020 7 15)
      pictureDay testImage { imgExif = def } `shouldBe` Nothing
      -- Late in the evening west of Greenwich: the next day in UTC.
      let evening = zonedExifTime $ ZonedTime
                      (LocalTime (fromGregorian 2020 7 15) (TimeOfDay 23 30 0))
                      (hoursToTimeZone (-10))
      pictureDay testImage { imgExif = def { exifCreateDate = Just evening } }
        `shouldBe` Just (fromGregorian 2020 7 15)

    it "extracts the year, the month and the day of the month" $ do
      dayYear (fromGregorian 2020 7 15) `shouldBe` 2020
      dayMonth (fromGregorian 2020 7 15) `shouldBe` Just July
      dayMonth (fromGregorian 2021 1 31) `shouldBe` Just January
      dayOfMonth (fromGregorian 2020 7 15) `shouldBe` MonthDay 15
      dayOfMonth (fromGregorian 2020 2 29) `shouldBe` MonthDay 29

    it "extracts the weekday" $ do
      dayWeekday (fromGregorian 2020 7 15) `shouldBe` Just Wednesday
      dayWeekday (fromGregorian 2020 7 19) `shouldBe` Just Sunday
      dayWeekday (fromGregorian 2020 7 20) `shouldBe` Just Monday

    it "extracts the season" $ do
      daySeason (fromGregorian 2020 7 15) `shouldBe` Just Summer
      daySeason (fromGregorian 2020 12 1) `shouldBe` Just Winter
      daySeason (fromGregorian 2021 2 28) `shouldBe` Just Winter
      daySeason (fromGregorian 2021 3 1) `shouldBe` Just Spring

  describe "ShowText instances" $ do
    it "shows media type correctly" $ do
      showMedia MediaImage `shouldBe` "image"
      showMedia MediaMovie `shouldBe` "movie"

  describe "numParser" $ do
    it "parses decimal numbers" $ do
      numParser parseDecimal "123" `shouldBe` Just (OpEq 123 :: NumOp Int)
      numParser parseDecimal "<123" `shouldBe` Just (OpLt 123 :: NumOp Int)
      numParser parseDecimal ">=123" `shouldBe` Just (OpGe 123 :: NumOp Int)

    it "parses real numbers" $ do
      numParser parseReal "2.8" `shouldBe` Just (OpEq 2.8)
      numParser parseReal "<2.8" `shouldBe` Just (OpLt 2.8)
      numParser parseReal ">=2.8" `shouldBe` Just (OpGe 2.8)

  describe "numParser with shutter speeds" $ do
    it "parses fraction format" $ do
      numParser parseShutterStop "1/250s" `shouldBe` Just (OpEq (shutterAt 0.004))
      numParser parseShutterStop "1/1000" `shouldBe` Just (OpEq (shutterAt 0.001))

    it "parses decimal format" $ do
      numParser parseShutterStop "0.5s" `shouldBe` Just (OpEq (shutterAt 0.5))
      numParser parseShutterStop "2s" `shouldBe` Just (OpEq (shutterAt 2.0))

    it "parses with operators" $ do
      numParser parseShutterStop ">1/250s" `shouldBe` Just (OpGt (shutterAt 0.004))
      numParser parseShutterStop "<=2s" `shouldBe` Just (OpLe (shutterAt 2.0))

  describe "buildAtom, for the other symbols" $ do
    it "parses every remaining atom kind" $ do
      namedAtom "province" "Andalusia" `shouldBe` Just (Province (OpEqual "Andalusia"))
      namedAtom "city" "Seville" `shouldBe` Just (City (OpEqual "Seville"))
      namedAtom "location" "Alcazar" `shouldBe` Just (Location (OpEqual "Alcazar"))
      namedAtom "person" "John" `shouldBe` Just (Person (OpEqual "John"))
      namedAtom "keyword" "travel" `shouldBe` Just (Keyword (OpEqual "travel"))
      namedAtom "title" "Summer" `shouldBe` Just (Title (OpEqual "Summer"))
      namedAtom "caption" "A day" `shouldBe` Just (Caption (OpEqual "A day"))
      namedAtom "camera" "Nikon" `shouldBe` Just (Camera (OpEqual "Nikon"))
      namedAtom "lens" "Summicron" `shouldBe` Just (Lens (OpEqual "Summicron"))
      namedAtom "shutter-speed" "1/250s" `shouldBe` Just (ShutterSpeed (OpEq (shutterAt 0.004)))
      namedAtom "iso" "200" `shouldBe` Just (Iso (OpEq (isoAt 200)))
      namedAtom "focal-length" "50" `shouldBe` Just (FocalLength (OpEq (focalAt 50)))
      namedAtom "focal-length" "50mm" `shouldBe` Just (FocalLength (OpEq (focalAt 50)))
      namedAtom "focal-length" "49.6" `shouldBe` Just (FocalLength (OpEq (focalAt 50)))
      namedAtom "problem" "exif: truncated" `shouldBe` Just (Problem (OpEqual "exif: truncated"))
      namedAtom "type" "image" `shouldBe` Just (Type MediaImage)
      namedAtom "type" "movie" `shouldBe` Just (Type MediaMovie)
      namedAtom "type" "unknown" `shouldBe` Just (Type MediaUnknown)
      namedAtom "folder" "spain" `shouldBe` Just (Folder (OpEqual "spain"))
      namedAtom "filename" "rich.jpg" `shouldBe` Just (FileName (OpEqual "rich.jpg"))
      namedAtom "status" "standalone" `shouldBe` Just (Status ImageStandalone)
      namedAtom "status" "orphaned" `shouldBe` Just (Status ImageOrphaned)
      namedAtom "status" "unprocessed" `shouldBe` Just (Status ImageUnprocessed)
      namedAtom "status" "processed" `shouldBe` Just (Status ImageProcessed)
      namedAtom "shape" "portrait" `shouldBe` Just (Shape (Just ShapePortrait))
      namedAtom "shape" "landscape" `shouldBe` Just (Shape (Just ShapeLandscape))
      namedAtom "shape" "square" `shouldBe` Just (Shape (Just ShapeSquare))
      namedAtom "shape" "round" `shouldBe` Nothing
      forM_ [minBound .. maxBound] $ \aspect ->
        namedAtom "aspect" (showImageAspect aspect) `shouldBe` Just (Aspect (Just aspect))
      -- With the shorter side first, it is the same ratio.
      forM_ [ ("4:5", Aspect5x4), ("3:4", Aspect4x3), ("2:3", Aspect3x2)
            , ("9:16", Aspect16x9) ] $ \(turned, aspect) ->
        namedAtom "aspect" turned `shouldBe` Just (Aspect (Just aspect))
      namedAtom "aspect" "3:1" `shouldBe` Nothing
      namedAtom "aspect" "1.5" `shouldBe` Nothing
      namedAtom "role" "plain" `shouldBe` Just (Role PlainRole)
      namedAtom "role" "composite" `shouldBe` Just (Role CompositeRole)
      namedAtom "role" "component" `shouldBe` Just (Role ComponentRole)
      -- Hidden is no role.
      namedAtom "role" "hidden" `shouldBe` Nothing
      namedAtom "folder-class" "empty" `shouldBe` Just (FClass FolderEmpty)
      namedAtom "folder-class" "mixed" `shouldBe` Just (FClass FolderMixed)
      namedAtom "rating" "4" `shouldBe` Just (Rating (OpEq 4))
      namedAtom "people-count" "2" `shouldBe` Just (PplCnt (OpEq 2))
      namedAtom "keyword-count" "2" `shouldBe` Just (KwdCnt (OpEq 2))
      namedAtom "flash-mode" "On" `shouldBe` Just (FlashMode (OpEqual "On"))
      namedAtom "event" "John" `shouldBe` Just (Event (OpEqual "John"))
      namedAtom "kind" "birthday" `shouldBe` Just (EventKind (KindIs BirthdayEvent))
      namedAtom "kind" "occasion" `shouldBe` Just (EventKind (KindIs GenericEvent))
      namedAtom "kind" "trip" `shouldBe` Just (EventKind (KindIn TripCategory))
      namedAtom "flash-source" "any" `shouldBe` Just (FlashSrc FlashAny)
      namedAtom "flash-source" "int" `shouldBe` Just (FlashSrc FlashInternal)

    it "has an atom of a missing value for every symbol that can lack one" $
      forM_ missingAtomSymbols $ \s ->
        (atomSymbols <$> buildMissingAtom s) `shouldBe` Just [s]

    it "rejects unknown symbols and invalid values" $ do
      namedAtom "year" "nope" `shouldBe` Nothing
      namedAtom "type" "photo" `shouldBe` Nothing
      parseSymbol "nonesuch" `shouldBe` Nothing
      fromPathPiece "nonesuch" `shouldBe` (Nothing :: Maybe Symbol)

    it "doesn't read the former atoms of the kinds of events" $
      forM_ [ "generic-event", "birthday", "getaway", "grand-vacation"
            , "vacation", "work-trip" ] $ \name ->
        parseSymbol name `shouldBe` Nothing
    it "reads a kind from its keyword" $ do
      namedAtom "kind" "work-trip" `shouldBe` Just (EventKind (KindIs WorkTripEvent))
      forM_ [minBound .. maxBound] $ \kind ->
        namedAtom "kind" (eventKindKeyword kind) `shouldBe` Just (EventKind (KindIs kind))
    it "reads a kind that kept its name as it was spelled before" $
      namedAtom "kind" "worktrip" `shouldBe` Just (EventKind (KindIs WorkTripEvent))
    it "reads a category from its keyword, as the category" $ do
      -- A category stays one value: it is not read as its kinds.
      namedAtom "kind" "trip" `shouldBe` Just (EventKind (KindIn TripCategory))
      namedAtom "kind" "yearly" `shouldBe` Just (EventKind (KindIn YearlyCategory))
    it "reads each value of the kind atom from its keyword" $
      forM_ kindOps $ \op ->
        namedAtom "kind" (kindOpKeyword op) `shouldBe` Just (EventKind op)
    prop "reads a kind or a category however its keyword is spelled" $
      forAll (elements kindOps) $ \op ->
        forAll (genKeywordSpelling (kindOpKeyword op)) $ \spelling ->
          namedAtom "kind" spelling `shouldBe` Just (EventKind op)
    it "reads no kind from another word, from a keyword of before, nor from the keyword of a folder without an event" $
      forM_ [ "trips", "year", "noevent", "", "generic", "grand-vacation", "grandvacation"
            , dayToDayKeyword ] $ \word ->
        namedAtom "kind" word `shouldBe` Nothing
    it "reads the atom of the kinds as kind, and not by its former name" $ do
      symbolName TEventKind `shouldBe` "kind"
      parseSymbol "kind" `shouldBe` Just TEventKind
      parseSymbol "event-kind" `shouldBe` Nothing

    it "parses all numeric prefixes" $ do
      numParser parseDecimal "=5" `shouldBe` Just (OpEq 5 :: NumOp Int)
      numParser parseDecimal "/=5" `shouldBe` Just (OpNe 5 :: NumOp Int)
      numParser parseDecimal "!=5" `shouldBe` Just (OpNe 5 :: NumOp Int)
      numParser parseDecimal "≠5" `shouldBe` Just (OpNe 5 :: NumOp Int)
      numParser parseDecimal "<5" `shouldBe` Just (OpLt 5 :: NumOp Int)
      numParser parseDecimal "<=5" `shouldBe` Just (OpLe 5 :: NumOp Int)
      numParser parseDecimal "≤5" `shouldBe` Just (OpLe 5 :: NumOp Int)
      numParser parseDecimal ">=5" `shouldBe` Just (OpGe 5 :: NumOp Int)
      numParser parseDecimal "≥5" `shouldBe` Just (OpGe 5 :: NumOp Int)
      numParser parseDecimal ">5" `shouldBe` Just (OpGt 5 :: NumOp Int)
      numParser parseDecimal "/5" `shouldBe` (Nothing :: Maybe (NumOp Int))
      numParser parseDecimal "abc" `shouldBe` (Nothing :: Maybe (NumOp Int))
      numParser parseReal "≠2.5" `shouldBe` Just (OpNe 2.5)
      numParser parseReal "≤2.5" `shouldBe` Just (OpLe 2.5)
      numParser parseReal "≥2.5" `shouldBe` Just (OpGe 2.5)
      numParser parseShutterStop "/=1/250s" `shouldBe` Just (OpNe (shutterAt 0.004))
      numParser parseShutterStop "!=2s" `shouldBe` Just (OpNe (shutterAt 2.0))
      numParser parseShutterStop "≠1s" `shouldBe` Just (OpNe (shutterAt 1.0))
      numParser parseShutterStop "≥1s" `shouldBe` Just (OpGe (shutterAt 1.0))
      numParser parseShutterStop "≤1/2s" `shouldBe` Just (OpLe (shutterAt 0.5))

    it "parses a range of values, in either order" $ do
      numParser parseDecimal "2..5" `shouldBe` Just (OpRange 2 5 :: NumOp Int)
      numParser parseDecimal "5..2" `shouldBe` Just (OpRange 2 5 :: NumOp Int)
      numParser parseDecimal "3..3" `shouldBe` Just (OpEq 3 :: NumOp Int)
      numParser parseReal "2.8..4" `shouldBe` Just (OpRange 2.8 4)
      numParser parseReal "2..2.8" `shouldBe` Just (OpRange 2 2.8)
      numParser parseShutterStop "1/250..1/500s" `shouldBe` Just (OpRange (shutterAt 0.002) (shutterAt 0.004))
      namedAtom "year" "2010..2015" `shouldBe` Just (Year (OpRange 2010 2015))

    it "refuses a range with a missing end, or with an operator" $ do
      numParser parseDecimal "2.." `shouldBe` (Nothing :: Maybe (NumOp Int))
      numParser parseDecimal "..5" `shouldBe` (Nothing :: Maybe (NumOp Int))
      numParser parseDecimal "<2..5" `shouldBe` (Nothing :: Maybe (NumOp Int))
      numParser parseDecimal "=2..5" `shouldBe` (Nothing :: Maybe (NumOp Int))
      numParser parseDecimal "2..5..7" `shouldBe` (Nothing :: Maybe (NumOp Int))

    it "finds the values of a range, both ends included" $ do
      let range = OpRange 2 5 :: NumOp Int
      map (evalNum range . Just) [1 .. 6] `shouldBe`
        [False, True, True, True, True, False]
      evalNum range Nothing `shouldBe` False

  describe "the canonical form of a search" $ do
    let spain = Country (OpEqual "Spain")
        john = Person (OpEqual "John")
        year = Year (OpEq 2020)
        movies = Type MediaMovie
        -- A few terms that the generated pictures can match.
        fewTerms = [ Person (OpEqual "Ann"), Country (OpEqual "Bob")
                   , Year (OpEq 2020), Type MediaImage ]

    it "is told from the other forms by the tests' own check" $ do
      forM_ [ spain, ConstTrue, Any [], Not spain
            , All [spain, year], Any [spain, year]
            , All [spain, Any [year, john]], Any [spain, All [year, john]]
            , Not (All [spain, year]), Any [spain, ConstTrue]
            , All [spain, Any []] ]
        (`shouldSatisfy` isCanonical)
      forM_ [ All [], All [spain], Any [spain]
            , All [spain, All [year, john]], Any [spain, Any [year, john]]
            , All [spain, ConstTrue], Any [spain, Any []]
            , All [spain, year, spain], Any [spain, year, spain]
            , Not (Not spain), Any [spain, Not (All [year])] ]
        (`shouldNotSatisfy` isCanonical)

    it "merges a list into the list of its kind that it is in, in its place" $ do
      canonicalForm (All [spain, All [year, john]])
        `shouldBe` All [spain, year, john]
      canonicalForm (Any [Any [spain, year], john])
        `shouldBe` Any [spain, year, john]
      canonicalForm (All [All [spain, All [year]], All [john, movies]])
        `shouldBe` All [spain, year, john, movies]
      -- Whichever comes first, the list or the term next to it.
      allAtom [spain, allAtom [year, john]] `shouldBe` All [spain, year, john]
      allAtom [allAtom [year, john], spain] `shouldBe` All [year, john, spain]
      -- And a list that a negation of its negation leaves.
      canonicalForm (All [spain, Not (Not (All [year, john]))])
        `shouldBe` All [spain, year, john]

    it "keeps a list in a list of the other kind, or under a not" $
      mapM_ staysAsItIs
        [ All [spain, Any [year, john]]
        , Any [spain, All [year, john]]
        , All [spain, Not (All [year, john])]
        , Any [spain, Not (Any [year, john])] ]

    it "counts a repeated term once, also one that a merged list repeats" $ do
      canonicalForm (All [spain, year, spain]) `shouldBe` All [spain, year]
      canonicalForm (All [spain, All [year, spain]])
        `shouldBe` All [spain, year]
      canonicalForm (Any [spain, Any [spain, spain]]) `shouldBe` spain
      -- At its first place.
      canonicalForm (Any [spain, Any [year, spain], john])
        `shouldBe` Any [spain, year, john]

    it "leaves out a term that changes nothing" $ do
      -- Everything, among terms that must all match.
      canonicalForm (All [spain, ConstTrue, year]) `shouldBe` All [spain, year]
      canonicalForm (All [ConstTrue, All []]) `shouldBe` ConstTrue
      -- Nothing, among alternatives.
      canonicalForm (Any [spain, Any [], year]) `shouldBe` Any [spain, year]
      -- But not the other way round, where they decide the result.
      mapM_ staysAsItIs [Any [spain, ConstTrue], All [spain, Any []]]

    -- Searches of the terms of most symbols, which seldom have a
    -- term twice, and of a few terms, which often do.
    forM_ [ ("any search", genSearchAtom)
          , ("a search that repeats its terms", genSearchOf (elements fewTerms)) ] $
      \(searches, genAtom) -> do
        prop ("is canonical for " <> searches <> ", and stays as it is when built again") $
          forAll genAtom $ \atom -> do
            let canonical = canonicalForm atom
            canonical `shouldSatisfy` isCanonical
            staysAsItIs canonical

        prop ("finds what " <> searches <> " finds as it is written") $
          forAll (mapM genSearchFolder ["a", "b"]) $ \dirs ->
          forAll genAtom $ \atom ->
            let repo = testRepo dirs
                found a = ( Map.keys (buildFolderMap a repo)
                          , Map.keys . fst $ buildImageMap a repo )
            in found (canonicalForm atom) `shouldBe` found atom

  describe "atom metadata" $ do
    it "marks the fields of technical details as technical, and no other" $
      filter symbolIsTechnical [minBound .. maxBound]
        `shouldBe` [TFlashSrc, TFlashMode, TShape, TAspect, TRole]

    it "has names, descriptions and file-finding, folder-showing and order flags for every symbol" $ do
      let symbols = [minBound .. maxBound] :: [Symbol]
      symbolNames `shouldBe` map (\t -> (t, symbolName t)) symbols
      map atomTypeDescriptions symbols `shouldSatisfy` (not . any Text.null)
      filter (not . symbolFindsFiles) symbols `shouldBe`
        [ TFClass, TEvent, TEventKind ]
      filter symbolAsFolders symbols `shouldBe`
        [ TCountry, TProvince, TCity, TLocation, TYear, TDate, TFolder, TFClass
        , TEvent, TEventKind ]
      filter symbolOrdered symbols `shouldBe`
        [ TYear, TSeason, TMonth, TDay, TDate, TEveryYear, TFStop
        , TShutterSpeed, TIso, TFocalLength, TPhysicalFocalLength, TRating
        , TPplCnt, TKwdCnt, TFlashSrc, TMegapixels, TAspect, TRole
        , TEventKind ]
      filter symbolNamedOnly symbols `shouldBe`
        [ TEveryYear, TFStop, TShutterSpeed, TIso, TFocalLength
        , TPhysicalFocalLength
        , TProblem, TType, TFileName, TStatus, TFClass, TRating, TPplCnt, TKwdCnt
        , TFlashSrc, TFlashMode, TMegapixels, TShape, TAspect, TRole ]

    it "reports atomFindsFiles for events and combinators" $ do
      atomFindsFiles (Event (OpEqual "x")) `shouldBe` False
      atomFindsFiles (EventKind (KindIs BirthdayEvent)) `shouldBe` False
      atomFindsFiles (EventKind (KindIn YearlyCategory)) `shouldBe` False
      atomFindsFiles (Not (FClass FolderEmpty)) `shouldBe` False
      atomFindsFiles (All [FClass FolderEmpty, Country (OpEqual "Spain")]) `shouldBe` False
      atomFindsFiles (Any [FClass FolderEmpty, Country (OpEqual "Spain")]) `shouldBe` True
      atomFindsFiles ConstTrue `shouldBe` True

  describe "showMedia" $ do
    it "shows unknown media" $
      showMedia MediaUnknown `shouldBe` "unknown"

  describe "imageSearchFunction" $ do
    it "finds the pictures of a status, and no movie or entry of unknown type" $ do
      let entry n t = (mkImg n "s" def) { imgType = t, imgStatus = ImageProcessed }
          picture = entry "pic.jpg" MediaImage
          others = [entry "mov.mp4" MediaMovie, entry "doc.txt" MediaUnknown]
          processed = Status ImageProcessed
      map (imageSearchFunction processed) (picture : others) `shouldBe` [True, False, False]
      folderSearchFunction processed (picDirWith "s" others) `shouldBe` False
    it "finds an exposure setting by its marking, whatever exact value the file gives" $ do
      -- The exact values of the APEX tags for 1/250 s, f/2.8 and ISO
      -- 6400 (which is exact).
      let img = mkImg "apex.jpg" "apex" def { exifSSpeedVal = Just (1 / 256)
                                            , exifAperture = Just (sqrt 8)
                                            , exifISO = Just 6400 }
          repo = testRepo [picDirWith "apex" [img]]
          found name v = Map.size . fst . flip buildImageMap repo <$> namedAtom name v
      map (uncurry found)
        [ ("shutter-speed", "1/250"), ("shutter-speed", "1/500..1/250")
        , ("shutter-speed", "1/320"), ("f-stop", "2.8"), ("f-stop", "f/2.8")
        , ("f-stop", "3.2"), ("iso", "6400"), ("iso", "5000") ]
        `shouldBe` map Just [1, 1, 0, 1, 1, 0, 1, 0]
    it "finds a megapixel count typed as a whole number by every count that rounds to it" $ do
      let img n mp = mkImg n "mp" def { exifMegapixels = Just mp }
          repo = testRepo [picDirWith "mp"
                   [ img "a" 23.4, img "b" 23.5, img "c" 24.2, img "d" 24.44, img "e" 24.5
                   , img "y" 22.44, img "z" 22.5, mkImg "n" "mp" def ]]
          found v = map (TS.toString . unImageName . imgName) . Map.elems . fst . flip buildImageMap repo
                      <$> namedAtom "megapixels" v
      map found [ "24", "24.2", "24.0", "!=24", "<24", "<=24", ">=24", ">24", "23..24", "24..23"
                , "24.2..24.5", "24MP", "24..24.2" ]
        `shouldBe` map Just
        [ ["b", "c", "d"], ["c"], [], ["a", "e", "y", "z"], ["a", "y", "z"]
        , ["a", "b", "c", "d", "y", "z"], ["b", "c", "d", "e"], ["e"]
        , ["a", "b", "c", "d", "z"], ["a", "b", "c", "d", "z"], ["c", "d", "e"], ["b", "c", "d"]
        , ["b", "c", "d"] ]
    it "finds a focal length by its 35 mm equivalent, and the physical one by its own name" $ do
      let img n fl fl35 = mkImg n "fl" def { exifFocalLength = Just fl, exifFL35mm = fl35 }
          repo = testRepo [picDirWith "fl"
                   [img "a" 4.25 (Just 26), img "b" 50 (Just 75.4), img "c" 35 Nothing]]
          found name v = map (TS.toString . unImageName . imgName) . Map.elems . fst . flip buildImageMap repo
                           <$> namedAtom name v
      map (found "focal-length") ["26", "4", "24..35", "75mm", ">=26"]
        `shouldBe` map Just [["a"], [], ["a"], ["b"], ["a", "b"]]
      map (found "physical-focal-length") ["50", "4.25"] `shouldBe` map Just [["b"], ["a"]]
      fmap (map (TS.toString . unImageName . imgName) . Map.elems . fst . flip buildImageMap repo)
        (buildMissingAtom TFocalLength) `shouldBe` Just ["c"]
    it "finds the pictures and folders of a physical focal length by reading the pictures" $ do
      let img n fl = mkImg n "phone" def { exifFocalLength = fl }
          dir = picDirWith "phone" [img "a" (Just 4.25), img "b" (Just 6.86), img "c" Nothing]
          repo = testRepo [dir]
          found v = map (TS.toString . unImageName . imgName) . Map.elems . fst . flip buildImageMap repo
                      <$> namedAtom "physical-focal-length" v
      map found ["4.25", "<5", ">=4.25", "4..7", "8"]
        `shouldBe` map Just [["a"], ["a"], ["a", "b"], ["a", "b"], []]
      buildMissingAtom TPhysicalFocalLength `shouldBe` Just (PhysicalFocalLength OpNa)
      fmap (`folderSearchFunction` dir) (namedAtom "physical-focal-length" "6.86")
        `shouldBe` Just True
      fmap (`folderSearchFunction` dir) (namedAtom "physical-focal-length" "7")
        `shouldBe` Just False
      getAtoms TPhysicalFocalLength repo `shouldBe`
        [ (Nothing, Nothing, "", 1), (Just "4.25", Just "4.25mm", "", 1)
        , (Just "6.86", Just "6.86mm", "", 1) ]
    it "finds a text in a value whatever the accents on the letters of \
       \either, and a whole value as it is spelled" $ do
      let tokyo = mkImg "t.jpg" "japan" $
            def { exifCity = Just (mkSym "Tōkyō") }
          inCity = City . OpFuzzy . makeFuzzy
      forM_ ["tokyo", "TOKYO", "Tōkyō", "tokyō", "ŌKY"] $ \typed -> do
        imageSearchFunction (inCity typed) tokyo `shouldBe` True
        folderSearchFunction (inCity typed) (picDirWith "japan" [tokyo])
          `shouldBe` True
      imageSearchFunction (inCity "tokio") tokyo `shouldBe` False
      -- A text with accents finds a value without them.
      imageSearchFunction (inCity "sévillè") richImg `shouldBe` True
      imageSearchFunction (City (OpEqual "Tōkyō")) tokyo `shouldBe` True
      imageSearchFunction (City (OpEqual "Tokyo")) tokyo `shouldBe` False
    it "matches populated image metadata" $ do
      imageSearchFunction (Country (OpEqual "Spain")) richImg `shouldBe` True
      imageSearchFunction (Country (OpFuzzy (makeFuzzy "spa"))) richImg `shouldBe` True
      imageSearchFunction (Country OpMissing) richImg `shouldBe` False
      imageSearchFunction (Province (OpEqual "Andalusia")) richImg `shouldBe` True
      imageSearchFunction (City (OpEqual "Seville")) richImg `shouldBe` True
      imageSearchFunction (Location (OpEqual "Alcazar")) richImg `shouldBe` True
      imageSearchFunction (Person (OpEqual "John")) richImg `shouldBe` True
      imageSearchFunction (Person (OpFuzzy (makeFuzzy "jan"))) richImg `shouldBe` True
      imageSearchFunction (Person OpMissing) richImg `shouldBe` False
      imageSearchFunction (Keyword (OpEqual "travel")) richImg `shouldBe` True
      imageSearchFunction (Keyword OpMissing) richImg `shouldBe` False
      imageSearchFunction (Title (OpEqual "Summer trip")) richImg `shouldBe` True
      imageSearchFunction (Caption (OpFuzzy (makeFuzzy "hot"))) richImg `shouldBe` True
      imageSearchFunction (Year (OpEq 2020)) richImg `shouldBe` True
      imageSearchFunction (Year (OpNe 2019)) richImg `shouldBe` True
      imageSearchFunction (Year (OpLt 2021)) richImg `shouldBe` True
      imageSearchFunction (Year (OpLe 2020)) richImg `shouldBe` True
      imageSearchFunction (Year (OpGe 2020)) richImg `shouldBe` True
      imageSearchFunction (Year (OpGt 2019)) richImg `shouldBe` True
      imageSearchFunction (Year OpNa) richImg `shouldBe` False
      imageSearchFunction (Season Summer) richImg `shouldBe` True
      imageSearchFunction (Season SeasonUnknown) richImg `shouldBe` False
      imageSearchFunction (Month July) richImg `shouldBe` True
      imageSearchFunction (Month MonthUnknown) richImg `shouldBe` False
      imageSearchFunction (Day Wednesday) richImg `shouldBe` True
      imageSearchFunction (Day Weekday) richImg `shouldBe` True
      imageSearchFunction (Day Weekend) richImg `shouldBe` False
      imageSearchFunction (Day (MonthDay 15)) richImg `shouldBe` True
      imageSearchFunction (Day DayUnknown) richImg `shouldBe` False
      imageSearchFunction (Camera (OpEqual "Nikon Z6")) richImg `shouldBe` True
      imageSearchFunction (Lens (OpEqual "Summicron")) richImg `shouldBe` True
      imageSearchFunction (Lens (OpEqual "50mm f/2")) richImg `shouldBe` True
      imageSearchFunction (FStop (OpEq (apertureAt 2.8))) richImg `shouldBe` True
      imageSearchFunction (ShutterSpeed (OpEq (shutterAt 0.004))) richImg `shouldBe` True
      imageSearchFunction (Iso (OpEq (isoAt 200))) richImg `shouldBe` True
      imageSearchFunction (FocalLength (OpEq (focalAt 75))) richImg `shouldBe` True
      imageSearchFunction (Problem (OpEqual "exif: truncated")) richImg `shouldBe` True
      imageSearchFunction (Type MediaImage) richImg `shouldBe` True
      imageSearchFunction (Folder (OpEqual "spain")) richImg `shouldBe` True
      imageSearchFunction (FileName (OpEqual "rich.jpg")) richImg `shouldBe` True
      imageSearchFunction (Status ImageStandalone) richImg `shouldBe` True
      imageSearchFunction (FClass FolderStandalone) richImg `shouldBe` False
      imageSearchFunction (Rating (OpEq 4)) richImg `shouldBe` True
      imageSearchFunction (PplCnt (OpEq 2)) richImg `shouldBe` True
      imageSearchFunction (KwdCnt (OpEq 2)) richImg `shouldBe` True
      imageSearchFunction (FlashSrc FlashInternal) richImg `shouldBe` True
      imageSearchFunction (FlashSrc FlashAny) richImg `shouldBe` True
      imageSearchFunction (FlashMode (OpEqual "On")) richImg `shouldBe` True
      imageSearchFunction (Megapixels (OpEq (mpTyped "24.2"))) richImg `shouldBe` True
      imageSearchFunction (Event (OpEqual "John")) richImg `shouldBe` False
      imageSearchFunction (EventKind (KindIs BirthdayEvent)) richImg `shouldBe` False
      imageSearchFunction (All [Country (OpEqual "Spain"), Year (OpEq 2020)]) richImg `shouldBe` True
      imageSearchFunction (Any [City (OpEqual "Madrid"), City (OpEqual "Seville")]) richImg `shouldBe` True
      imageSearchFunction (Not (Type MediaMovie)) richImg `shouldBe` True
      imageSearchFunction (All [Year (OpEq 2020), Country (OpEqual "France")]) richImg `shouldBe` False
      imageSearchFunction (Any [City (OpEqual "Madrid"), Country (OpEqual "France")]) richImg `shouldBe` False
      imageSearchFunction ConstTrue richImg `shouldBe` True

    it "matches missing metadata on a blank image" $ do
      imageSearchFunction (Country OpMissing) blankImg `shouldBe` True
      imageSearchFunction (Person OpMissing) blankImg `shouldBe` True
      imageSearchFunction (Keyword OpMissing) blankImg `shouldBe` True
      imageSearchFunction (Year OpNa) blankImg `shouldBe` True
      imageSearchFunction (Year (OpLt 2020)) blankImg `shouldBe` False
      imageSearchFunction (Season SeasonUnknown) blankImg `shouldBe` True
      imageSearchFunction (Month MonthUnknown) blankImg `shouldBe` True
      imageSearchFunction (Day DayUnknown) blankImg `shouldBe` True
      imageSearchFunction (FlashSrc FlashUnknown) blankImg `shouldBe` True
      imageSearchFunction (Megapixels OpNa) blankImg `shouldBe` True
      imageSearchFunction (Rating OpNa) blankImg `shouldBe` True
      imageSearchFunction (PplCnt (OpEq 0)) blankImg `shouldBe` True
      imageSearchFunction (Any []) blankImg `shouldBe` False
      imageSearchFunction (All []) blankImg `shouldBe` True

    it "matches flash source variants" $ do
      imageSearchFunction (FlashSrc FlashNone) noFlashImg `shouldBe` True
      imageSearchFunction (FlashSrc FlashAny) noFlashImg `shouldBe` False
      imageSearchFunction (FlashSrc FlashExternal) onePersonImg `shouldBe` True
      imageSearchFunction (FlashSrc FlashInternal) onePersonImg `shouldBe` False
      imageSearchFunction (FlashSrc FlashAny) onePersonImg `shouldBe` True
      imageSearchFunction (FlashSrc FlashUnknown) noFlashImg `shouldBe` False

    it "finds a picture by its aspect ratio, whichever side is the longer" $ do
      let wide = sizedImg "w.jpg" "f" 600 400
          tall = sizedImg "t.jpg" "f" 400 600
          ratiosOf img =
            filter (\a -> imageSearchFunction (Aspect (Just a)) img) [minBound .. maxBound]
      ratiosOf wide `shouldBe` [Aspect3x2]
      ratiosOf tall `shouldBe` [Aspect3x2]
      ratiosOf (sizedImg "s.jpg" "f" 540 500) `shouldBe` [Aspect1x1]
      ratiosOf (sizedImg "p.jpg" "f" 300 900) `shouldBe` [AspectUltraWide]
      ratiosOf (sizedImg "c.jpg" "f" 1000 2400) `shouldBe` [AspectWide]
      -- 16:10 is no value of its own: the nearest ratio has it.
      ratiosOf (sizedImg "o.jpg" "f" 800 500) `shouldBe` [Aspect3x2]
      -- The size of its file isn't known: it has no aspect ratio, and
      -- that is what finds it.
      ratiosOf blankImg `shouldBe` []
      imageSearchFunction (Aspect Nothing) blankImg `shouldBe` True
      imageSearchFunction (Aspect Nothing) wide `shouldBe` False
      imageSearchFunction (Not (Aspect Nothing)) wide `shouldBe` True
      imageSearchFunction (Not (Aspect (Just Aspect3x2))) wide `shouldBe` False
      imageSearchFunction (Not (Aspect (Just Aspect3x2))) blankImg `shouldBe` True

    it "finds a picture by the shape that it is shown in" $ do
      let wide = sizedImg "w.jpg" "f" 600 400
          tall = sizedImg "t.jpg" "f" 400 600
          sameSides = sizedImg "s.jpg" "f" 500 500
          nearlySame = sizedImg "n.jpg" "f" 540 500
          turned = wide { imgJpegPath = map (sizedFile 600 400 OrientationRightTop)
                                            (imgJpegPath wide) }
          shapesOf img =
            filter (\s -> imageSearchFunction (Shape (Just s)) img) [minBound .. maxBound]
      shapesOf wide `shouldBe` [ShapeLandscape]
      shapesOf tall `shouldBe` [ShapePortrait]
      shapesOf sameSides `shouldBe` [ShapeSquare]
      shapesOf nearlySame `shouldBe` [ShapeSquare]
      shapesOf turned `shouldBe` [ShapePortrait]
      -- The size of its file isn't known: it has no shape, and that is
      -- what finds it.
      shapesOf blankImg `shouldBe` []
      imageSearchFunction (Shape Nothing) blankImg `shouldBe` True
      imageSearchFunction (Shape Nothing) wide `shouldBe` False
      imageSearchFunction (Not (Shape Nothing)) wide `shouldBe` True
      imageSearchFunction (Not (Shape (Just ShapePortrait))) wide `shouldBe` True
      imageSearchFunction (Not (Shape (Just ShapePortrait))) blankImg `shouldBe` True

    it "classifies weekend dates" $ do
      let sat = mkImg "sat.jpg" "w" (withDate 2020 7 18 def)
          sun = mkImg "sun.jpg" "w" (withDate 2020 7 19 def)
          winter = mkImg "win.jpg" "w" (withDate 2020 12 15 def)
      imageSearchFunction (Day Saturday) sat `shouldBe` True
      imageSearchFunction (Day Weekend) sat `shouldBe` True
      imageSearchFunction (Day Weekend) sun `shouldBe` True
      imageSearchFunction (Day Weekday) sat `shouldBe` False
      imageSearchFunction (Season Winter) winter `shouldBe` True

  describe "folderSearchFunction" $ do
    forM_ (map fst (statsAtomGens pooledValues)) $ \name -> do
      let atomOf values = fromMaybe (error name) (lookup name (statsAtomGens values))
          findsAsPictures dir atom =
            folderSearchFunction atom dir `shouldBe`
              any (imageSearchFunction atom) (pdImages dir)
      it ("finds a folder by its " <> name <> " statistics exactly when one of its pictures matches") $
        withMaxSuccess 500 $
        forAll (genStatsFolder (genStatsExif (elements statsTexts) (elements pooledReals) (elements pooledIsos))) $ \dir ->
        forAll (atomOf pooledValues) (findsAsPictures dir)
      it ("finds a folder by its " <> name <> " statistics as its pictures, for any values") $
        forAll (genStatsFolder (genStatsExif anyShortText arbitrary arbitrary)) $ \dir ->
        forAll (atomOf (anyValues dir)) (findsAsPictures dir)
    prop "finds a folder by problem as its pictures, for any warnings" $
      forAll (genNamedFolder "a" genWarningsExif) $ \dir ->
      -- The folder's own problems, and any texts.
      let names = [ p | img <- Map.elems (pdImages dir), p <- Set.toList (imgProblems img) ]
          value = oneof (fmap TS.fromText anyShortText : map return names)
      in forAll (oneof [ Problem . OpEqual <$> value
                       , Problem . OpFuzzy . makeFuzzy . TS.toText <$> value
                       , return (Problem OpMissing) ]) $ \atom ->
           folderSearchFunction atom dir `shouldBe` any (imageSearchFunction atom) (pdImages dir)
    prop "finds a folder by type, status, shape, aspect ratio, role or problem exactly when one of its pictures matches" $
      withMaxSuccess 500 $
      forAll (genSearchFolder "a") $ \dir ->
      forAll (genSearchTerm `suchThat`
                (any (`elem` [TType, TStatus, TShape, TAspect, TRole, TProblem])
                 . atomSymbols)) $ \atom ->
        -- A folder is also of unknown type for its untracked files.
        folderSearchFunction atom dir `shouldBe`
          (atom == Type MediaUnknown && not (null (pdUntracked dir)))
          || any (imageSearchFunction atom) (pdImages dir)
    forM_ (map fst (dateAtomGens (return 2020))) $ \name -> do
      let atomOf years = fromMaybe (error name) (lookup name (dateAtomGens years))
          -- A folder is also of its own date, and of the year of it.
          findsAsPictures dir atom =
            folderSearchFunction atom dir `shouldBe`
              (case atom of
                 Year y -> evalNum y (Just (pdYear dir))
                 Date d -> evalNum d (Just (pdDate dir))
                 _      -> False)
              || any (imageSearchFunction atom) (pdImages dir)
          -- A folder whose name holds a day of a year, which is its
          -- own year when none of its pictures has a date.
          withYear genYear = do
            year <- genYear
            genNamedFolder (TS.fromText (tshow (year :: Integer) <> "-01-01 f"))
                           (genDateExif pooledDay)
      it ("finds a picture by the " <> name <> " of its exif date") $
        withMaxSuccess 500 $
        forAll (genDateExif pooledDay) $ \exif ->
        forAll (atomOf (choose (2018, 2022))) $ \atom ->
          let img = mkImg "p" "f" exif
          in imageSearchFunction atom img `shouldBe` matchesDate atom img
      it ("finds a folder by the " <> name <> " of its days exactly when one of its pictures matches") $
        withMaxSuccess 500 $
        forAll (withYear (choose (2018, 2022))) $ \dir ->
        forAll (atomOf (choose (2018, 2022))) (findsAsPictures dir)
      it ("finds a folder by the " <> name <> " of its days as its pictures, for any days") $
        forAll (genStatsFolder (genDateExif anyDay)) $ \dir ->
        forAll (atomOf (choose (1400, 2300))) (findsAsPictures dir)
    prop "finds a folder by year as its own year and its pictures' years do" $
      -- Every test by year, of the years around those of the pictures.
      forAll genYearsFolder $ \dir ->
        let ops = OpNa : [ op y | y <- [2018 .. 2022]
                                , op <- [OpEq, OpNe, OpLt, OpLe, OpGe, OpGt] ]
                    ++ [ OpRange lo hi | lo <- [2018 .. 2022], hi <- [lo .. 2022] ]
            byPictures op = evalNum op (Just (pdYear dir)) ||
                            any (imageSearchFunction (Year op)) (pdImages dir)
        in [ (op, folderSearchFunction (Year op) dir) | op <- ops ]
             `shouldBe` [ (op, byPictures op) | op <- ops ]
    prop "finds by the days of years what the search by those years finds" $
      -- Every test by year, of the years around those of the pictures,
      -- with the test by date for the days of the same years.
      forAll genYearsFolder $ \dir ->
        let jan y = fromGregorian y 1 1
            dec y = fromGregorian y 12 31
            years = [2018 .. 2022]
            tests = (Year OpNa, Date OpNa) : concat
              [ [ (Year (OpEq y), Date (OpRange (jan y) (dec y)))
                , (Year (OpNe y), Any [Date (OpLt (jan y)), Date (OpGt (dec y))])
                , (Year (OpLt y), Date (OpLt (jan y)))
                , (Year (OpLe y), Date (OpLe (dec y)))
                , (Year (OpGe y), Date (OpGe (jan y)))
                , (Year (OpGt y), Date (OpGt (dec y))) ]
              | y <- years ]
              ++ [ (Year (OpRange lo hi), Date (OpRange (jan lo) (dec hi)))
                 | lo <- years, hi <- years, lo < hi ]
            found atom = ( folderSearchFunction atom dir
                         , map (imageSearchFunction atom) (Map.elems (pdImages dir)) )
        in [ (byYear, found byDate) | (byYear, byDate) <- tests ]
             `shouldBe` [ (byYear, found byYear) | (byYear, _) <- tests ]
    it "finds a folder by the days of its pictures, and not by those between them" $ do
      let day = fromGregorian
          dir = yearsDir "span" 2000 [withDate 2019 6 1 def, withDate 2019 8 20 def]
          finds op = folderSearchFunction (Date op) dir
      finds (OpEq (day 2019 6 1)) `shouldBe` True
      finds (OpEq (day 2019 8 20)) `shouldBe` True
      finds (OpEq (day 2019 7 1)) `shouldBe` False
      finds (OpRange (day 2019 8 1) (day 2019 8 31)) `shouldBe` True
      finds (OpRange (day 2019 6 2) (day 2019 8 19)) `shouldBe` False
      finds (OpLt (day 2019 6 1)) `shouldBe` False
      finds (OpLe (day 2019 6 1)) `shouldBe` True
      finds (OpGt (day 2019 8 20)) `shouldBe` False
      finds (OpGe (day 2019 8 20)) `shouldBe` True
      finds (OpNe (day 2019 6 1)) `shouldBe` True
      finds OpNa `shouldBe` False
      -- The day in its name is not its date: its pictures have one.
      finds (OpEq (day 2000 1 1)) `shouldBe` False
    it "finds a folder without dated pictures by its own date, and its pictures by none" $ do
      let day = fromGregorian
          dir = yearsDir "undated" 2000 [def]
          own = Date (OpRange (day 2000 1 1) (day 2000 12 31))
      pdDate dir `shouldBe` day 2000 1 1
      folderSearchFunction own dir `shouldBe` True
      folderSearchFunction (Date (OpEq (day 2000 1 1))) dir `shouldBe` True
      folderSearchFunction (Date (OpEq (day 2000 1 2))) dir `shouldBe` False
      folderSearchFunction (Date OpNa) dir `shouldBe` True
      map (imageSearchFunction own) (Map.elems (pdImages dir)) `shouldBe` [False]
      -- Its own date doesn't count as a picture without one.
      folderSearchFunction (Date OpNa) (yearsDir "none" 2000 []) `shouldBe` False
    it "finds the pictures of a year between a folder's first and last" $ do
      let full = yearsDir "full" 2000 [ withDate y 6 1 def | y <- [2019, 2020, 2021] ]
          gap = yearsDir "gap" 2000 [ withDate y 6 1 def | y <- [2019, 2021] ]
          found = Map.elems . fst $ buildImageMap (Year (OpEq 2020)) (testRepo [full, gap])
          year = fmap (dayYear . localDay) . exifLocalCreateDate . imgExif
      map (\img -> (imgParent img, year img)) found `shouldBe` [(pdName full, Just 2020)]
    it "doesn't find a folder by a day its statistics count zero times" $ do
      -- Its years span 2019 to 2021, so that the year 2020 is
      -- looked for among its days.
      let dir = (createTestPicDir "z")
                  { pdYear = 2019
                  , pdEndYear = 2021
                  , pdExif = def { gExifDays = Map.fromList
                                     [ (Just (fromGregorian 2020 7 18), 0)
                                     , (Nothing, 0) ] } }
      folderSearchFunction (Year (OpEq 2020)) dir `shouldBe` False
      folderSearchFunction (Year OpNa) dir `shouldBe` False
      folderSearchFunction (Date (OpEq (fromGregorian 2020 7 18))) dir `shouldBe` False
      folderSearchFunction (Date OpNa) dir `shouldBe` False
      folderSearchFunction (Season Summer) dir `shouldBe` False
      folderSearchFunction (Month MonthUnknown) dir `shouldBe` False
      folderSearchFunction (Day Saturday) dir `shouldBe` False
    it "finds a folder by its first and last years, and by its days for years between them" $ do
      let dir years = yearsDir "span" 2000 [ withDate y 6 1 def | y <- years ]
          gap = dir [2019, 2021]
          finds op = folderSearchFunction (Year op)
      -- Its first and last years.
      finds (OpEq 2019) gap `shouldBe` True
      finds (OpEq 2021) gap `shouldBe` True
      -- A year between them, which its days have or not.
      finds (OpEq 2020) gap `shouldBe` False
      finds (OpEq 2020) (dir [2021, 2020, 2019]) `shouldBe` True
      -- Years outside them.
      finds (OpEq 2018) gap `shouldBe` False
      finds (OpEq 2022) gap `shouldBe` False
      -- The other tests, by the first or the last year.
      finds (OpLt 2020) gap `shouldBe` True
      finds (OpLt 2019) gap `shouldBe` False
      finds (OpLe 2019) gap `shouldBe` True
      finds (OpGt 2020) gap `shouldBe` True
      finds (OpGt 2021) gap `shouldBe` False
      finds (OpGe 2021) gap `shouldBe` True
      finds (OpNe 2019) gap `shouldBe` True
      finds (OpNe 2021) gap `shouldBe` True
      finds (OpNe 2019) (dir [2019, 2019]) `shouldBe` False
      -- Ranges, by the first or the last year, or by the days for a
      -- range between them.
      finds (OpRange 2017 2019) gap `shouldBe` True
      finds (OpRange 2021 2023) gap `shouldBe` True
      finds (OpRange 2017 2018) gap `shouldBe` False
      finds (OpRange 2020 2020) gap `shouldBe` False
      finds (OpRange 2020 2020) (dir [2021, 2020, 2019]) `shouldBe` True
      -- Pictures without a date, by its days.
      finds OpNa gap `shouldBe` False
      finds OpNa (yearsDir "undated" 2000 [def, withDate 2019 6 1 def]) `shouldBe` True
    it "doesn't find a folder by a value its statistics count zero times" $ do
      let dir = (createTestPicDir "z")
                  { pdExif = def { gExifPeople = Map.singleton (Just (mkSym "Ann")) 0
                                 , gExifFlashSrc = Map.singleton (Just FlashSourceInternal) 0 } }
      folderSearchFunction (Person (OpEqual "Ann")) dir `shouldBe` False
      folderSearchFunction (Person (OpFuzzy (makeFuzzy "an"))) dir `shouldBe` False
      folderSearchFunction (FlashSrc FlashInternal) dir `shouldBe` False
    it "finds a folder by the megapixel counts of its pictures, typed whole or with a tenth" $
      -- The folder holds one picture of 24.2 MP.
      map (fmap (`folderSearchFunction` spainDir) . namedAtom "megapixels")
        [ "24", "24.0", "!=24", "!=12", "<24", "<=24", ">=24.3", ">24", "23..24"
        , "24.3..30" ]
        `shouldBe` map Just
        [ True, False, False, True, False, True, False, False, True, False ]
    it "matches folder metadata and nested images" $ do
      folderSearchFunction (Country (OpEqual "Spain")) spainDir `shouldBe` True
      folderSearchFunction (Country (OpFuzzy (makeFuzzy "spa"))) spainDir `shouldBe` True
      folderSearchFunction (Country OpMissing) spainDir `shouldBe` False
      folderSearchFunction (Country OpMissing) blankDir `shouldBe` True
      folderSearchFunction (Province (OpEqual "Andalusia")) spainDir `shouldBe` True
      folderSearchFunction (City (OpEqual "Seville")) spainDir `shouldBe` True
      folderSearchFunction (Location (OpEqual "Alcazar")) spainDir `shouldBe` True
      folderSearchFunction (Person (OpEqual "John")) spainDir `shouldBe` True
      folderSearchFunction (Person (OpFuzzy (makeFuzzy "jan"))) spainDir `shouldBe` True
      folderSearchFunction (Keyword (OpEqual "travel")) spainDir `shouldBe` True
      folderSearchFunction (Title (OpEqual "Summer trip")) spainDir `shouldBe` True
      folderSearchFunction (Caption (OpFuzzy (makeFuzzy "hot"))) spainDir `shouldBe` True
      folderSearchFunction (Year (OpEq 2020)) spainDir `shouldBe` True
      -- By its pictures, whatever its own year.
      folderSearchFunction (Year (OpEq 2020)) (spainDir { pdYear = 2019 }) `shouldBe` True
      folderSearchFunction (Season Summer) spainDir `shouldBe` True
      folderSearchFunction (Month July) spainDir `shouldBe` True
      folderSearchFunction (Day (MonthDay 15)) spainDir `shouldBe` True
      folderSearchFunction (Camera (OpEqual "Nikon Z6")) spainDir `shouldBe` True
      folderSearchFunction (Lens (OpEqual "Summicron")) spainDir `shouldBe` True
      folderSearchFunction (FStop (OpEq (apertureAt 2.8))) spainDir `shouldBe` True
      folderSearchFunction (ShutterSpeed (OpEq (shutterAt 0.004))) spainDir `shouldBe` True
      folderSearchFunction (Iso (OpEq (isoAt 200))) spainDir `shouldBe` True
      folderSearchFunction (FocalLength (OpEq (focalAt 75))) spainDir `shouldBe` True
      folderSearchFunction (Problem (OpEqual "exif: truncated")) spainDir `shouldBe` True
      folderSearchFunction (Type MediaImage) spainDir `shouldBe` True
      folderSearchFunction (Type MediaUnknown) spainDir `shouldBe` False
      folderSearchFunction (Type MediaUnknown)
        (finishFolder (createTestPicDir "u") { pdUntracked = [simpleFile "SHA1SUMS"] })
        `shouldBe` True
      folderSearchFunction (Folder (OpEqual "spain")) spainDir `shouldBe` True
      folderSearchFunction (FileName (OpEqual "rich.jpg")) spainDir `shouldBe` True
      folderSearchFunction (Status ImageStandalone) spainDir `shouldBe` True
      let shapedDir = picDirWith "f" [sizedImg "w.jpg" "f" 600 400, mkImg "x.jpg" "f" def]
      folderSearchFunction (Shape (Just ShapeLandscape)) shapedDir `shouldBe` True
      folderSearchFunction (Shape (Just ShapePortrait)) shapedDir `shouldBe` False
      folderSearchFunction (Shape (Just ShapeSquare)) spainDir `shouldBe` False
      -- The folder has a picture of an unknown size, and so one with
      -- no shape and no aspect ratio.
      folderSearchFunction (Shape Nothing) shapedDir `shouldBe` True
      folderSearchFunction (Aspect Nothing) shapedDir `shouldBe` True
      let sizedDir = picDirWith "g" [sizedImg "w.jpg" "g" 600 400]
      folderSearchFunction (Shape Nothing) sizedDir `shouldBe` False
      folderSearchFunction (Aspect Nothing) sizedDir `shouldBe` False
      folderSearchFunction (Aspect (Just Aspect3x2)) sizedDir `shouldBe` True
      folderSearchFunction (FClass FolderStandalone) spainDir `shouldBe` True
      folderSearchFunction (FClass FolderEmpty) (createTestPicDir "empty") `shouldBe` True
      folderSearchFunction (Rating (OpEq 4)) spainDir `shouldBe` True
      folderSearchFunction (PplCnt (OpEq 2)) spainDir `shouldBe` True
      folderSearchFunction (KwdCnt (OpEq 2)) spainDir `shouldBe` True
      folderSearchFunction (FlashSrc FlashInternal) spainDir `shouldBe` True
      folderSearchFunction (FlashMode (OpEqual "On")) spainDir `shouldBe` True
      folderSearchFunction (Megapixels OpNa) blankDir `shouldBe` True
      folderSearchFunction (All [Folder (OpEqual "spain"), Year (OpEq 2020)]) spainDir `shouldBe` True
      folderSearchFunction (Any [Folder (OpEqual "missing"), FClass FolderStandalone]) spainDir `shouldBe` True
      folderSearchFunction (Not (FClass FolderEmpty)) spainDir `shouldBe` True
      folderSearchFunction (All [Year (OpEq 2020), Country (OpEqual "France")]) spainDir `shouldBe` False
      folderSearchFunction (Any [Folder (OpEqual "missing"), Country (OpEqual "France")]) spainDir `shouldBe` False
      folderSearchFunction ConstTrue spainDir `shouldBe` True

    it "matches an event by its name, not by its people" $ do
      folderSearchFunction (Event (OpEqual "Paris")) getawayDir `shouldBe` True
      folderSearchFunction (Event (OpFuzzy (makeFuzzy "par"))) getawayDir `shouldBe` True
      -- Eve is one of the event's people.
      folderSearchFunction (Event (OpEqual "Eve")) getawayDir `shouldBe` False
      folderSearchFunction (Event (OpFuzzy (makeFuzzy "ev"))) getawayDir `shouldBe` False
      folderSearchFunction (Event (OpEqual "Bob")) getawayDir `shouldBe` False
      folderSearchFunction (Event (OpEqual "Paris")) (createTestPicDir "none") `shouldBe` False
    prop "matches a declared event exactly by its name, whoever its people are" $
      forAll ((,) <$> genEvent <*> elements eventWords) $ \(event, word) ->
        folderSearchFunction (Event (OpEqual word)) (curatedDir (Tagged "c.yaml" event))
          `shouldBe` (word == eventName event)
    prop "matches a declared event by a part of its name, whoever its people are" $
      forAll ((,) <$> genEvent <*> elements ["o", "E", "an", "x"]) $ \(event, part) ->
        folderSearchFunction (Event (OpFuzzy (makeFuzzy part))) (curatedDir (Tagged "c.yaml" event))
          `shouldBe` (Text.toLower part `Text.isInfixOf`
                        Text.toLower (TS.toText (eventName event)))
    it "matches every declared event by an empty part" $ do
      let anyEvent = Event (OpFuzzy (makeFuzzy ""))
      forM_ [spainDir, getawayDir, vacationDir, workDir, occasionDir] $ \dir ->
        folderSearchFunction anyEvent dir `shouldBe` True
      folderSearchFunction anyEvent (createTestPicDir "none") `shouldBe` False
    it "matches, for a missing event, the folders that declare none" $ do
      folderSearchFunction (Event OpMissing) (createTestPicDir "none") `shouldBe` True
      -- These folders declare an event, so they must not match. The
      -- answer comes from the declaration: a missing value compared
      -- with a name matches nothing, for these folders and for the
      -- one above alike.
      forM_ [spainDir, getawayDir, occasionDir] $ \dir ->
        folderSearchFunction (Event OpMissing) dir `shouldBe` False
      folderSearchFunction (Not (Event OpMissing)) getawayDir `shouldBe` True
    prop "finds every folder either as declaring an event or as declaring none" $
      forAll genEventCuration $ \curation -> do
        let dir = curatedDir curation
            declares = folderSearchFunction (Event (OpFuzzy (makeFuzzy ""))) dir
        declares `shouldBe` isJust (taggedEvent curation)
        folderSearchFunction (Event OpMissing) dir `shouldBe` not declares
    it "reads the forms of the event atom from the text of a search, and writes them back" $
      forM_ [ ("event:\"\"", Event (OpFuzzy (makeFuzzy "")))
            , ("event:rome", Event (OpFuzzy (makeFuzzy "rome")))
            , ("event=Rome", Event (OpEqual "Rome"))
            , ("no:event", Event OpMissing)
            ] $ \(written, atom) -> do
        readSearch written `shouldBe` Right atom
        writeSearch atom `shouldBe` written
    it "matches, by kind and event together, a kind's events with a name" $ do
      -- A leisure trip is what the former atom of the vacations found.
      let ofKind kind text = All [EventKind (KindIs kind), Event (OpEqual text)]
          leisureTrip text = All [ Any [EventKind (KindIs GetawayEvent), EventKind (KindIs VacationEvent)]
                              , Event (OpEqual text) ]
      folderSearchFunction (ofKind BirthdayEvent "John") spainDir `shouldBe` True
      folderSearchFunction (ofKind GetawayEvent "John") spainDir `shouldBe` False
      folderSearchFunction (ofKind GenericEvent "Meetup") occasionDir `shouldBe` True
      folderSearchFunction (ofKind GenericEvent "Meetup") spainDir `shouldBe` False
      folderSearchFunction (ofKind WorkTripEvent "Berlin") workDir `shouldBe` True
      folderSearchFunction (leisureTrip "Paris") getawayDir `shouldBe` True
      folderSearchFunction (leisureTrip "Japan") vacationDir `shouldBe` True
      folderSearchFunction (leisureTrip "Berlin") workDir `shouldBe` False
      -- Not by the people of the events (Bob, Ada, Osamu).
      folderSearchFunction (ofKind GenericEvent "Bob") occasionDir `shouldBe` False
      folderSearchFunction (ofKind WorkTripEvent "Ada") workDir `shouldBe` False
      folderSearchFunction (leisureTrip "Osamu") vacationDir `shouldBe` False
    it "matches events by kind" $ do
      folderSearchFunction (EventKind (KindIs BirthdayEvent)) spainDir `shouldBe` True
      folderSearchFunction (EventKind (KindIs GenericEvent)) occasionDir `shouldBe` True
      folderSearchFunction (EventKind (KindIs GetawayEvent)) getawayDir `shouldBe` True
      folderSearchFunction (EventKind (KindIs VacationEvent)) vacationDir `shouldBe` True
      folderSearchFunction (EventKind (KindIs WorkTripEvent)) workDir `shouldBe` True
      folderSearchFunction (EventKind (KindIs GetawayEvent)) spainDir `shouldBe` False
    it "matches events by category" $ do
      let inCategory category =
            [ pdName dir
            | dir <- [spainDir, blankDir, getawayDir, vacationDir, workDir, occasionDir]
            , folderSearchFunction (EventKind (KindIn category)) dir ]
      inCategory YearlyCategory `shouldBe` ["spain"]
      inCategory TripCategory `shouldBe` ["getaway", "vacation", "work"]
    it "matches declared events only, not what a folder looks like" $ do
      let pic i = mkImg ("pic-" <> tshow i <> ".jpg") "many" def
          manyPics = picDirWith "many" (map pic [1 .. hintMinPics])
      folderHint manyPics `shouldBe` Just ManyPictures
      folderSearchFunction (Any (map EventKind kindOps)) manyPics
        `shouldBe` False
      folderSearchFunction (Event (OpEqual "many")) manyPics `shouldBe` False
      folderSearchFunction (Event OpMissing) manyPics `shouldBe` True
    it "matches no event for a day-to-day folder" $ do
      let day = (createTestPicDir "day") { pdEvent = DayToDay "c.yaml" }
      folderSearchFunction (Any (map EventKind kindOps)) day
        `shouldBe` False
      folderSearchFunction (Event OpMissing) day `shouldBe` True
    prop "finds a kind in exactly the folders that declare an event" $
      forAll genEventCuration $ \curation -> do
        let dir = curatedDir curation
            ofKind kind = folderSearchFunction (EventKind (KindIs kind)) dir
        filter ofKind [minBound .. maxBound] `shouldBe`
          maybe [] (\event -> [eventKind event]) (taggedEvent curation)
        any ofKind [minBound .. maxBound] `shouldBe`
          folderSearchFunction (Not (Event OpMissing)) dir
    prop "finds a category in exactly the folders that declare an event of one of its kinds" $
      forAll genEventCuration $ \curation ->
        forM_ [minBound .. maxBound] $ \category ->
          folderSearchFunction (EventKind (KindIn category)) (curatedDir curation)
            `shouldBe` maybe False ((`elem` categoryKinds category) . eventKind)
                             (taggedEvent curation)

  describe "genSearchFolder" $
    prop "makes composite images, components and hidden components" $
      checkCoverage $ forAll (genSearchFolder "a") $ \dir ->
        let isComposite img = case imgRole img of
                                CompositeOf _ _ -> True
                                _               -> False
            isComponent img = case imgRole img of
                                ComponentOf _ -> True
                                _             -> False
        in cover 15 (any isComposite (pdImages dir)) "a composite image" $
           cover 10 (any isComponent (pdImages dir)) "a component" $
           cover 5 (any isHiddenComponent (pdImages dir)) "a hidden component"
             True

  describe "folderMayMatch" $ do
    prop "rules out only folders in which no picture matches" $
      withMaxSuccess 1000 $
      forAll (genSearchFolder "a") $ \dir ->
      forAll genSearchAtom $ \atom ->
        folderMayMatch atom dir || not (any (imageSearchFunction atom) (pdImages dir))
    prop "passes every folder that the search for folders finds" $
      withMaxSuccess 1000 $
      forAll (genSearchFolder "a") $ \dir ->
      forAll genSearchAtom $ \atom ->
        folderMayMatch atom dir || not (folderSearchFunction atom dir)
    prop "is the search for folders, for a term that the folder answers" $
      withMaxSuccess 1000 $
      forAll (genSearchFolder "a") $ \dir ->
      -- The terms on which it gives no answer ('True').
      let answered = (/= [TPhysicalFocalLength]) . atomSymbols
      in forAll (genSearchTerm `suchThat` answered) $ \atom ->
           folderMayMatch atom dir === folderSearchFunction atom dir
    prop "leaves the pictures found by a search as when testing each of them" $
      forAll (mapM genSearchFolder ["a", "b"]) $ \dirs ->
      forAll genSearchAtom $ \atom ->
        let repo = testRepo dirs
        in Map.keys (fst (buildImageMap atom repo)) `shouldBe`
             (Set.toAscList . Set.fromList) [ resultKey dir img
                  | dir <- dirs, img <- Map.elems (pdImages dir)
                  , atomIsAboutFiles atom || not (isHiddenComponent img)
                  , imageSearchFunction atom img ]

  describe "the search for pictures, on composite images and their components" $ do
    let found atom dirs = fst (buildImageMap atom (testRepo dirs))
        genFolders = mapM genSearchFolder ["a", "b"]
        genAboutPictures = genSearchAtom `suchThat` (not . atomIsAboutFiles)
        -- A search about the files: a term on the file name (the
        -- pictures are named p1, p2 and so on) or on a problem,
        -- alone or combined with any search.
        genAboutFiles = do
          term <- oneof [ FileName <$> elements [ OpEqual "p1", OpEqual "p9"
                                               , OpFuzzy (makeFuzzy "p") ]
                        , Problem <$> elements [ OpMissing, OpEqual "exif: bad" ] ]
          other <- genSearchAtom
          elements [ term, Not term, All [term, other], Any [term, other]
                   , All [Not term, other] ]
        imagesOf = concatMap (Map.elems . pdImages)
        -- The hidden components that match a search, each alone.
        hiddenMatches atom =
          filter (\img -> isHiddenComponent img && imageSearchFunction atom img) .
          imagesOf
        -- Whether a hidden component matches a search that a composite
        -- image of its folder doesn't match.
        matchesAlone atom = any $ \dir ->
          let isComposite img = isJust (imageRange img)
              images = Map.elems (pdImages dir)
          in not (null (hiddenMatches atom [dir])) &&
             any (\img -> isComposite img && not (imageSearchFunction atom img))
                 images
    prop "never shows a hidden component, unless the search is about the files" $
      checkCoverage $
      forAll genFolders $ \dirs ->
      forAll genAboutPictures $ \atom ->
        cover 5 (not (null (hiddenMatches atom dirs)))
          "a hidden component matches" $
        map imgName (filter isHiddenComponent (Map.elems (found atom dirs))) === []
    prop "shows only pictures that match the search themselves" $
      checkCoverage $
      forAll genFolders $ \dirs ->
      forAll genSearchAtom $ \atom ->
        cover 1 (matchesAlone atom dirs)
          "a hidden component matches, a composite image doesn't" $
        map imgName (filter (not . imageSearchFunction atom) (Map.elems (found atom dirs)))
          === []
    prop "shows each picture that browsing shows for a search or for its negation, never for both" $
      withMaxSuccess 500 $
      forAll genFolders $ \dirs ->
      forAll genAboutPictures $ \atom ->
        let matching = Map.keysSet (found atom dirs)
            others = Map.keysSet (found (Not atom) dirs)
            browsed = Set.fromList [ resultKey dir img
                                   | dir <- dirs, img <- Map.elems (pdImages dir)
                                   , not (isHiddenComponent img) ]
        in conjoin [ counterexample "for both" $
                       Set.intersection matching others === Set.empty
                   , counterexample "for one of them" $
                       Set.union matching others === browsed ]
    prop "shows every file that matches a search about the files" $
      checkCoverage $
      forAll genFolders $ \dirs ->
      forAll genAboutFiles $ \atom ->
        cover 5 (not (null (hiddenMatches atom dirs)))
          "a hidden component matches" $
        Map.keysSet (found atom dirs) ===
          Set.fromList [ resultKey dir img
                       | dir <- dirs, img <- Map.elems (pdImages dir)
                       , imageSearchFunction atom img ]

  describe "searchFindsImages and searchFindsFolders" $ do
    prop "find something exactly when the searches do" $
      forAll (mapM genSearchFolder ["a", "b"]) $ \dirs ->
      forAll genSearchAtom $ \atom ->
        let repo = testRepo dirs
        in (searchFindsImages atom dirs, searchFindsFolders atom dirs) `shouldBe`
             (not . null . fst $ buildImageMap atom repo, not . null $ buildFolderMap atom repo)

  describe "statistics by date" $ do
    let genDateRepo genDay = do
          dirs <- choose (0, 3) >>= flip vectorOf (genStatsFolder (genDateExif genDay))
          return $ testRepo [ dir { pdName = name }
                            | (name, dir) <- zip ["a", "b", "c"] dirs ]
        -- The statistics of a repository's days, and those counted
        -- from each of its pictures.
        countsAsPictures repo = do
          yearStats repo `shouldBe` computePicStats (\i -> [imageYear i]) repo
          seasonStats repo `shouldBe` computePicStats (\i -> [picSeason i]) repo
          monthStats repo `shouldBe` computePicStats (\i -> [picMonth i]) repo
          dateStats repo `shouldBe` computePicStats (\i -> [picMonthOfYear i]) repo
          calendarStats repo
            `shouldBe` computePicStats (\i -> [picCalendarDay i]) repo
          -- A picture without a date counts once.
          dayStats repo `shouldBe`
            computePicStats (\i -> maybe [Nothing]
                                     (const [ picDay i, weekdayToEnd <$> picDay i
                                            , picMonthDay i ])
                                     (picMonthDay i)) repo
    prop "counts the dates of the library's days as its pictures" $
      forAll (genDateRepo pooledDay) countsAsPictures
    prop "counts the dates of the library's days as its pictures, for any days" $
      forAll (genDateRepo anyDay) countsAsPictures
    it "counts a picture without a date once by day" $ do
      let dir = picDirWith "u" [mkImg "u.jpg" "u" def]
      dayStats (testRepo [dir]) `shouldBe` Map.singleton Nothing 1
    it "lists the dates by month, in their order, under the month's name" $ do
      let dir = picDirWith "d" [ mkImg (tshow n <> ".jpg") "d" exif
                               | (n, exif) <- zip [1 :: Int ..]
                                   [ withDate 2019 7 2 def, withDate 2019 6 1 def
                                   , def, withDate 2019 6 30 def
                                   , withDate 2018 12 31 def ] ]
      getAtoms TDate (testRepo [dir]) `shouldBe`
        [ (Nothing, Nothing, "", 1)
        , (Just "2018-12", Just "December 2018", "", 1)
        , (Just "2019-06", Just "June 2019", "", 2)
        , (Just "2019-07", Just "July 2019", "", 1) ]
    it "lists the days of the year in their order, each under its name \
       \and with the pictures of every year" $ do
      let dir = picDirWith "d" [ mkImg (tshow n <> ".jpg") "d" exif
                               | (n, exif) <- zip [1 :: Int ..]
                                   [ withDate 2019 7 2 def
                                   , withDate 2020 2 29 def
                                   , def, withDate 2018 7 2 def
                                   , withDate 2021 12 31 def
                                   , withDate 2017 10 5 def ] ]
      getAtoms TEveryYear (testRepo [dir]) `shouldBe`
        [ (Nothing, Nothing, "", 1)
        , (Just "february-29", Just "February 29", "", 1)
        , (Just "july-2", Just "July 2", "", 2)
        , (Just "october-5", Just "October 5", "", 1)
        , (Just "december-31", Just "December 31", "", 1) ]
    forM_ [TDate, TEveryYear] $ \symbol ->
      prop ("finds the pictures that each row of the list of "
            <> unpack (atomTypeDescriptions symbol) <> " counts") $
        forAll (genDateRepo (oneof [pooledDay, anyDay])) $ \repo ->
          forM_ (getAtoms symbol repo) $ \(key, _, _, counted) -> do
            let atom = maybe (buildMissingAtom symbol) (buildAtom symbol) key
                found a = toInteger (Map.size (fst (buildImageMap a repo)))
            (key, found <$> atom) `shouldBe` (key, Just counted)

  describe "statistics of camera settings, ratings and flash" $ do
    let genStatsRepo genExif = do
          dirs <- choose (0, 3) >>= flip vectorOf (genStatsFolder genExif)
          return $ testRepo [ dir { pdName = name }
                            | (name, dir) <- zip ["a", "b", "c"] dirs ]
        -- The library's statistics, and those counted from each of
        -- its pictures.
        countsAsPictures repo = do
          let exifStats field = field (repoExif repo)
              ofPictures value = computePicStats (\i -> [value (imgExif i)]) repo
          exifStats gExifApertures `shouldBe` ofPictures (exifAperture >=> apertureStop)
          exifStats gExifShutterSpeeds `shouldBe` ofPictures (exifSSpeedVal >=> shutterStop)
          exifStats gExifIsos `shouldBe` ofPictures (exifISO >=> isoStop)
          exifStats gExifMegapixels `shouldBe` ofPictures (exifMegapixels >=> megapixelCount)
          exifStats gExifFocalLengths `shouldBe` ofPictures (exifFL35mm >=> equivalentFocalLength)
          exifStats gExifRatings `shouldBe` ofPictures exifRating
          flashStats repo `shouldBe`
            computePicStats (\i ->
                               case fiSource (exifFlashInfo (imgExif i)) of
                                 Just FlashSourceNone     -> [Just FlashNone]
                                 Just FlashSourceInternal -> [Just FlashInternal, Just FlashAny]
                                 Just FlashSourceExternal -> [Just FlashExternal, Just FlashAny]
                                 Nothing                  -> [Nothing]) repo
    prop "counts the library's values as its pictures" $
      forAll (genStatsRepo (genStatsExif (elements statsTexts) (elements pooledReals)
                                         (elements pooledIsos))) countsAsPictures
    prop "counts the library's values as its pictures, for any values" $
      forAll (genStatsRepo (genStatsExif anyShortText arbitrary arbitrary)) countsAsPictures
    prop "finds the pictures that each row of the list of a number field in groups counts" $
      -- Values spread over many stops (and megapixel counts from a
      -- tiny picture to a panorama, focal lengths from a fisheye to a
      -- long telephoto), so that the rows are groups of several steps,
      -- and the open groups at the ends have some too, and values
      -- without a step, which count as missing.
      let spread = frequency [ (9, (2 **) <$> choose (-16, 10))
                             , (1, elements [0, -1, 0 / 0]) ]
          isos = frequency [ (9, round . (2 **) <$> choose (3, 18 :: Double))
                           , (1, elements [0, -100]) ]
      in forAll (genStatsRepo (genStatsExif (elements statsTexts) spread isos)) $ \repo ->
         forM_ [TFStop, TShutterSpeed, TIso, TMegapixels, TFocalLength] $ \symbol ->
           forM_ (getAtoms symbol repo) $ \(key, _, _, counted) -> do
             let atom = maybe (buildMissingAtom symbol)
                              (buildAtom symbol) key
                 found a = toInteger (Map.size (fst (buildImageMap a repo)))
             (found <$> atom) `shouldBe` Just counted
    prop "has a search for every row of the list of every field" $
      forAll (genStatsRepo (genStatsExif anyShortText arbitrary arbitrary)) $ \repo ->
        forM_ [minBound .. maxBound] $ \symbol ->
          forM_ (getAtoms symbol repo) $ \(key, _, _, _) ->
            (symbol, key, maybe (buildMissingAtom symbol) (buildAtom symbol) key)
              `shouldSatisfy` \(_, _, search) -> isJust search
    prop "finds the pictures that each row of the list of the physical focal lengths counts" $
      -- Lengths with many digits, from a phone's lens to a long one.
      let lengths = (2 **) <$> choose (0, 10)
      in forAll (genStatsRepo (genStatsExif (elements statsTexts) lengths (elements pooledIsos))) $ \repo ->
         forM_ (getAtoms TPhysicalFocalLength repo) $ \(key, _, _, counted) -> do
           let atom = maybe (buildMissingAtom TPhysicalFocalLength)
                            (buildAtom TPhysicalFocalLength) key
               found a = toInteger (Map.size (fst (buildImageMap a repo)))
           (found <$> atom) `shouldBe` Just counted

  describe "getAtoms and maps" $ do
    prop "counts the pictures of each problem, and those without any" $
      forAll (oneof [ mapM genSearchFolder ["a", "b"]
                    , mapM (`genNamedFolder` genWarningsExif) ["a", "b"] ]) $ \dirs ->
        let counted imgs = Map.fromListWith (+)
              [ (problem, 1) | img <- imgs
                             , let problems = Set.toList (imgProblems img)
                             , problem <- if null problems then [Nothing] else map Just problems ]
        in (map pdProblems dirs, repoProblems (testRepo dirs)) ===
             (map (counted . Map.elems . pdImages) dirs, counted (concatMap (Map.elems . pdImages) dirs))
    prop "counts the entries of each type, the untracked files as unknown, and no type without any" $
      forAll (mapM genSearchFolder ["a", "b"]) $ \dirs ->
        let counted = Map.fromListWith (+) $
              [ (showMedia (imgType img), 1) | dir <- dirs, img <- Map.elems (pdImages dir) ] ++
              [ (showMedia MediaUnknown, 1) | dir <- dirs, _ <- pdUntracked dir ]
        in Map.fromList [ (k, c) | (Just k, _, _, c) <- getAtoms TType (testRepo dirs) ] === counted
    prop "counts the pictures of each status that its search finds, and no status without any" $
      forAll (mapM genSearchFolder ["a", "b"]) $ \dirs ->
        let found status = length [ img | dir <- dirs, img <- Map.elems (pdImages dir)
                                        , imageSearchFunction (Status status) img ]
        in List.sort [ (k, c) | (Just k, _, _, c) <- getAtoms TStatus (testRepo dirs) ] ===
             List.sort [ (showImageStatus s, fromIntegral (found s))
                       | s <- [minBound .. maxBound], found s > 0 ]
    prop "counts the images of each shape as its search finds each, and those without a shape" $
      forAll (mapM genSearchFolder ["a", "b"]) $ \dirs ->
        let images = concatMap (Map.elems . pdImages) dirs
            having shape =
              length (filter (imageSearchFunction (Shape shape)) images)
        in checkCoverage $
           cover 20 (having Nothing > 0) "with an image without a shape" $
           [ (k, c) | (k, _, _, c) <- getAtoms TShape (testRepo dirs) ] ===
             [ (showImageShape <$> s, fromIntegral (having s))
             | s <- Nothing : map Just [minBound .. maxBound], having s > 0 ]
    it "lists the shapes that pictures have, each with its count" $ do
      let repo = testRepo
            [ picDirWith "f" [ sizedImg "a" "f" 600 400, sizedImg "b" "f" 400 600
                             , sizedImg "c" "f" 30 20, mkImg "d" "f" def ] ]
      getAtoms TShape repo `shouldBe`
        [ (Nothing, Nothing, "", 1)
        , (Just "portrait", Just "portrait", "", 1)
        , (Just "landscape", Just "landscape", "", 2) ]
      -- No row for a missing shape when every picture has one.
      getAtoms TShape (testRepo [picDirWith "f" [sizedImg "a" "f" 600 400]])
        `shouldBe` [(Just "landscape", Just "landscape", "", 1)]
    prop "counts the images of each role as its search finds each, in the order of the roles" $
      forAll (mapM genSearchFolder ["a", "b"]) $ \dirs ->
        let images = concatMap (Map.elems . pdImages) dirs
            having role =
              length (filter (imageSearchFunction (Role role)) images)
            counts = [ (k, c) | (Just k, _, _, c) <- getAtoms TRole (testRepo dirs) ]
        in checkCoverage $
           cover 20 (having CompositeRole > 0) "with a composite image" $
           -- Every image has a role, so the counts add up to all.
           (counts, sum (map snd counts)) ===
             ( [ (showRoleName r, fromIntegral (having r))
               | r <- [minBound .. maxBound], having r > 0 ]
             , fromIntegral (length images) )
    prop "counts the images of each aspect ratio as its search finds each, in the order of the ratios" $
      forAll (mapM genSearchFolder ["a", "b"]) $ \dirs ->
        let images = concatMap (Map.elems . pdImages) dirs
            having aspect =
              length (filter (imageSearchFunction (Aspect aspect)) images)
        in checkCoverage $
           cover 20 (having Nothing > 0) "with an image without an aspect ratio" $
           [ (k, c) | (k, _, _, c) <- getAtoms TAspect (testRepo dirs) ] ===
             [ (showImageAspect <$> a, fromIntegral (having a))
             | a <- Nothing : map Just [minBound .. maxBound], having a > 0 ]
    it "lists the aspect ratios that pictures have, each with a note on what it holds" $ do
      let repo = testRepo
            [ picDirWith "f" [ sizedImg "a" "f" 600 400, sizedImg "b" "f" 400 600
                             , sizedImg "c" "f" 500 500, sizedImg "d" "f" 900 300
                             , sizedImg "e" "f" 800 500, sizedImg "h" "f" 500 1100
                             , mkImg "g" "f" def ] ]
          rows = getAtoms TAspect repo
      [ (key, shown, images) | (key, shown, _, images) <- rows ] `shouldBe`
        [ (Nothing, Nothing, 1)
        , (Just "1:1", Just "1:1", 1), (Just "3:2", Just "3:2", 3)
        , (Just "wide", Just "wide", 1)
        , (Just "ultra-wide", Just "ultra-wide", 1) ]
    it "says in the note of each aspect ratio the limits that the ratio has" $ do
      -- One picture of each ratio, so that the list has every row.
      let sizes = [ (500, 500), (500, 600), (600, 800), (400, 600)
                  , (900, 1600), (500, 1100), (300, 900) ]
          repo = testRepo
            [ picDirWith "f" [ sizedImg (tshow width <> "x" <> tshow height) "f" width height
                             | (width, height) <- sizes ] ]
          rows = [ (key, note) | (Just key, _, note, _) <- getAtoms TAspect repo ]
          -- The numbers that a note has, in thousandths.
          limits :: Text -> [Int]
          limits note = [ round (number * 1000)
                        | Just number <- map readMay (words note) :: [Maybe Double] ]
          -- The ratio of a picture whose longer side is that many
          -- thousandths of its shorter side.
          ratioOf long = showImageAspect <$> imageAspect (sizedImg "x" "f" long 1000)
      map fst rows `shouldBe` map showImageAspect [minBound .. maxBound]
      -- The notes give the limits to the hundredth. A picture a
      -- hundredth inside a limit has the ratio, and one a hundredth
      -- outside has another.
      forM_ rows $ \(key, note) ->
        case limits note of
          [from, upTo] -> do
            map ratioOf [from + 10, upTo - 10] `shouldBe` [Just key, Just key]
            map ratioOf [from - 10, upTo + 10] `shouldSatisfy` notElem (Just key)
          [from] -> do
            (key, ratioOf (from + 10)) `shouldBe` ("ultra-wide", Just key)
            ratioOf (from - 10) `shouldNotBe` Just key
          -- The square is described in words.
          other -> (key, other) `shouldBe` ("1:1", [])
    it "lists the focal lengths by the classes of lenses, each with its search and note" $ do
      let img n fl35 = mkImg n "f" def { exifFL35mm = fl35, exifFocalLength = Just 10 }
          repo = testRepo [picDirWith "f"
                   [ img "a" (Just 13), img "b" (Just 24), img "c" (Just 34.4)
                   , img "d" (Just 50), img "e" (Just 600), img "f" Nothing ]]
      getAtoms TFocalLength repo `shouldBe`
        [ (Nothing, Nothing, "", 1)
        , (Just "<=13mm", Just "under 14mm", "ultra-wide", 1)
        , (Just "24mm..34mm", Just "24 to 35mm", "wide", 2)
        , (Just "50mm..84mm", Just "50 to 85mm", "normal to short telephoto", 1)
        , (Just ">=500mm", Just "500mm and longer", "super-telephoto", 1) ]
    it "lists the megapixel counts by sensor generation, each with its search and note" $ do
      let img n mp = mkImg n "m" def { exifMegapixels = mp }
          repo = testRepo [picDirWith "m"
                   [ img "a" (Just 0.5184), img "b" (Just 24.2), img "c" (Just 23)
                   , img "d" (Just 27.96), img "e" (Just 102), img "f" Nothing ]]
      getAtoms TMegapixels repo `shouldBe`
        [ (Nothing, Nothing, "", 1)
        , (Just "<=0.9", Just "under 1 MP", "web exports, early phones", 1)
        , (Just "23.0..27.9", Just "23 to 28 MP", "24 MP full frame and APS-C", 2)
        , (Just "28.0..33.9", Just "28 to 34 MP", "30 to 33 MP full frame and APS-C", 1)
        , (Just ">=80.0", Just "80 MP and more", "medium format, panoramas, 100 MP+ phones", 1) ]
    it "names a group of one step by that step alone" $ do
      let img n f = mkImg n "a" def { exifAperture = Just f }
          repo = testRepo [picDirWith "a" [img "a" 1.2, img "b" 2, img "c" 4]]
      [key | (key, _, _, _) <- getAtoms TFStop repo]
        `shouldBe` [Just "1.2", Just "2..2.5", Just "4"]
    it "lists the shutter speeds and ISO speeds by full stop, each with its search and note" $ do
      let img n t i = mkImg n "s" def { exifSSpeedVal = t, exifISO = i }
          repo = testRepo [picDirWith "s"
                   [ img "a" (Just (1 / 250)) (Just 100), img "b" (Just (1 / 320)) (Just 160)
                   , img "c" (Just (1 / 20000)) (Just 50), img "d" (Just 25) (Just 51200)
                   , img "e" Nothing Nothing, img "f" (Just 60) Nothing ]]
      getAtoms TShutterSpeed repo `shouldBe`
        [ (Nothing, Nothing, "", 1)
        , (Just "<=1/20000s", Just "faster than 1/16000s", "freezes motion", 1)
        , (Just "1/500s..1/320s", Just "1/500s", "freezes motion", 1)
        , (Just "1/250s..1/160s", Just "1/250s", "handheld at normal focal lengths", 1)
        , (Just "15s..25s", Just "15s", "long exposure", 1)
        , (Just ">=30s", Just "30s and slower", "long exposure", 1) ]
      getAtoms TIso repo `shouldBe`
        [ (Nothing, Nothing, "", 2)
        , (Just "<=50", Just "under ISO 64", "low ISO", 1)
        , (Just "100..160", Just "ISO 100", "base ISO", 2)
        , (Just ">=25600", Just "ISO 25600 and higher", "very low light, visible noise", 1) ]
    it "builds stats for a populated repository" $ do
      getAtoms TCountry populatedRepo `shouldSatisfy` (not . null)
      [d | (_, Just d, _, _) <- getAtoms TPplCnt populatedRepo]
        `shouldSatisfy` (not . null)
      [d | (_, Just d, _, _) <- getAtoms TKwdCnt populatedRepo]
        `shouldSatisfy` (not . null)
      [d | (_, Just d, _, _) <- getAtoms TFlashSrc populatedRepo]
        `shouldSatisfy` any ("flash" `Text.isInfixOf`)
      -- The pictures without flash information are those without a
      -- value, not a value of their own.
      [c | (Nothing, Nothing, _, c) <- getAtoms TFlashSrc (testRepo [blankDir])]
        `shouldBe` [1]
      [k | (Just k, _, _, _) <- getAtoms TFlashSrc (testRepo [blankDir])]
        `shouldBe` ["none", "external", "any"]
      getAtoms TType populatedRepo `shouldSatisfy` (not . null)
      let unknownDir = finishFolder (createTestPicDir "u") { pdUntracked = [simpleFile "SHA1SUMS"] }
      [c | (Just "unknown", _, _, c) <- getAtoms TType (testRepo [unknownDir])]
        `shouldBe` [1]
      getAtoms TStatus populatedRepo `shouldSatisfy` (not . null)
      getAtoms TFClass populatedRepo `shouldSatisfy` (not . null)
      getAtoms TFolder populatedRepo `shouldSatisfy` (not . null)
      getAtoms TFileName populatedRepo `shouldSatisfy` (not . null)
      -- One row for the name of each folder's event, and one for the
      -- folder without an event.
      getAtoms TEvent populatedRepo `shouldMatchList`
        ((Nothing, Nothing, "", 1) :
         [ (Just name, Just name, "", 1)
         | name <- ["John", "Paris", "Japan", "Berlin", "Meetup"] ])
      -- One folder of each kind that a folder declares (none is an
      -- anniversary, and a kind without folders is not listed), and
      -- none for the folder without an event.
      getAtoms TEventKind populatedRepo `shouldMatchList`
        [ (Just name, Just name, "", 1)
        | name <- ["occasion", "birthday", "work-trip", "getaway", "vacation"] ]

    it "lists the events by their names, not by their people" $ do
      let named folder name people = (createTestPicDir folder)
            { pdEvent = Tagged "c.yaml" (explicitEvent name people) }
          repo = testRepo [ named "first" "Ann" [], named "second" "Ann" []
                          , named "third" "Party" ["Ann"] ]
      getAtoms TEvent repo `shouldMatchList`
        [(Just "Ann", Just "Ann", "", 2), (Just "Party", Just "Party", "", 1)]
      -- The search of a row finds the folders that the row counts,
      -- also when its name is the person of another event.
      length (filter (folderSearchFunction (Event (OpEqual "Ann")))
                     (Map.elems (repoDirs repo)))
        `shouldBe` 2

    prop "lists the names of the declared events, and the folders without one" $
      forAll (listOf genEventCuration) $ \curations -> do
        let dirs = [ (createTestPicDir ("d" <> TS.fromText (tshow i))) { pdEvent = c }
                   | (i, c) <- zip [1 :: Int ..] curations ]
            counts = Map.fromList [ (k, c) | (k, _, _, c) <- getAtoms TEvent (testRepo dirs) ]
            finds atom = fromIntegral . length $ filter (folderSearchFunction atom) dirs
        sum counts `shouldBe` fromIntegral (length dirs)
        Map.findWithDefault 0 Nothing counts `shouldBe` finds (Event OpMissing)
        Map.keysSet (Map.delete Nothing counts) `shouldBe`
          Set.fromList [ Just (TS.toText (eventName e))
                       | Just e <- map (taggedEvent . pdEvent) dirs ]
        forM_ [ (n, c) | (Just n, c) <- Map.toList counts ] $ \(n, c) ->
          c `shouldBe` finds (Event (OpEqual (TS.fromText n)))

    it "builds image and folder maps" $ do
      let early = mkImg "a.jpg" "f" (withDate 2020 1 1 def)
          late = mkImg "b.jpg" "f" (withDate 2020 6 1 def)
          repo = testRepo [picDirWith "f" [early, late], spainDir]
          (pics, folders) = buildImageMap ConstTrue repo
      Map.size pics `shouldBe` 3
      find ((== "f") . imgParent) (Map.elems folders) `shouldBe` Just early
      Map.member "spain" (buildFolderMap (Country (OpEqual "Spain")) repo)
        `shouldBe` True
      Map.member "f" (buildFolderMap (Country (OpEqual "Spain")) repo)
        `shouldBe` False

    it "gives the folders a search finds by day, then by name" $ do
      -- Named so that their order by name is not that of their days.
      let dated name day dir = dir { pdName = name, pdDate = fromGregorian 2020 1 day }
          repo = testRepo [ dated "a" 2 spainDir, dated "b" 1 spainDir, dated "c" 1 spainDir
                          , dated "d" 1 (picDirWith "d" []) ]
          spain = Country (OpEqual "Spain")
      map pdName (foldersFoundByDay spain repo) `shouldBe` ["b", "c", "a"]
      sort (map pdName (foldersFoundByDay spain repo))
        `shouldBe` Map.keys (buildFolderMap spain repo)

    it "gives the pictures a search finds in the order of their folders by day" $ do
      -- Named so that their order by name is not that of their days.
      let dated name day = (picDirWith name [mkImg "x.jpg" name def])
                             { pdDate = fromGregorian 2020 1 day }
          repo = testRepo [dated "a" 2, dated "b" 1, dated "c" 1]
          (pics, folders) = buildImageMap ConstTrue repo
      map imgParent (Map.elems pics) `shouldBe` ["b", "c", "a"]
      map imgParent (Map.elems folders) `shouldBe` ["b", "c", "a"]

    it "finds events in typed searches by kind and by name" $ do
      let finds search = case readSearch search of
            Right atom ->
              [ pdName dir
              | dir <- [spainDir, blankDir, getawayDir, vacationDir, workDir, occasionDir]
              , folderSearchFunction atom dir ]
            Left wrong -> error ("no search for " <> show search <> ": " <> show wrong)
      -- The kind and the event atoms together, where a kind's own
      -- atom was used before ("birthday:john").
      finds "kind:birthday event:john" `shouldBe` ["spain"]
      finds "kind:getaway event:john" `shouldBe` []
      finds "event:paris" `shouldBe` ["getaway"]
      -- Not by the people of an event: Eve is one of the getaway's.
      finds "event:eve" `shouldBe` []
      -- Every declared event.
      finds "has:event" `shouldBe` ["spain", "getaway", "vacation", "work", "occasion"]
      -- A plain word is read as a kind too.
      finds "birthday" `shouldBe` ["spain"]
      -- A kind's keyword, as leniently as elsewhere; with its space,
      -- in quotes.
      finds "kind:work-trip" `shouldBe` ["work"]
      finds "kind:Vacation" `shouldBe` ["vacation"]
      finds "work_trip" `shouldBe` ["work"]
      finds "kind:\"work trip\"" `shouldBe` ["work"]
      -- A category is a value of the kind atom as a kind is, and a
      -- plain word is read as one too (the birthday is found by the
      -- word in the title of a picture).
      finds "kind:trip" `shouldBe` ["getaway", "vacation", "work"]
      finds "kind:Yearly" `shouldBe` ["spain"]
      finds "yearly" `shouldBe` ["spain"]
      finds "trip" `shouldBe` ["spain", "getaway", "vacation", "work"]
      -- The former atom of a kind is no field, and the answer names it.
      readSearch "birthday:john" `shouldSatisfy`
        either ("birthday" `Text.isInfixOf`) (const False)
  withConfig $ describe "buildImageMap and composite images" $ do
    -- Three raws, covered by the composite image d_01-03; d_02 also has
    -- its own JPEG, so it stays visible. The raws have different ISO
    -- values, so the composite image gets none.
    let isoExif n = Right def { exifISO = Just n }
        isoCache = Map.fromList [ ("d_01.nef", isoExif 100), ("d_02.nef", isoExif 200)
                                , ("d_03.nef", isoExif 300), ("d_04.nef", isoExif 400) ]
        compositeRepo config =
          testRepo [compositeFolderWith isoCache config
                      [[("d_01.nef", 10), ("d_02.nef", 10), ("d_03.nef", 10)]]
                      [[("d_01-03.jpg", 50), ("d_02.jpg", 5)]]]
        found config atom = map imgName . Map.elems . fst $ buildImageMap atom (compositeRepo config)
        iso = Iso . OpEq . isoAt
    it "shows the composite image, not its hidden components" $ \config -> do
      found config ConstTrue `shouldMatchList` ["d_01-03", "d_02"]
      -- The folder's earliest image is one of those shown.
      let folders = snd $ buildImageMap ConstTrue (compositeRepo config)
      map imgName (Map.elems folders) `shouldSatisfy` all (`elem` ["d_01-03", "d_02"])
    it "steps over the years that only hidden components have" $ \config -> do
      -- The composite image is of another year than its components.
      let dated y = Right (datedExif y 6 1)
          cache = Map.fromList [ ("d_01.nef", dated 2021), ("d_02.nef", dated 2022)
                               , ("d_01-02.jpg", dated 2020) ]
          repo = testRepo [compositeFolderWith cache config
                             [[("d_01.nef", 10), ("d_02.nef", 10)]]
                             [[("d_01-02.jpg", 50)]]]
          year = Year . OpEq
          step y = Just (SearchStep (tshow y) (year y))
      map imgName (Map.elems . fst $ buildImageMap ConstTrue repo) `shouldBe` ["d_01-02"]
      -- No picture is shown for 2021 or for 2022.
      imageSearchSteps repo (year 2030) `shouldBe` Just (SearchSteps (atomTypeDescriptions TYear) (step (2020 :: Integer)) Nothing)
      imageSearchSteps repo (year 2020) `shouldBe` Just (SearchSteps (atomTypeDescriptions TYear) Nothing Nothing)
      map imgName (Map.elems . fst $ buildImageMap (year 2022) repo) `shouldBe` []
      -- A search about the files finds the hidden components, in
      -- their years.
      let aboutFiles = FileName (OpFuzzy (makeFuzzy "d_0"))
      map (\y -> searchFindsImages (year y) (Map.elems (repoDirs repo)))
          [2020, 2021, 2022 :: Integer] `shouldBe` [True, False, False]
      map (\y -> searchFindsImages (All [year y, aboutFiles]) (Map.elems (repoDirs repo)))
          [2020, 2021, 2022 :: Integer] `shouldBe` [True, True, True]
    it "finds nothing by a value that only hidden components have" $ \config -> do
      found config (iso 100) `shouldBe` []
      found config (Any [iso 100, iso 300]) `shouldBe` []
    it "shows a component with its own output" $ \config ->
      found config (iso 200) `shouldBe` ["d_02"]
    it "finds a composite image by a value that all its components share" $ \config -> do
      let shared = Map.fromList [ (name, isoExif 100)
                                | name <- ["d_01.nef", "d_02.nef", "d_03.nef", "d_04.nef"] ]
          repo = testRepo [compositeFolderWith shared config
                             [[("d_01.nef", 10), ("d_02.nef", 10), ("d_03.nef", 10),
                               ("d_04.nef", 10)]]
                             [[("d_01-03.jpg", 50), ("d_03-04.jpg", 40)]]]
          names atom = map imgName . Map.elems . fst $ buildImageMap atom repo
      names ConstTrue `shouldMatchList` ["d_01-03", "d_03-04"]
      -- Each composite image is found as itself, and no component.
      names (iso 100) `shouldMatchList` ["d_01-03", "d_03-04"]
      names (iso 300) `shouldBe` []
    it "tests a composite image itself, for a negated search too" $ \config -> do
      -- The composite image has no ISO value, whatever its hidden
      -- components have.
      found config (Iso OpNa) `shouldBe` ["d_01-03"]
      found config (Not (Iso OpNa)) `shouldBe` ["d_02"]
    it "finds by shape the pictures that it looks at, each by its own shape" $ \config -> do
      -- Two landscapes, and the portrait made of them. In the second
      -- folder, d_02 has its own output, so it is shown too.
      let sizedExif w h = Right def { exifWidth = Just w, exifHeight = Just h }
          cache = Map.fromList
            [ ("d_01.nef", sizedExif 600 400), ("d_02.nef", sizedExif 600 400)
            , ("d_02.jpg", sizedExif 300 200), ("d_01-02.jpg", sizedExif 600 750) ]
          hiding = compositeFolderWith cache config
                     [[("d_01.nef", 10), ("d_02.nef", 10)]] [[("d_01-02.jpg", 50)]]
          showing = compositeFolderWith cache config
                      [[("d_01.nef", 10), ("d_02.nef", 10)]]
                      [[("d_01-02.jpg", 50), ("d_02.jpg", 5)]]
          found' dir atom =
            map imgName . Map.elems . fst $ buildImageMap atom (testRepo [dir])
          names dir = found' dir . Shape . Just
      names hiding ShapePortrait `shouldBe` ["d_01-02"]
      names hiding ShapeLandscape `shouldBe` []
      names showing ShapePortrait `shouldBe` ["d_01-02"]
      names showing ShapeLandscape `shouldBe` ["d_02"]
      -- The negation finds the other pictures that the search looks
      -- at. The composite image is not shown in the place of its
      -- hidden components.
      found' hiding (Not (Shape (Just ShapePortrait))) `shouldBe` []
      found' showing (Not (Shape (Just ShapePortrait))) `shouldBe` ["d_02"]
      -- A hidden component has a shape, which a search about the
      -- files finds, and which the folder's statistics count.
      found' hiding (All [Shape (Just ShapeLandscape), FileName (OpFuzzy (makeFuzzy "d_"))])
        `shouldMatchList` ["d_01", "d_02"]
      folderSearchFunction (Shape (Just ShapeLandscape)) hiding `shouldBe` True
    it "finds by role the images that it looks at, so no hidden component" $ \config -> do
      -- d_01 and d_03 are hidden, d_02 has its own output, x is plain.
      let repo = testRepo
            [ compositeFolder config
                [[("d_01.nef", 10), ("d_02.nef", 10), ("d_03.nef", 10), ("x.nef", 10)]]
                [[("d_01-03.jpg", 50), ("d_02.jpg", 5)]] ]
          shown atom = map imgName . Map.elems . fst $ buildImageMap atom repo
      shown (Role CompositeRole) `shouldBe` ["d_01-03"]
      shown (Role ComponentRole) `shouldBe` ["d_02"]
      shown (Role PlainRole) `shouldBe` ["x"]
      -- The negation is exact: the other pictures that browsing shows.
      shown (Not (Role CompositeRole)) `shouldMatchList` ["d_02", "x"]
      shown (Not (Role ComponentRole)) `shouldMatchList` ["d_01-03", "x"]
      shown (Not (Role PlainRole)) `shouldMatchList` ["d_01-03", "d_02"]
      -- A role doesn't make a search one about the files.
      forM_ [minBound .. maxBound] $ \role ->
        atomIsAboutFiles (Role role) `shouldBe` False
      -- A search that is about the files looks at the hidden ones too.
      shown (All [Role ComponentRole, FileName (OpFuzzy (makeFuzzy "d_"))])
        `shouldMatchList` ["d_01", "d_02", "d_03"]
      -- The list counts every image, so also the hidden components,
      -- and each of its rows has a note.
      [ (key, name, images) | (key, name, _, images) <- getAtoms TRole repo ]
        `shouldBe` [ (Just "plain", Just "plain", 1)
                   , (Just "composite", Just "composite", 1)
                   , (Just "component", Just "component", 3) ]
      [ note | (_, _, note, _) <- getAtoms TRole repo ]
        `shouldSatisfy` notElem ""
    it "shows the hidden components found by a search about the files" $ \config -> do
      found config (FileName (OpEqual "d_01")) `shouldBe` ["d_01"]
      found config (Any [FileName (OpEqual "d_01"), FileName (OpEqual "d_03")])
        `shouldMatchList` ["d_01", "d_03"]
      -- Also when combined with other atoms, or negated.
      found config (All [iso 100, FileName (OpEqual "d_01")]) `shouldBe` ["d_01"]
      found config (Not (FileName (OpEqual "d_01-03")))
        `shouldMatchList` ["d_01", "d_02", "d_03"]
      -- A problem is about the files too. Here, the outputs have no
      -- exif (they aren't in the cache), a problem: only the hidden
      -- components have none.
      found config (Problem OpMissing) `shouldMatchList` ["d_01", "d_03"]
    it "shows the hidden components by the search as it was asked" $ \config ->
      -- An alternative about the files that finds nothing still makes
      -- the search one about the files.
      found config (Any [iso 100, FileName (OpEqual "d_09")]) `shouldBe` ["d_01"]
    it "hides the components of a composite image without an output yet" $ \config -> do
      -- The composite image is only a sidecar: it still hides its
      -- components, and is shown itself.
      let repo = testRepo [compositeFolder config
                             [[("d_01.nef", 10), ("d_02.nef", 10)]]
                             [[("d_01-02.xmp", 1)]]]
      map imgName (Map.elems . fst $ buildImageMap ConstTrue repo) `shouldBe` ["d_01-02"]
  describe "atomIsAboutFiles" $ do
    it "is true for searches naming files, or their problems" $ do
      atomIsAboutFiles (FileName (OpEqual "a")) `shouldBe` True
      atomIsAboutFiles (Problem OpMissing) `shouldBe` True
      atomIsAboutFiles (Not (Problem (OpEqual "x"))) `shouldBe` True
      atomIsAboutFiles (All [Year (OpEq 2024), FileName (OpEqual "a")]) `shouldBe` True
    it "is false for other searches" $ do
      atomIsAboutFiles ConstTrue `shouldBe` False
      atomIsAboutFiles (Iso (OpEq (isoAt 100))) `shouldBe` False
      atomIsAboutFiles (Any [Year (OpEq 2024), Folder (OpEqual "f")]) `shouldBe` False
  describe "folderSearchSteps and imageSearchSteps" $ do
    let year = Year . OpEq
        country = Country . OpEqual
        person = Person . OpEqual
        step :: Integer -> Atom -> Maybe SearchStep
        step y a = Just (SearchStep (tshow y) a)
        years prev next = Just (SearchSteps (atomTypeDescriptions TYear) prev next)
        -- The countries' folders, each of the year of its pictures;
        -- the last has no pictures, only a year of its own.
        repo = yearsRepo
          [ (2014, [(2014, "Chile")]), (2015, [(2015, "Chile")])
          , (2017, [(2017, "Peru")]), (2019, [(2019, "Chile")])
          , (2012, []) ]
    it "steps a year to the nearest years with results" $ do
      folderSearchSteps repo (year 2015) `shouldBe`
        years (step 2014 (year 2014)) (step 2017 (year 2017))
      imageSearchSteps repo (year 2015) `shouldBe`
        years (step 2014 (year 2014)) (step 2017 (year 2017))
    it "steps from a year without results, and stops at the ends" $ do
      folderSearchSteps repo (year 2016) `shouldBe`
        years (step 2015 (year 2015)) (step 2017 (year 2017))
      folderSearchSteps repo (year 2019) `shouldBe`
        years (step 2017 (year 2017)) Nothing
      folderSearchSteps repo (year 2030) `shouldBe`
        years (step 2019 (year 2019)) Nothing
    it "counts the year of a folder for folders, not for pictures" $ do
      folderSearchSteps repo (year 2014) `shouldBe`
        years (step 2012 (year 2012)) (step 2015 (year 2015))
      imageSearchSteps repo (year 2014) `shouldBe`
        years Nothing (step 2015 (year 2015))
    it "keeps the other terms, and skips the years they find nothing in" $ do
      let inChile y = All [country "Chile", year y]
      folderSearchSteps repo (inChile 2015) `shouldBe`
        years (step 2014 (inChile 2014)) (step 2019 (inChile 2019))
      imageSearchSteps repo (inChile 2015) `shouldBe`
        years (step 2014 (inChile 2014)) (step 2019 (inChile 2019))
      -- Another year term, which doesn't step.
      let laterThan y = All [year y, Year (OpGt 2014)]
      folderSearchSteps repo (laterThan 2017) `shouldBe`
        years (step 2015 (laterThan 2015)) (step 2019 (laterThan 2019))
    it "leads to the search's terms as one list, in their order" $ do
      let chile = country "Chile"
          later = Year (OpGt 2013)
          -- A step to 2014 and to 2019, as these searches.
          steps to = years (step 2014 (to 2014)) (step 2019 (to 2019))
      folderSearchSteps repo (All [chile, year 2015, later]) `shouldBe`
        steps (\y -> All [chile, year y, later])
      folderSearchSteps repo (All [chile, All [later, year 2015]]) `shouldBe`
        steps (\y -> All [chile, later, year y])
      folderSearchSteps repo (All [All [year 2015, chile], later]) `shouldBe`
        steps (\y -> All [year y, chile, later])
    it "goes by what the search finds, folders or pictures" $ do
      -- A folder with pictures of Ann and of Bob, of different years:
      -- the folder has both people, but no picture has both.
      let mixed = yearsDir "mixed" 2016
            [ withDate 2016 6 1 def { exifPeople = Set.singleton (mkSym "Ann") }
            , withDate 2018 6 1 def { exifPeople = Set.singleton (mkSym "Bob") } ]
          ann y = All [year y, person "Ann"]
      folderSearchSteps (testRepo [mixed]) (ann 2017) `shouldBe`
        years (step 2016 (ann 2016)) (step 2018 (ann 2018))
      imageSearchSteps (testRepo [mixed]) (ann 2017) `shouldBe`
        years (step 2016 (ann 2016)) Nothing
    it "has no steps without exactly one year to step" $
      forM_ [ ConstTrue, country "Chile", Year (OpGt 2015), Year OpNa
            , Any [year 2015, year 2017], Not (year 2015)
            , Any [year 2015], All [year 2015, year 2017]
            , All [year 2015, All [country "Chile", year 2015]] ] $ \atom -> do
        (atom, folderSearchSteps repo atom) `shouldBe` (atom, Nothing)
        (atom, imageSearchSteps repo atom) `shouldBe` (atom, Nothing)
    it "has no steps for pictures of a search that can't find them" $ do
      let atom = All [year 2015, Event OpMissing]
      folderSearchSteps repo atom `shouldSatisfy` isJust
      imageSearchSteps repo atom `shouldBe` Nothing
    prop "steps to the nearest years that the whole search finds something in" $
      forAll genYearsDirs $ \dirs ->
      forAll (chooseEnum (2008, 2017)) $ \y ->
      forAll (elements [Nothing, Just "Chile", Just "Peru"]) $ \c ->
        let repo' = yearsRepo dirs
            search y' = maybe (year y') (\name -> All [year y', country name]) c
            expected finds =
              let found = filter (finds . search) [2007 .. 2018]
                  stepTo y' = SearchStep (tshow y') (search y')
              in years (stepTo <$> lastMay (filter (< y) found))
                       (stepTo <$> headMay (filter (> y) found))
            findsFolders a = not . null $ buildFolderMap a repo'
            findsImages a = not . null . fst $ buildImageMap a repo'
        in (folderSearchSteps repo' (search y), imageSearchSteps repo' (search y))
             `shouldBe` (expected findsFolders, expected findsImages)
    prop "does so for any library, and any rest of the search" $
      forAll genPicturesDirs $ \dirs ->
      forAll (chooseEnum (1985, 2035)) $ \y ->
      forAll (genRest 3) $ \rest ->
      forAll (chooseEnum (0, 2 :: Int)) $ \placing ->
        let repo' = picturesRepo dirs
            -- Where the year term is.
            place t = case placing of
              0 -> All [t, rest]
              1 -> All [rest, t]
              _ -> All [rest, All [ConstTrue, t]]
            search = place . year
            folders a = Map.keys (buildFolderMap a repo')
            images a = Map.keys . fst $ buildImageMap a repo'
            -- A step, by the year it names and by what its search
            -- finds: its terms come as one list, so it is not the
            -- search above, but it must find the same.
            -- It is asked as the page writes it in its link, and
            -- reads it again.
            target s = ( stepLabel s
                       , results <$> readSearch (writeSearch (stepSearch s)) )
            results a = (folders a, images a)
            targets = fmap (\s -> (target <$> stepsPrev s, target <$> stepsNext s))
            expected finds =
              let found = filter (finds . search) [1980 .. 2040]
                  to y' = (tshow y', Right (results (search y')))
              in Just ( to <$> lastMay (filter (< y) found)
                      , to <$> headMay (filter (> y) found) )
        in ( targets (folderSearchSteps repo' (search y))
           , targets (imageSearchSteps repo' (search y)) )
             `shouldBe` ( expected (not . null . folders)
                        , if atomFindsFiles (search y)
                            then expected (not . null . images) else Nothing )

  describe "the steps of a search by event" $ do
    let event = Event . OpEqual
        step :: ShortText -> Atom -> Maybe SearchStep
        step name a = Just (SearchStep (TS.toText name) a)
        events prev next = Just (SearchSteps (atomTypeDescriptions TEvent) prev next)
        -- An event of two folders, the later one first by name. By
        -- name, Rome would be the last.
        repo = testRepo
          [ eventDir "a" (2019, 5, 1) GetawayEvent "Rome"
          , eventDir "b" (2020, 8, 1) BirthdayEvent "Ann's birthday"
          , eventDir "c" (2019, 8, 1) BirthdayEvent "Ann's birthday"
          , eventDir "d" (2019, 11, 1) BirthdayEvent "Bob's birthday"
          , eventDir "e" (2021, 1, 1) GenericEvent "Picnic"
          , createTestPicDir "f" ]
    it "steps an event to the nearest events by when they start" $ do
      folderSearchSteps repo (event "Rome") `shouldBe`
        events Nothing (step "Ann's birthday" (event "Ann's birthday"))
      folderSearchSteps repo (event "Ann's birthday") `shouldBe`
        events (step "Rome" (event "Rome")) (step "Bob's birthday" (event "Bob's birthday"))
      folderSearchSteps repo (event "Bob's birthday") `shouldBe`
        events (step "Ann's birthday" (event "Ann's birthday")) (step "Picnic" (event "Picnic"))
    it "starts an event with its earliest folder, whatever its other folders" $ do
      let repo' = testRepo
            [ eventDir "a" (2019, 9, 1) GenericEvent "Fair"
            , eventDir "b" (2019, 6, 1) GenericEvent "Fair"
            , eventDir "c" (2019, 5, 1) GenericEvent "Hike"
            , eventDir "d" (2019, 7, 1) GenericEvent "Walk"
            , eventDir "e" (2019, 8, 1) GenericEvent "Hike" ]
      -- The earliest folder of the fair is its last by name, that of
      -- the hike its first.
      folderSearchSteps repo' (event "Fair") `shouldBe`
        events (step "Hike" (event "Hike")) (step "Walk" (event "Walk"))
    it "orders the events of a day by name" $ do
      -- By their folders' names, Zoo would be the first and Arch the
      -- last.
      let repo' = testRepo
            [ eventDir "a" (2019, 5, 1) GenericEvent "Zoo"
            , eventDir "b" (2019, 5, 1) GenericEvent "Lake"
            , eventDir "c" (2019, 5, 1) GenericEvent "Hill"
            , eventDir "d" (2019, 5, 1) GenericEvent "Arch" ]
      folderSearchSteps repo' (event "Hill") `shouldBe`
        events (step "Arch" (event "Arch")) (step "Lake" (event "Lake"))
      folderSearchSteps repo' (event "Lake") `shouldBe`
        events (step "Hill" (event "Hill")) (step "Zoo" (event "Zoo"))
    it "leads to searches that are read back from their text" $
      -- The names of these events have to be quoted.
      forM_ ["Rome", "Ann's birthday", "Bob's birthday", "Picnic"] $ \name ->
        forM_ (folderSearchSteps repo (event name)) $ \steps ->
          forM_ (catMaybes [stepsPrev steps, stepsNext steps]) $ \s ->
            readSearch (writeSearch (stepSearch s))
              `shouldBe` Right (stepSearch s)
    it "keeps the other terms, such as the kind" $ do
      let birthday name = All [EventKind (KindIs BirthdayEvent), event name]
      folderSearchSteps repo (birthday "Ann's birthday") `shouldBe`
        events Nothing (step "Bob's birthday" (birthday "Bob's birthday"))
      folderSearchSteps repo (birthday "Bob's birthday") `shouldBe`
        events (step "Ann's birthday" (birthday "Ann's birthday")) Nothing
    it "looks for an event in all its folders" $ do
      -- Only the last folder of each event is a birthday.
      let birthday name = All [EventKind (KindIs BirthdayEvent), event name]
          repo' = testRepo
            [ eventDir "a" (2019, 5, 1) GetawayEvent "Hike"
            , eventDir "b" (2019, 5, 2) GenericEvent "Hike"
            , eventDir "c" (2019, 5, 3) BirthdayEvent "Hike"
            , eventDir "d" (2019, 6, 1) GetawayEvent "Walk"
            , eventDir "e" (2019, 6, 2) GenericEvent "Walk"
            , eventDir "f" (2019, 6, 3) BirthdayEvent "Walk" ]
      folderSearchSteps repo' (birthday "Hike") `shouldBe`
        events Nothing (step "Walk" (birthday "Walk"))
      folderSearchSteps repo' (birthday "Walk") `shouldBe`
        events (step "Hike" (birthday "Hike")) Nothing
    it "steps nothing but the whole name of an event that some folder declares" $
      -- Not a name that no folder declares; not a part of a name, even
      -- one that finds one event or that is a whole name; not the
      -- folders without an event; not a name that the search excludes.
      forM_ [ event "Ann", Event (OpFuzzy (makeFuzzy "birthday"))
            , Event (OpFuzzy (makeFuzzy "rom")), Event (OpFuzzy (makeFuzzy "Rome"))
            , Event OpMissing, Not (event "Rome") ] $ \atom ->
        (atom, folderSearchSteps repo atom) `shouldBe` (atom, Nothing)
    it "doesn't step the pictures, which an event doesn't find" $
      imageSearchSteps repo (event "Rome") `shouldBe` Nothing
    it "has no steps for a year and an event, or for two events, which both step" $ do
      folderSearchSteps repo (All [Year (OpEq 2019), event "Rome"]) `shouldBe` Nothing
      folderSearchSteps repo (All [event "Picnic", event "Rome"]) `shouldBe` Nothing
    it "doesn't count a name that no folder declares as a second term" $
      -- So the year steps.
      fmap stepsWhat (folderSearchSteps repo (All [Year (OpEq 2019), event "Ann"]))
        `shouldBe` Just (atomTypeDescriptions TYear)
    prop "steps to the nearest events with which the whole search finds a folder" $
      forAll genEventDirs $ \dirs ->
      forAll (elements eventWords) $ \name ->
      forAll genEventRest $ \rest ->
        let repo' = testRepo
              [ (createTestPicDir (TS.fromText ("d" <> tshow i)))
                  { pdEvent = curation
                  , pdDate = fromGregorian 2020 1 d }
              | (i, (curation, d)) <- zip [1 :: Int ..] dirs ]
            terms = rest ++ [event name]
            -- The days of the folders that declare an event.
            days n = [ pdDate dir | dir <- Map.elems (repoDirs repo')
                                   , declaredName dir == Just n ]
            declaredName = fmap Types.eventName . taggedEvent . pdEvent
            -- An event's place: by its earliest day, then by its name.
            -- (An event found is declared by some folder, so it has a
            -- day.)
            place n = (minimumMay (days n), n)
            -- The events that step: those that a term names whole,
            -- and that some folder declares.
            stepping = List.nub [ n | Event (OpEqual n) <- terms, not (null (days n)) ]
            -- The search with another event in the place of one.
            search from to =
              allAtom [ if term == event from then event to else term | term <- terms ]
            expected = case stepping of
              [from] ->
                let found = sortOn place [ n | n <- eventWords
                                             , not . null $ buildFolderMap (search from n) repo' ]
                    stepTo n = SearchStep (TS.toText n) (search from n)
                in events (stepTo <$> lastMay (filter ((< place from) . place) found))
                          (stepTo <$> headMay (filter ((> place from) . place) found))
              -- No event steps, or it is not clear which one.
              _ -> Nothing
        in folderSearchSteps repo' (allAtom terms) `shouldBe` expected

-- | A folder that declares an event, and that starts on the given
-- day.
eventDir :: ShortText -> (Integer, Int, Int) -> EventKind -> ShortText -> PicDir
eventDir name (y, m, d) kind event =
  (createTestPicDir name)
    { pdEvent = Tagged "c.yaml" (Types.Event kind event [])
    , pdYear = y
    , pdEndYear = y
    , pdDate = fromGregorian y m d }

-- | What the folders of a library say about their events (see
-- 'genEventCuration'), each with the day of January of its date: few,
-- so that events start on the same day.
genEventDirs :: Gen [(EventCuration, Int)]
genEventDirs =
  listOf $ (,) <$> genEventCuration <*> chooseEnum (1, 4)

-- | The rest of a search, besides the name of an event: a few terms
-- about events, among them names of events, the same one or others.
genEventRest :: Gen [Atom]
genEventRest = resize 3 . listOf $ oneof
  [ EventKind <$> elements kindOps
  , Not . EventKind <$> elements kindOps
  , Event . OpEqual <$> elements eventWords
  , Event . OpFuzzy . makeFuzzy <$> elements ["n", "o", "e"]
  , Not . Event . OpEqual <$> elements eventWords
  , Any <$> listOf (Event . OpEqual <$> elements eventWords) ]

-- | A folder of zero to six pictures of the years 2019 to 2021, one in
-- four without a date, with a year of its own between 2018 and 2022
-- (see 'yearsDir'): folders often span the three years, with or
-- without a picture of the middle one.
genYearsFolder :: Gen PicDir
genYearsFolder = do
  own <- choose (2018, 2022)
  pictures <- choose (0, 6)
  exifs <- vectorOf pictures $ frequency
    [ (1, pure def)
    , (3, (\y -> withDate y 6 1 def) <$> choose (2019, 2021)) ]
  return (yearsDir "f" own exifs)

-- | A folder of the given pictures, by their exif data, finished as
-- the scan finishes it, and with the given year of its own: its name
-- is the given one after the first day of that year, which is the
-- folder's year when none of its pictures has a date (else the year
-- of the earliest).
yearsDir :: ShortText -> Integer -> [Exif] -> PicDir
yearsDir name dirYear exifs =
  finishFolder (createTestPicDir dated)
    { pdImages = Map.fromList [ (imgName img, img) | img <- imgs ] }
  where
    dated = TS.fromText (tshow dirYear <> "-01-01 ") <> name
    imgs = [ mkImg (tshow i <> ".jpg") dated exif
           | (i, exif) <- zip [1 :: Int ..] exifs ]

-- | Folders named after a day of the given year, which is their year
-- only when they have no pictures, with pictures of the given years
-- and countries (see 'yearsDir').
yearsRepo :: [(Integer, [(Integer, Text)])] -> Repository
yearsRepo dirs =
  picturesRepo [ (dirYear, [ (Just y, Just c) | (y, c) <- pics ])
               | (dirYear, pics) <- dirs ]

-- | As 'yearsRepo', with pictures that may have no date or no
-- country.
picturesRepo :: [(Integer, [(Maybe Integer, Maybe Text)])] -> Repository
picturesRepo dirs = testRepo
  [ yearsDir (TS.fromText ("d" <> tshow i)) dirYear
      [ maybe id (\y' -> withDate y' 6 1) y def { exifCountry = mkSym <$> c }
      | (y, c) <- pics ]
  | (i, (dirYear, pics)) <- zip [1 :: Int ..] dirs ]

-- | What 'picturesRepo' builds from, in general: folders named after
-- a day of a year, which is their year when none of their pictures has
-- a date, and pictures of any year in a wide range or none, in a
-- country or none.
genPicturesDirs :: Gen [(Integer, [(Maybe Integer, Maybe Text)])]
genPicturesDirs = listOf $ do
  let maybeOf g = oneof [pure Nothing, Just <$> g]
  dirYear <- chooseEnum (1990, 2030)
  pics <- listOf $ (,) <$> maybeOf (chooseEnum (1990, 2030))
                       <*> maybeOf (elements ["Chile", "Peru", "Laos"])
  return (dirYear, pics)

-- | The rest of a search, besides a year term: any search by
-- countries and years that doesn't step (no @year=N@), with any
-- combination of its terms. Its lists are short, so that the text of
-- a search three levels deep can be read back (a search has a largest
-- size, see 'maxSearchSize').
genRest :: Int -> Gen Atom
genRest depth =
  oneof $ leaves ++ if depth <= 0 then [] else
    [ All <$> vectorOf 2 sub, Any <$> vectorOf 2 sub, Not <$> sub
    , All <$> resize 3 (listOf sub), Any <$> resize 3 (listOf sub) ]
  where
    sub = genRest (depth - 1)
    year = chooseEnum (1990, 2030)
    leaves = [ Country . OpEqual <$> elements ["Chile", "Peru", "Laos"]
             , pure (Country OpMissing)
             , Year . OpGt <$> year, Year . OpLt <$> year
             , pure (Year OpNa), pure ConstTrue ]

-- | What 'yearsRepo' builds from: a few folders, of a few years, in
-- two countries, so that years and countries repeat.
genYearsDirs :: Gen [(Integer, [(Integer, Text)])]
genYearsDirs = listOf $ do
  dirYear <- chooseEnum (2010, 2015)
  pics <- listOf $ (,) <$> chooseEnum (2010, 2015) <*> elements ["Chile", "Peru"]
  return (dirYear, pics)
