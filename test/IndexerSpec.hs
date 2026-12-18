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
{-# OPTIONS_GHC -Wno-orphans #-}

module IndexerSpec (spec) where

import           Data.Default
import           Data.Either         (isLeft, isRight)
import qualified Data.List           as List
import qualified Data.Map            as Map
import qualified Data.Set            as Set
import qualified Data.Text           as Text
import qualified Data.Text.Short     as TS
import           Data.Time.Calendar.WeekDate (toWeekDate)
import           Data.Time.LocalTime
import           Formatting          (fixed, int, sformat)
import qualified Types

import           Yesod.Core          (fromPathPiece, toPathPiece)

import           GHC.Stack           ()
import           Test.QuickCheck     (Arbitrary (..), Gen, choose,
                                      chooseEnum, conjoin, counterexample,
                                      elements, forAll, frequency, listOf,
                                      oneof, resize, sized, sublistOf,
                                      suchThat, suchThatMap, vectorOf,
                                      withMaxSuccess, (===), (==>))

import           AtomTypes
import           CanonicalSearches
import           Exif
import           Exif.EquivalentFocalLength
import           Exif.Exposure
import           Exif.MegapixelCount
import           Indexer
import           Repository
import           Repository.Build    (finishFolder, folderHint, hintMinPics)
import           SearchLanguage      (readSearch, writeSearch)
import           TestImport          hiding (Event (Event))
import           Utils.Parsing       (parseDecimal, parseReal)

instance Arbitrary FolderClass where
  arbitrary = chooseEnum (minBound, maxBound)

atomDescContains :: HasCallStack => Atom -> Text -> Expectation
atomDescContains atom str =
  str `shouldSatisfy` (`Text.isInfixOf` atomDescription atom)

missingAtomSymbols :: [Symbol]
missingAtomSymbols =
  filter (`notElem` [ TFolder, TFileName, TStatus, TFClass, TPplCnt, TKwdCnt
                    , TEventKind ])
         [minBound .. maxBound]

-- | Values to build atoms from: each symbol reads at least one.
symbolValues :: [Text]
symbolValues = [ "x", "1", "2..3", "f/2.8", "winter", "movie", "processed", "raw"
               , "none", "birthday" ]

roundTripAtom :: HasCallStack => Atom -> Expectation
roundTripAtom atom =
  parseAtomParams (atomToParams atom) `shouldBe` Right atom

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
matchesDate atom = error $ "not a search by date: " <> show atom

-- | An exif with the fields of 'genStatsExif' (from its pools) and a
-- date of 'genDateExif'.
genSearchExif :: Gen Exif
genSearchExif = do
  exif <- genStatsExif (elements statsTexts) (elements pooledReals) (elements pooledIsos)
  dated <- genDateExif pooledDay
  return exif { exifCreateDate = exifCreateDate dated }

-- | A folder of a name, of pictures with exifs of 'genSearchExif',
-- with any event.
genSearchFolder :: ShortText -> Gen PicDir
genSearchFolder name = do
  dir <- genNamedFolder name genSearchExif
  curation <- genEventCuration
  return dir { pdEvent = curation }

-- | A search of terms of most symbols, combined in any way.
genSearchAtom :: Gen Atom
genSearchAtom = genSearchOf genSearchTerm

-- | As 'genSearchAtom', but only of the terms that an address can
-- give: this leaves out a count that is missing, and the days of a
-- month before the 1st and after the 31st.
genAddressAtom :: Gen Atom
genAddressAtom = genSearchOf (genSearchTerm `suchThat` inAddress)
  where
    inAddress (PplCnt OpNa)      = False
    inAddress (KwdCnt OpNa)      = False
    inAddress (Day (MonthDay d)) = d >= 1 && d <= 31
    inAddress _                  = True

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
     , PhysicalFocalLength <$> genNumOp (svReal pooledValues) ]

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
                          , MonthDay <$> choose (0, 32) ]) ]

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

-- | Allows quick searches by all symbols.
allSymbols :: Symbol -> Bool
allSymbols = const True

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

    it "negSymbolName adds no- prefix" $ do
      negSymbolName TCountry `shouldBe` "no-country"
      negSymbolName TKeyword `shouldBe` "no-keyword"

  describe "parseAtom" $ do
    it "parses country atoms" $ do
      parseAtom "country" "Spain" `shouldBe` Just (Country (OpEqual "Spain"))
      parseAtom "country" "~Spain" `shouldBe` Just (Country (OpFuzzy (makeFuzzy "Spain")))
      parseAtom "no-country" "" `shouldBe` Just (Country OpMissing)
    it "refuses missing values for symbols which always have one" $
      forM_ (filter (`notElem` missingAtomSymbols) [minBound .. maxBound]) $ \s -> do
        buildMissingAtom s `shouldBe` Nothing
        parseAtom ("no-" <> symbolName s) "" `shouldBe` Nothing

    it "builds, for each symbol, atoms of that symbol" $ do
      let repo = testRepo []
      forM_ [minBound .. maxBound] $ \s -> do
        let name = symbolName s
            parsed = [ (v, a) | v <- symbolValues
                              , Just a <- [parseAtom name v] ]
        parsed `shouldSatisfy` (not . null)
        forM_ parsed $ \(v, a) -> do
          atomSymbols a `shouldBe` [s]
          -- A quick search for the symbol reads the same values, but
          -- matches a text value as a part (as the parameter does
          -- with ~, which no other kind of value reads).
          case genQuickSearchParams allSymbols repo (name <> ":" <> v) of
            Right (_, Just q) ->
              q `shouldBe` fromMaybe a (parseAtom name ("~" <> v))
            other -> expectationFailure $
                     "no atom for " <> show (name, v) <> ": " <> show other

    it "parses numeric atoms" $ do
      parseAtom "year" "2020" `shouldBe` Just (Year (OpEq 2020))
      parseAtom "year" "<2020" `shouldBe` Just (Year (OpLt 2020))
      parseAtom "year" ">=2020" `shouldBe` Just (Year (OpGe 2020))

    it "parses f-stop atoms" $ do
      parseAtom "f-stop" "2.8" `shouldBe` Just (FStop (OpEq (apertureAt 2.8)))
      parseAtom "f-stop" ">4" `shouldBe` Just (FStop (OpGt (apertureAt 4.0)))

    it "parses season atoms" $ do
      parseAtom "season" "winter" `shouldBe` Just (Season Winter)
      parseAtom "season" "summer" `shouldBe` Just (Season Summer)

    it "parses month atoms" $ do
      parseAtom "month" "january" `shouldBe` Just (Month January)
      parseAtom "month" "12" `shouldBe` Just (Month December)

    it "parses day atoms" $ do
      parseAtom "day" "monday" `shouldBe` Just (Day Monday)
      parseAtom "day" "weekend" `shouldBe` Just (Day Weekend)
      parseAtom "day" "1st" `shouldBe` Just (Day (MonthDay 1))
      parseAtom "day" "31" `shouldBe` Just (Day (MonthDay 31))

    it "parses flash source atoms" $ do
      parseAtom "flash-source" "none" `shouldBe` Just (FlashSrc FlashNone)
      parseAtom "flash-source" "internal" `shouldBe` Just (FlashSrc FlashInternal)
      parseAtom "flash-source" "ext" `shouldBe` Just (FlashSrc FlashExternal)

    it "parses physical focal length atoms, with or without the unit" $ do
      parseAtom "physical-focal-length" "4.3" `shouldBe` Just (PhysicalFocalLength (OpEq 4.3))
      parseAtom "physical-focal-length" "4.3mm" `shouldBe` Just (PhysicalFocalLength (OpEq 4.3))
      parseAtom "physical-focal-length" "<24mm" `shouldBe` Just (PhysicalFocalLength (OpLt 24))
      parseAtom "physical-focal-length" "4mm..6mm" `shouldBe` Just (PhysicalFocalLength (OpRange 4 6))

    it "tries the symbols that only named searches use only when named" $ do
      -- In an empty library, no atom finds anything, and the search
      -- holds all those that read the word.
      let symbolsOf w = case genQuickSearchParams allSymbols (testRepo []) w of
                          Right (_, Just q) -> atomSymbols q
                          other -> error (show other)
          numbers = [ TFStop, TShutterSpeed, TIso, TFocalLength, TPhysicalFocalLength
                    , TMegapixels, TRating, TPplCnt, TKwdCnt ]
      -- A number is tried as a date only: 2018 is a year, and not the
      -- ISO 2000 nor any other number field.
      symbolsOf "2018" `shouldSatisfy` elem TYear
      forM_ ["2018", "4.3", "24"] $ \w ->
        filter (`elem` numbers) (symbolsOf w) `shouldBe` []
      -- Named, they are tried as any other symbol (see "builds, for
      -- each symbol, atoms of that symbol").
      symbolsOf "iso:2018" `shouldBe` [TIso]
      -- Nor are the technical fields, whose values are common words.
      let technical = [ TFlashSrc, TFlashMode, TProblem, TStatus, TFClass
                      , TFileName, TType ]
      forM_ ["none", "any", "movie", "processed", "standalone", "img"] $ \w ->
        filter (`elem` technical) (symbolsOf w) `shouldBe` []

    it "parses megapixels atoms" $ do
      parseAtom "megapixels" "24.2" `shouldBe` Just (Megapixels (OpEq (mpTyped "24.2")))
      parseAtom "megapixels" ">20" `shouldBe` Just (Megapixels (OpGt (mpTyped "20")))
      parseAtom "megapixels" ">=12MP" `shouldBe` Just (Megapixels (OpGe (mpTyped "12")))
      parseAtom "megapixels" "12MP..24.2"
        `shouldBe` Just (Megapixels (OpRange (mpTyped "12") (mpTyped "24.2")))
      parseAtom "megapixels" "twelve" `shouldBe` Nothing

  describe "atomToParams" $ do
    it "converts simple atoms back to params" $ do
      atomToParams (Country (OpEqual "Spain")) `shouldBe` [("country", "Spain")]
      atomToParams (Year (OpEq 2020)) `shouldBe` [("year", "2020")]
      atomToParams (FStop (OpGt (apertureAt 2.8))) `shouldBe` [("f-stop", ">2.8")]

    it "writes each way of searching for a value in its own form" $ do
      atomToParams (Country (OpEqual "Spain")) `shouldBe` [("country", "Spain")]
      atomToParams (Country (OpFuzzy (makeFuzzy "Spa")))
        `shouldBe` [("country", "~spa")]
      atomToParams (Country OpMissing) `shouldBe` [("no-country", "")]
      atomToParams (Year (OpEq 2020)) `shouldBe` [("year", "2020")]
      atomToParams (Year (OpNe 2020)) `shouldBe` [("year", "/=2020")]
      atomToParams (Year (OpLt 2020)) `shouldBe` [("year", "<2020")]
      atomToParams (Year (OpLe 2020)) `shouldBe` [("year", "<=2020")]
      atomToParams (Year (OpGe 2020)) `shouldBe` [("year", ">=2020")]
      atomToParams (Year (OpGt 2020)) `shouldBe` [("year", ">2020")]
      atomToParams (Year (OpRange 2018 2020)) `shouldBe` [("year", "2018..2020")]
      atomToParams (Year OpNa) `shouldBe` [("no-year", "")]
      atomToParams (Type MediaUnknown) `shouldBe` [("type", "unknown")]
      atomToParams (Season SeasonUnknown) `shouldBe` [("no-season", "")]
      atomToParams (FlashSrc FlashUnknown) `shouldBe` [("no-flash-source", "")]

    it "converts combined atoms correctly" $ do
      let atom = All [Country (OpEqual "Spain"), Year (OpEq 2020)]
      atomToParams atom `shouldBe` [("country", "Spain"), ("year", "2020"), ("all", "2")]

      let atom2 = Any [Month January, Month February]
      atomToParams atom2 `shouldBe` [("month", "January"), ("month", "February"), ("any", "2")]

      atomToParams (Not (Year (OpEq 2020)))
        `shouldBe` [("year", "2020"), ("not", "")]
      atomToParams ConstTrue `shouldBe` [("all", "0")]
      atomToParams (Any []) `shouldBe` [("any", "0")]

  describe "atomDescription" $ do
    it "describes country atoms" $ do
      atomDescContains (Country (OpEqual "Spain")) "country is Spain"
      atomDescContains (Country OpMissing) "has no country information"

    it "describes person atoms" $ do
      atomDescContains (Person (OpEqual "John")) "John is in the picture"
      atomDescContains (Person (OpFuzzy (makeFuzzy "John"))) "tagged with a person named like john"

    it "describes year atoms" $ do
      atomDescContains (Year (OpEq 2020)) "taken in the year 2020"
      atomDescContains (Year (OpLt 2020)) "taken before the year 2020"

    describe "of a list of terms" $ do
      let spain = Country (OpEqual "Spain")
          john = Person (OpEqual "John")
          year = Year (OpEq 2020)
          movies = Type MediaMovie
          sunny = Keyword (OpEqual "sunny")
          desc = atomDescription
          combined = [ ("all", "and", All), ("any", "or", Any) ]

      it "joins two to four terms into a phrase" $
        forM_ combined $ \(_, word, list) -> do
          desc (list [spain, john]) `shouldBe`
            "(" <> desc spain <> " " <> word <> " " <> desc john <> ")"
          desc (list [spain, john, year]) `shouldBe`
            "(" <> desc spain <> ", " <> desc john <> " " <> word <> " " <>
            desc year <> ")"
          desc (list [spain, john, year, movies]) `shouldBe`
            "(" <> desc spain <> ", " <> desc john <> ", " <> desc year <>
            " " <> word <> " " <> desc movies <> ")"

      it "lists five terms or more under a heading" $
        forM_ combined $ \(heading, _, list) ->
          desc (list [spain, john, year, movies, sunny]) `shouldBe`
            "(" <> heading <> " of: " <>
            Text.intercalate ", " (map desc [spain, john, year, movies, sunny])
            <> ")"

      it "lists a single term, or none, under a heading too" $
        forM_ combined $ \(heading, _, list) -> do
          desc (list [spain]) `shouldBe`
            "(" <> heading <> " of: " <> desc spain <> ")"
          desc (list []) `shouldBe` "(" <> heading <> " of: )"

      it "describes a month and a day of the month as a date" $ do
        let march15 = [Month March, Day (MonthDay 15)]
        forM_ [march15, reverse march15] $ \date -> do
          desc (All date) `shouldSatisfy` ("March 15th" `Text.isInfixOf`)
          desc (All date) `shouldNotSatisfy` (" and " `Text.isInfixOf`)
        -- As is the search read back from its address.
        (desc <$> parseAtomParams (atomToParams (All march15)))
          `shouldBe` Right (desc (All march15))
        -- Alternatives are no date, nor are three terms.
        forM_ [Any march15, All (spain : march15), All (march15 ++ [spain])] $
          \atom -> desc atom `shouldNotSatisfy` ("March 15th" `Text.isInfixOf`)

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
        let atoms = mapMaybe (parseAtom (symbolName s)) symbolValues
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
                   , (folders library left, images library left)
                       === (folders library atom, images library atom)
                   , counterexample "not canonical" (isCanonical left) ]
    prop "gives a search in the canonical form" $
      forAll genLibrary $ \library ->
      forAll genCanonical $ \atom ->
        foundAlternatives library atom `shouldSatisfy` isCanonical


  describe "parseAtomParams" $ do
    it "parses simple atom params" $ do
      parseAtomParams [("country", "Spain")] `shouldBe` Right (Country (OpEqual "Spain"))
      parseAtomParams [("year", "2020")] `shouldBe` Right (Year (OpEq 2020))

    it "parses multiple atom params" $ do
      let params = [("country", "Spain"), ("year", "2020"), ("and", "")]
      parseAtomParams params `shouldBe`
        Right (All [Country (OpEqual "Spain"), Year (OpEq 2020)])

    it "returns an error for too many params" $ do
      let tooManyParams = replicate 51 ("country", "Spain")
      case parseAtomParams tooManyParams of
        Left err -> err `shouldSatisfy` ("Too many search parameters" `Text.isInfixOf`)
        Right _ -> expectationFailure "Should have returned an error for too many params"

  describe "parseAtomListParams" $ do
    it "parses a list of atoms, in order" $ do
      let atoms = [ Country (OpEqual "Spain")
                  , Not (City (OpFuzzy (makeFuzzy "x")))
                  , Month February
                  ]
      parseAtomListParams (concatMap atomToParams atoms) `shouldBe` Right atoms
    it "parses no params as no atoms" $
      parseAtomListParams [] `shouldBe` Right []
    it "returns an error for invalid or too many params" $ do
      parseAtomListParams [("year", "x")] `shouldSatisfy` isLeft
      parseAtomListParams (replicate 51 ("country", "Spain")) `shouldSatisfy` isLeft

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

  describe "parseString and numParser" $ do
    it "parses fuzzy strings" $ do
      parseString "~test" `shouldBe` Just (OpFuzzy (makeFuzzy "test"))

    it "parses normal strings" $ do
      parseString "test" `shouldBe` Just (OpEqual "test")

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

  describe "parseAtom coverage" $ do
    it "parses every remaining atom kind" $ do
      parseAtom "province" "Andalusia" `shouldBe` Just (Province (OpEqual "Andalusia"))
      parseAtom "city" "Seville" `shouldBe` Just (City (OpEqual "Seville"))
      parseAtom "location" "Alcazar" `shouldBe` Just (Location (OpEqual "Alcazar"))
      parseAtom "person" "John" `shouldBe` Just (Person (OpEqual "John"))
      parseAtom "keyword" "travel" `shouldBe` Just (Keyword (OpEqual "travel"))
      parseAtom "title" "Summer" `shouldBe` Just (Title (OpEqual "Summer"))
      parseAtom "caption" "A day" `shouldBe` Just (Caption (OpEqual "A day"))
      parseAtom "camera" "Nikon" `shouldBe` Just (Camera (OpEqual "Nikon"))
      parseAtom "lens" "Summicron" `shouldBe` Just (Lens (OpEqual "Summicron"))
      parseAtom "shutter-speed" "1/250s" `shouldBe` Just (ShutterSpeed (OpEq (shutterAt 0.004)))
      parseAtom "iso" "200" `shouldBe` Just (Iso (OpEq (isoAt 200)))
      parseAtom "focal-length" "50" `shouldBe` Just (FocalLength (OpEq (focalAt 50)))
      parseAtom "focal-length" "50mm" `shouldBe` Just (FocalLength (OpEq (focalAt 50)))
      parseAtom "focal-length" "49.6" `shouldBe` Just (FocalLength (OpEq (focalAt 50)))
      parseAtom "problem" "exif: truncated" `shouldBe` Just (Problem (OpEqual "exif: truncated"))
      parseAtom "type" "image" `shouldBe` Just (Type MediaImage)
      parseAtom "type" "movie" `shouldBe` Just (Type MediaMovie)
      parseAtom "type" "unknown" `shouldBe` Just (Type MediaUnknown)
      parseAtom "folder" "spain" `shouldBe` Just (Folder (OpEqual "spain"))
      parseAtom "filename" "rich.jpg" `shouldBe` Just (FileName (OpEqual "rich.jpg"))
      parseAtom "status" "standalone" `shouldBe` Just (Status ImageStandalone)
      parseAtom "status" "orphaned" `shouldBe` Just (Status ImageOrphaned)
      parseAtom "status" "unprocessed" `shouldBe` Just (Status ImageUnprocessed)
      parseAtom "status" "processed" `shouldBe` Just (Status ImageProcessed)
      parseAtom "folder-class" "empty" `shouldBe` Just (FClass FolderEmpty)
      parseAtom "folder-class" "mixed" `shouldBe` Just (FClass FolderMixed)
      parseAtom "rating" "4" `shouldBe` Just (Rating (OpEq 4))
      parseAtom "people-count" "2" `shouldBe` Just (PplCnt (OpEq 2))
      parseAtom "keyword-count" "2" `shouldBe` Just (KwdCnt (OpEq 2))
      parseAtom "flash-mode" "On" `shouldBe` Just (FlashMode (OpEqual "On"))
      parseAtom "event" "John" `shouldBe` Just (Event (OpEqual "John"))
      parseAtom "kind" "birthday" `shouldBe` Just (EventKind (KindIs BirthdayEvent))
      parseAtom "kind" "occasion" `shouldBe` Just (EventKind (KindIs GenericEvent))
      parseAtom "kind" "trip" `shouldBe` Just (EventKind (KindIn TripCategory))
      parseAtom "flash-source" "any" `shouldBe` Just (FlashSrc FlashAny)
      parseAtom "flash-source" "int" `shouldBe` Just (FlashSrc FlashInternal)

    it "parses no- atoms for every supported symbol" $
      forM_ missingAtomSymbols $ \s -> do
        buildMissingAtom s `shouldSatisfy` isJust
        parseAtom ("no-" <> symbolName s) "" `shouldBe` buildMissingAtom s

    it "writes the atom of a missing value as a no- parameter" $
      forM_ missingAtomSymbols $ \s ->
        (atomToParams <$> buildMissingAtom s) `shouldBe`
          -- A missing type is a value of its own.
          Just [if s == TType then ("type", "unknown")
                else (negSymbolName s, "")]

    it "rejects unknown symbols and invalid values" $ do
      parseAtom "nonesuch" "x" `shouldBe` Nothing
      parseAtom "year" "nope" `shouldBe` Nothing
      parseAtom "type" "photo" `shouldBe` Nothing
      parseSymbol "nonesuch" `shouldBe` Nothing
      fromPathPiece "nonesuch" `shouldBe` (Nothing :: Maybe Symbol)

    it "doesn't read the former atoms of the kinds of events" $
      forM_ [ "generic-event", "birthday", "getaway", "grand-vacation"
            , "vacation", "work-trip" ] $ \name -> do
        parseSymbol name `shouldBe` Nothing
        parseAtom name "John" `shouldBe` Nothing
        parseAtom ("no-" <> name) "" `shouldBe` Nothing
        parseAtomParams [(name, "John")] `shouldSatisfy` isLeft
    it "writes a kind in an address as its keyword, and reads it back" $ do
      atomToParams (EventKind (KindIs WorkTripEvent)) `shouldBe` [("kind", "work-trip")]
      forM_ [minBound .. maxBound] $ \kind -> do
        atomToParams (EventKind (KindIs kind)) `shouldBe` [("kind", eventKindKeyword kind)]
        roundTripAtom (EventKind (KindIs kind))
    it "reads a kind that kept its name as addresses spelled it before" $
      parseAtomParams [("kind", "worktrip")] `shouldBe` Right (EventKind (KindIs WorkTripEvent))
    it "writes a category in an address as its keyword, and reads it back as the category" $ do
      -- A category stays one value: it is not read as its kinds.
      atomToParams (EventKind (KindIn TripCategory)) `shouldBe` [("kind", "trip")]
      parseAtomParams [("kind", "trip")] `shouldBe` Right (EventKind (KindIn TripCategory))
      parseAtomParams [("kind", "yearly")] `shouldBe` Right (EventKind (KindIn YearlyCategory))
    it "writes each value of the kind atom in an address as its keyword, and reads it back" $
      forM_ kindOps $ \op -> do
        atomToParams (EventKind op) `shouldBe` [("kind", kindOpKeyword op)]
        roundTripAtom (EventKind op)
    prop "reads a kind or a category from an address however its keyword is spelled" $
      forAll (elements kindOps) $ \op ->
        forAll (genKeywordSpelling (kindOpKeyword op)) $ \spelling ->
          parseAtomParams [("kind", spelling)] `shouldBe` Right (EventKind op)
    it "reads no kind from another word, from a keyword of before, nor from the keyword of a folder without an event" $
      forM_ [ "trips", "year", "noevent", "", "generic", "grand-vacation", "grandvacation"
            , dayToDayKeyword ] $ \word -> do
        parseAtom "kind" word `shouldBe` Nothing
        parseAtomParams [("kind", word)] `shouldSatisfy` isLeft
    it "reads the atom of the kinds as kind, and not by its former name" $ do
      symbolName TEventKind `shouldBe` "kind"
      parseSymbol "kind" `shouldBe` Just TEventKind
      atomToParams (EventKind (KindIs BirthdayEvent)) `shouldBe` [("kind", "birthday")]
      parseSymbol "event-kind" `shouldBe` Nothing
      parseAtom "event-kind" "birthday" `shouldBe` Nothing
      parseAtomParams [("event-kind", "birthday")] `shouldSatisfy` isLeft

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
      parseAtom "year" "2010..2015" `shouldBe` Just (Year (OpRange 2010 2015))
      atomToParams (Year (OpRange 2010 2015)) `shouldBe` [("year", "2010..2015")]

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

  describe "parseAtomParams combinators" $ do
    it "parses not, and, or" $ do
      parseAtomParams [("country", "Spain"), ("not", "")]
        `shouldBe` Right (Not (Country (OpEqual "Spain")))
      parseAtomParams [("country", "Spain"), ("not", ""), ("not", "")]
        `shouldBe` Right (Country (OpEqual "Spain"))
      parseAtomParams [("month", "January"), ("month", "February"), ("or", "")]
        `shouldBe` Right (Any [Month January, Month February])

    it "reads and, or as all and any of two" $ do
      let three = [("country", "A"), ("city", "B"), ("year", "2020")]
      forM_ [("and", "all", All), ("or", "any", Any)] $ \(short, long, list) -> do
        -- Under a not, which keeps the list of two as it is (an 'All'
        -- of two would be merged into the one of the whole search).
        let parsed = parseAtomParams (three ++ [(short, ""), ("not", "")])
        parsed `shouldBe` parseAtomParams (three ++ [(long, "2"), ("not", "")])
        -- Only the last two terms are combined, not all three.
        parsed `shouldBe`
          Right (All [ Country (OpEqual "A")
                     , Not (list [City (OpEqual "B"), Year (OpEq 2020)]) ])
        -- A term combined with itself is that term.
        parseAtomParams [("city", "B"), ("city", "B"), (short, "")]
          `shouldBe` Right (City (OpEqual "B"))

    it "parses all/any and ConstTrue" $ do
      parseAtomParams [] `shouldBe` Right ConstTrue
      parseAtomParams [("all", "0")] `shouldBe` Right ConstTrue
      parseAtomParams [("any", "0")] `shouldBe` Right (Any [])
      let three = [("country", "A"), ("city", "B"), ("year", "2020")]
          terms = [Country (OpEqual "A"), City (OpEqual "B"), Year (OpEq 2020)]
      -- The terms stay in the order of their parameters.
      parseAtomParams (three ++ [("all", "3")]) `shouldBe` Right (All terms)
      parseAtomParams (three ++ [("any", "3")]) `shouldBe` Right (Any terms)
      parseAtomParams three `shouldBe` Right (All terms)
      parseAtomParams [("country", "A"), ("any", "1")]
        `shouldBe` Right (Country (OpEqual "A"))
      parseAtomParams [("country", "A"), ("city", "B"), ("any", "2")]
        `shouldBe` Right (Any [Country (OpEqual "A"), City (OpEqual "B")])
      parseAtomParams [("country", "A"), ("city", "B"), ("all", "2")]
        `shouldBe` Right (All [Country (OpEqual "A"), City (OpEqual "B")])

    it "returns errors for invalid RPN" $ do
      parseAtomParams [("bogus", "x")] `shouldBeLeftWithMessage` "Failed to parse the atom"
      parseAtomParams [("all", "2")] `shouldBeLeftWithMessage` "Failed to pop"
      parseAtomParams [("any", "3")] `shouldBeLeftWithMessage` "Failed to pop"
      -- The short forms fail as the forms they stand for.
      parseAtomParams [("and", "")] `shouldBe` parseAtomParams [("all", "2")]
      parseAtomParams [("country", "A"), ("or", "")]
        `shouldBe` parseAtomParams [("country", "A"), ("any", "2")]
      parseAtomParams [("country", "A"), ("any", "2")] `shouldSatisfy` isLeft
      parseAtomParams [("not", "")] `shouldBeLeftWithMessage` "Failed to parse the atom"
      parseAtomParams [("all", "x")] `shouldBeLeftWithMessage` "Failed"

    it "refuses negative numbers of items to combine" $
      forM_ ["all", "any"] $ \op ->
        -- The error names the number.
        parseAtomParams [("country", "A"), (op, "-1")] `shouldBeLeftWithMessage` "-1"

    it "roundtrips atomToParams for simple and combined atoms" $ do
      mapM_ roundTripAtom
        [ Country (OpEqual "Spain")
        , Country (OpFuzzy (makeFuzzy "spa"))
        , Country OpMissing
        , Year (OpEq 2020)
        , Year (OpNe 2019)
        , Year (OpLt 2021)
        , Year (OpLe 2020)
        , Year (OpGe 2020)
        , Year (OpGt 2019)
        , Year OpNa
        , FStop (OpEq (apertureAt 2.8))
        , Type MediaMovie
        , Status ImageProcessed
        , FClass FolderMixed
        , Season Winter
        , Season SeasonUnknown
        , Month March
        , Month MonthUnknown
        , Day Monday
        , Day Weekend
        , Day (MonthDay 15)
        , Day DayUnknown
        , FlashSrc FlashInternal
        , FlashSrc FlashUnknown
        , EventKind (KindIs GetawayEvent)
        , Event (OpEqual "Meetup")
        , Event (OpFuzzy (makeFuzzy "meet"))
        , Event OpMissing
        , Not (City (OpEqual "Paris"))
        , ConstTrue
        , All [Country (OpEqual "Spain"), Year (OpEq 2020)]
        , Any [Month January, Month February]
        , All [ Year (OpEq 2020)
              , Any [Month January, Not (Month February)]
              , Country (OpEqual "Spain") ]
        ]

  describe "the canonical form of a search read from an address" $ do
    let spain = Country (OpEqual "Spain")
        john = Person (OpEqual "John")
        year = Year (OpEq 2020)
        movies = Type MediaMovie
        readBack = parseAtomParams . atomToParams
        -- An address can have at most 50 parameters.
        readable atom = length (atomToParams atom) <= 50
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
      readBack (All [spain, All [year, john]])
        `shouldBe` Right (All [spain, year, john])
      readBack (Any [Any [spain, year], john])
        `shouldBe` Right (Any [spain, year, john])
      readBack (All [All [spain, All [year]], All [john, movies]])
        `shouldBe` Right (All [spain, year, john, movies])
      -- Also what an address leaves uncombined, with its lists, after
      -- them and before them.
      parseAtomParams [ ("country", "Spain"), ("year", "2020")
                      , ("person", "John"), ("all", "2") ]
        `shouldBe` Right (All [spain, year, john])
      parseAtomParams [ ("year", "2020"), ("person", "John")
                      , ("all", "2"), ("country", "Spain") ]
        `shouldBe` Right (All [year, john, spain])
      -- And a list that a negation of its negation leaves.
      readBack (All [spain, Not (Not (All [year, john]))])
        `shouldBe` Right (All [spain, year, john])

    it "keeps a list in a list of the other kind, or under a not" $
      mapM_ roundTripAtom
        [ All [spain, Any [year, john]]
        , Any [spain, All [year, john]]
        , All [spain, Not (All [year, john])]
        , Any [spain, Not (Any [year, john])] ]

    it "counts a repeated term once, also one that a merged list repeats" $ do
      readBack (All [spain, year, spain]) `shouldBe` Right (All [spain, year])
      readBack (All [spain, All [year, spain]])
        `shouldBe` Right (All [spain, year])
      readBack (Any [spain, Any [spain, spain]]) `shouldBe` Right spain
      -- At its first place.
      readBack (Any [spain, Any [year, spain], john])
        `shouldBe` Right (Any [spain, year, john])

    it "leaves out a term that changes nothing" $ do
      -- Everything, among terms that must all match.
      readBack (All [spain, ConstTrue, year]) `shouldBe` Right (All [spain, year])
      readBack (All [ConstTrue, All []]) `shouldBe` Right ConstTrue
      -- Nothing, among alternatives.
      readBack (Any [spain, Any [], year]) `shouldBe` Right (Any [spain, year])
      -- But not the other way round, where they decide the result.
      mapM_ roundTripAtom [Any [spain, ConstTrue], All [spain, Any []]]

    -- Searches of the terms of most symbols, which seldom have a
    -- term twice, and of a few terms, which often do.
    forM_ [ ("any search", genAddressAtom)
          , ("a search that repeats its terms", genSearchOf (elements fewTerms)) ] $
      \(searches, genAtom) -> do
        prop ("is canonical for " <> searches <> ", and is read back as it is") $
          forAll genAtom $ \atom -> readable atom ==>
            case readBack atom of
              Left err -> expectationFailure (Text.unpack err)
              Right canonical -> do
                canonical `shouldSatisfy` isCanonical
                roundTripAtom canonical

        prop ("finds what " <> searches <> " finds as it is written") $
          forAll (mapM genSearchFolder ["a", "b"]) $ \dirs ->
          forAll genAtom $ \atom -> readable atom ==>
            let repo = testRepo dirs
                found a = ( Map.keys (buildFolderMap a repo)
                          , Map.keys . fst $ buildImageMap a repo )
            in (found <$> readBack atom) `shouldBe` Right (found atom)

  describe "atom metadata" $ do
    it "has names, descriptions and file-finding, folder-showing and order flags for every symbol" $ do
      let symbols = [minBound .. maxBound] :: [Symbol]
      symbolNames `shouldBe` map (\t -> (t, symbolName t)) symbols
      map atomTypeDescriptions symbols `shouldSatisfy` (not . any Text.null)
      filter (not . symbolFindsFiles) symbols `shouldBe`
        [ TFClass, TEvent, TEventKind ]
      filter symbolAsFolders symbols `shouldBe`
        [ TCountry, TProvince, TCity, TLocation, TYear, TFolder, TFClass
        , TEvent, TEventKind ]
      filter symbolOrdered symbols `shouldBe`
        [ TYear, TSeason, TMonth, TDay, TFStop, TShutterSpeed, TIso
        , TFocalLength, TPhysicalFocalLength, TRating, TPplCnt, TKwdCnt, TFlashSrc
        , TMegapixels, TEventKind ]
      filter symbolNamedOnly symbols `shouldBe`
        [ TFStop, TShutterSpeed, TIso, TFocalLength, TPhysicalFocalLength, TProblem
        , TType, TFileName, TStatus, TFClass, TRating, TPplCnt, TKwdCnt, TFlashSrc
        , TFlashMode, TMegapixels ]

    it "reports atomFindsFiles for events and combinators" $ do
      atomFindsFiles (Event (OpEqual "x")) `shouldBe` False
      atomFindsFiles (EventKind (KindIs BirthdayEvent)) `shouldBe` False
      atomFindsFiles (EventKind (KindIn YearlyCategory)) `shouldBe` False
      atomFindsFiles (Not (FClass FolderEmpty)) `shouldBe` False
      atomFindsFiles (All [FClass FolderEmpty, Country (OpEqual "Spain")]) `shouldBe` False
      atomFindsFiles (Any [FClass FolderEmpty, Country (OpEqual "Spain")]) `shouldBe` True
      atomFindsFiles ConstTrue `shouldBe` True

  describe "atomDescription coverage" $ do
    it "describes string, numeric, date and media variants" $ do
      atomDescContains (Country (OpEqual "")) "country is empty"
      atomDescContains (Country (OpFuzzy (makeFuzzy ""))) "has any value"
      atomDescContains (Person (OpEqual "")) "empty person tag"
      atomDescContains (Person (OpFuzzy (makeFuzzy ""))) "any person"
      atomDescContains (Person OpMissing) "no person information"
      atomDescContains (Keyword (OpEqual "")) "empty keyword"
      atomDescContains (Keyword (OpFuzzy (makeFuzzy ""))) "any keyword"
      atomDescContains (Keyword (OpEqual "travel")) "keyword travel"
      atomDescContains (Keyword OpMissing) "not tagged with any keywords"
      atomDescContains (Year (OpNe 2020)) "not in the year 2020"
      atomDescContains (Year (OpLe 2020)) "or before"
      atomDescContains (Year (OpGe 2020)) "or after"
      atomDescContains (Year (OpGt 2020)) "after the year"
      atomDescContains (Year (OpRange 2010 2015)) "in the years 2010 to 2015"
      atomDescContains (Year OpNa) "does not have date information"
      atomDescContains (Season SeasonUnknown) "unknown season"
      atomDescContains (Season Winter) "taken in winter"
      atomDescContains (Month MonthUnknown) "unknown month"
      atomDescContains (Month January) "taken in January"
      atomDescContains (Day Weekday) "weekday"
      atomDescContains (Day Weekend) "weekend"
      atomDescContains (Day (MonthDay 1)) "1st"
      atomDescContains (Day DayUnknown) "unknown day"
      atomDescContains (Day Monday) "Monday"
      atomDescContains (Camera OpMissing) "no camera information"
      atomDescContains (Camera (OpEqual "")) "empty camera"
      atomDescContains (Camera (OpEqual "Nikon")) "Nikon"
      atomDescContains (Camera (OpFuzzy (makeFuzzy ""))) "any) camera"
      atomDescContains (Camera (OpFuzzy (makeFuzzy "nik"))) "named like"
      atomDescContains (Lens OpMissing) "no lens information"
      atomDescContains (Lens (OpEqual "")) "empty lens"
      atomDescContains (Lens (OpEqual "Summicron")) "Summicron"
      atomDescContains (Lens (OpFuzzy (makeFuzzy ""))) "any) lens"
      atomDescContains (Lens (OpFuzzy (makeFuzzy "sum"))) "named like"
      atomDescContains (FStop (OpNe (apertureAt 2.8))) "different from f/"
      atomDescContains (FStop (OpLt (apertureAt 2.8))) "larger than"
      atomDescContains (FStop (OpLe (apertureAt 2.8))) "or faster"
      atomDescContains (FStop (OpGe (apertureAt 2.8))) "or slower"
      atomDescContains (FStop (OpGt (apertureAt 2.8))) "smaller than"
      atomDescContains (FStop (OpRange (apertureAt 2.8) (apertureAt 4))) "from f/2.8 to f/4"
      atomDescContains (FStop OpNa) "without aperture"
      atomDescContains (ShutterSpeed (OpNe (shutterAt 0.004))) "a shutter speed different from 1/250s"
      atomDescContains (ShutterSpeed (OpLt (shutterAt 0.004))) "faster than"
      atomDescContains (ShutterSpeed (OpLe (shutterAt 0.004))) "or faster"
      atomDescContains (ShutterSpeed (OpGe (shutterAt 0.004))) "or slower"
      atomDescContains (ShutterSpeed (OpGt (shutterAt 0.004))) "slower than"
      atomDescContains (ShutterSpeed (OpRange (shutterAt 0.002) (shutterAt 0.004))) "from 1/500s to 1/250s"
      atomDescContains (ShutterSpeed OpNa) "without shutter speed"
      atomDescContains (Iso (OpEq (isoAt 200))) "ISO of 200"
      atomDescContains (Iso (OpNe (isoAt 200))) "different than"
      atomDescContains (Iso (OpLt (isoAt 200))) "lower than"
      atomDescContains (Iso (OpLe (isoAt 200))) "or lower"
      atomDescContains (Iso (OpGe (isoAt 200))) "or higher"
      atomDescContains (Iso (OpGt (isoAt 200))) "greater than"
      atomDescContains (Iso (OpRange (isoAt 100) (isoAt 400))) "from 100 to 400"
      atomDescContains (Iso OpNa) "without ISO"
      atomDescContains (FocalLength (OpEq (focalAt 50))) "35 mm equivalent focal length of 50mm"
      atomDescContains (FocalLength (OpNe (focalAt 50))) "different from"
      atomDescContains (FocalLength (OpLt (focalAt 50))) "shorter than"
      atomDescContains (FocalLength (OpLe (focalAt 50))) "or shorter"
      atomDescContains (FocalLength (OpGe (focalAt 50))) "or longer"
      atomDescContains (FocalLength (OpGt (focalAt 50))) "longer than 50mm"
      atomDescContains (FocalLength (OpRange (focalAt 24) (focalAt 70))) "focal length from 24mm to 70mm"
      atomDescContains (FocalLength OpNa) "without a 35 mm equivalent focal length"
      atomDescContains (Problem OpMissing) "has no problems"
      atomDescContains (Problem (OpEqual "")) "empty problem"
      atomDescContains (Problem (OpEqual "x")) "problem description of x"
      atomDescContains (Problem (OpFuzzy (makeFuzzy ""))) "any problem"
      atomDescContains (Problem (OpFuzzy (makeFuzzy "trunc"))) "matches"
      atomDescContains (Type MediaImage) "is an image"
      atomDescContains (Type MediaMovie) "is a movie"
      atomDescContains (Type MediaUnknown) "unknown type"
      atomDescContains (Status ImageProcessed) "processed"
      atomDescContains (FClass FolderMixed) "mixed"
      atomDescContains (Rating OpNa) "unrated"
      atomDescContains (Rating (OpEq 4)) "4 stars"
      atomDescContains (Rating (OpNe 4)) "not rated 4"
      atomDescContains (Rating (OpLt 4)) "less than 4"
      atomDescContains (Rating (OpLe 4)) "or lower"
      atomDescContains (Rating (OpGe 4)) "or more"
      atomDescContains (Rating (OpGt 4)) "more than 4"
      atomDescContains (Rating (OpRange 2 4)) "with 2 to 4 stars"
      atomDescContains (PplCnt (OpEq 2)) "with 2 people"
      atomDescContains (PplCnt (OpNe 2)) "not with 2 people"
      atomDescContains (PplCnt (OpLt 2)) "less than 2 people"
      atomDescContains (PplCnt (OpLe 2)) "2 people or less"
      atomDescContains (PplCnt (OpGe 2)) "2 people or more"
      atomDescContains (PplCnt (OpGt 2)) "more than 2 people"
      atomDescContains (PplCnt (OpRange 2 4)) "with 2 to 4 people"
      atomDescContains (PplCnt OpNa) "unknown number of people"
      atomDescContains (FlashSrc FlashNone) "without flash"
      atomDescContains (Megapixels (OpEq (mpTyped "24.2"))) "megapixel count of 24.2"
      atomDescContains (Megapixels (OpNe (mpTyped "24.2"))) "different from 24.2"
      atomDescContains (Megapixels (OpLt (mpTyped "24.2"))) "less than 24.2"
      atomDescContains (Megapixels (OpLe (mpTyped "24.2"))) "at most 24.2"
      atomDescContains (Megapixels (OpGe (mpTyped "24.2"))) "at least 24.2"
      atomDescContains (Megapixels (OpGt (mpTyped "24.2"))) "more than 24.2"
      atomDescription (Megapixels (OpGt (mpTyped "20")))
        `shouldBe` "with a megapixel count of more than 20"
      atomDescContains (Megapixels (OpRange (mpTyped "20.5") (mpTyped "24.2"))) "from 20.5 to 24.2"
      atomDescContains (Megapixels OpNa) "unknown megapixel"
      atomDescContains (PhysicalFocalLength (OpEq 4.3)) "physical focal length of 4.3mm"
      atomDescContains (PhysicalFocalLength (OpNe 4.3)) "different from 4.3mm"
      atomDescContains (PhysicalFocalLength (OpLt 4.3)) "shorter than 4.3mm"
      atomDescContains (PhysicalFocalLength (OpLe 4.3)) "4.3mm or shorter"
      atomDescContains (PhysicalFocalLength (OpGe 4.3)) "4.3mm or longer"
      atomDescContains (PhysicalFocalLength (OpGt 4.3)) "longer than 4.3mm"
      atomDescContains (PhysicalFocalLength (OpRange 4 6)) "from 4.0mm to 6.0mm"
      atomDescContains (PhysicalFocalLength OpNa) "without physical focal length"
      atomDescContains (Not (Type MediaMovie)) "not "
      atomDescContains ConstTrue "any and all pictures"
      atomDescContains (Event (OpEqual "John")) "event name is John"
      atomDescContains (Event (OpFuzzy (makeFuzzy "Jo"))) "event name contains jo"
      atomDescContains (Event (OpFuzzy (makeFuzzy ""))) "declares an event"
      atomDescContains (Event OpMissing) "declares no event"
      atomDescription (Event (OpEqual "")) `shouldBe` "event name is empty"
      -- The event is searched by its name alone.
      forM_ [ OpEqual "John", OpEqual "", OpFuzzy (makeFuzzy "Jo")
            , OpFuzzy (makeFuzzy ""), OpMissing ] $ \op ->
        atomDescription (Event op) `shouldNotSatisfy` ("people" `Text.isInfixOf`)
      map (atomDescription . EventKind) kindOps `shouldBe`
        [ "is an occasion", "is an anniversary", "is a birthday"
        , "is a work trip", "is a getaway", "is a vacation"
        , "is a yearly event (an anniversary or a birthday)"
        , "is a trip (a work trip, a getaway or a vacation)" ]

    it "shows unknown media" $
      showMedia MediaUnknown `shouldBe` "unknown"

  describe "imageSearchFunction" $ do
    it "finds an exposure setting by its marking, whatever exact value the file gives" $ do
      -- The exact values of the APEX tags for 1/250 s, f/2.8 and ISO
      -- 6400 (which is exact).
      let img = mkImg "apex.jpg" "apex" def { exifSSpeedVal = Just (1 / 256)
                                            , exifAperture = Just (sqrt 8)
                                            , exifISO = Just 6400 }
          repo = testRepo [picDirWith "apex" [img]]
          found name v = Map.size . fst . flip buildImageMap repo <$> parseAtom name v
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
                      <$> parseAtom "megapixels" v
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
                           <$> parseAtom name v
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
                      <$> parseAtom "physical-focal-length" v
      map found ["4.25", "<5", ">=4.25", "4..7", "8"]
        `shouldBe` map Just [["a"], ["a"], ["a", "b"], ["a", "b"], []]
      buildMissingAtom TPhysicalFocalLength `shouldBe` Just (PhysicalFocalLength OpNa)
      fmap (`folderSearchFunction` dir) (parseAtom "physical-focal-length" "6.86")
        `shouldBe` Just True
      fmap (`folderSearchFunction` dir) (parseAtom "physical-focal-length" "7")
        `shouldBe` Just False
      getAtoms TPhysicalFocalLength repo `shouldBe`
        [ (Nothing, Nothing, "", 1), (Just "4.25", Just "4.25mm", "", 1)
        , (Just "6.86", Just "6.86mm", "", 1) ]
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
    forM_ (map fst (dateAtomGens (return 2020))) $ \name -> do
      let atomOf years = fromMaybe (error name) (lookup name (dateAtomGens years))
          -- A folder is also of its own year (that of its date).
          findsAsPictures dir atom =
            folderSearchFunction atom dir `shouldBe`
              (case atom of
                 Year y -> evalNum y (Just (pdYear dir))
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
      map (fmap (`folderSearchFunction` spainDir) . parseAtom "megapixels")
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
        ((createTestPicDir "u") { pdUntracked = [simpleFile "SHA1SUMS"] })
        `shouldBe` True
      folderSearchFunction (Folder (OpEqual "spain")) spainDir `shouldBe` True
      folderSearchFunction (FileName (OpEqual "rich.jpg")) spainDir `shouldBe` True
      folderSearchFunction (Status ImageStandalone) spainDir `shouldBe` True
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
    it "reads the forms of the event atom from an address, and writes them back" $
      forM_ [ ([("event", "~")], Event (OpFuzzy (makeFuzzy "")))
            , ([("event", "~rome")], Event (OpFuzzy (makeFuzzy "rome")))
            , ([("event", "Rome")], Event (OpEqual "Rome"))
            , ([("no-event", "")], Event OpMissing)
            ] $ \(params, atom) -> do
        parseAtomParams params `shouldBe` Right atom
        atomToParams atom `shouldBe` params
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
    prop "leaves the pictures found by a search as when testing each of them" $
      forAll (mapM genSearchFolder ["a", "b"]) $ \dirs ->
      forAll genSearchAtom $ \atom ->
        let repo = testRepo dirs
        in Map.keys (fst (buildImageMap atom repo)) `shouldBe`
             (Set.toAscList . Set.fromList) [ resultKey dir shown
                  | dir <- dirs, img <- Map.elems (pdImages dir)
                  , imageSearchFunction atom img
                  , shown <- imagesShownForAtom atom dir img ]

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
            computePicStats (\i -> map Just $
                               case fiSource (exifFlashInfo (imgExif i)) of
                                 Just FlashSourceNone     -> [FlashNone]
                                 Just FlashSourceInternal -> [FlashInternal, FlashAny]
                                 Just FlashSourceExternal -> [FlashExternal, FlashAny]
                                 Nothing                  -> [FlashUnknown]) repo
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
                              (parseAtom (symbolName symbol)) key
                 found a = toInteger (Map.size (fst (buildImageMap a repo)))
             (found <$> atom) `shouldBe` Just counted
    prop "finds the pictures that each row of the list of the physical focal lengths counts" $
      -- Lengths with many digits, from a phone's lens to a long one.
      let lengths = (2 **) <$> choose (0, 10)
      in forAll (genStatsRepo (genStatsExif (elements statsTexts) lengths (elements pooledIsos))) $ \repo ->
         forM_ (getAtoms TPhysicalFocalLength repo) $ \(key, _, _, counted) -> do
           let atom = maybe (buildMissingAtom TPhysicalFocalLength)
                            (parseAtom (symbolName TPhysicalFocalLength)) key
               found a = toInteger (Map.size (fst (buildImageMap a repo)))
           (found <$> atom) `shouldBe` Just counted

  describe "getAtoms, maps and quick search" $ do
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
      getAtoms TType populatedRepo `shouldSatisfy` (not . null)
      let unknownDir = (createTestPicDir "u") { pdUntracked = [simpleFile "SHA1SUMS"] }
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

    it "limits the quick search length" $ do
      let atMost = Text.replicate maxQuickSearchLength "x"
      genQuickSearchParams allSymbols populatedRepo atMost `shouldSatisfy` isRight
      genQuickSearchParams allSymbols populatedRepo (atMost <> "x")
        `shouldBeLeftWithMessage` "too long"

    it "limits the number of quick search words" $ do
      let manyWords n = Text.unwords [ "w" <> tshow i | i <- [1..n :: Int] ]
      genQuickSearchParams allSymbols populatedRepo (manyWords maxQuickSearchWords)
        `shouldSatisfy` isRight
      genQuickSearchParams allSymbols populatedRepo (manyWords (maxQuickSearchWords + 1))
        `shouldBeLeftWithMessage` "too many words"
      -- Repeated words count once.
      genQuickSearchParams allSymbols populatedRepo
        (Text.unwords (replicate (maxQuickSearchWords + 1) "spain"))
        `shouldSatisfy` isRight

    it "generates quick search params" $ do
      genQuickSearchParams allSymbols populatedRepo ""
        `shouldBeLeftWithMessage` "Empty search parameter"
      case genQuickSearchParams allSymbols populatedRepo "country:Spain" of
        Right (_, Just atom) -> imageSearchFunction atom richImg `shouldBe` True
        other -> expectationFailure ("expected a country search, got " <> show other)
      case genQuickSearchParams allSymbols populatedRepo "year:2020" of
        Right (_, Just atom) -> imageSearchFunction atom richImg `shouldBe` True
        other -> expectationFailure ("expected a year search, got " <> show other)
      case genQuickSearchParams allSymbols populatedRepo "Spain" of
        Right (_, Just atom) -> folderSearchFunction atom spainDir `shouldBe` True
        other -> expectationFailure ("expected a hit for Spain, got " <> show other)
      case genQuickSearchParams allSymbols populatedRepo "zzznomatch" of
        Right (_, Just atom) -> atomFindsFiles atom `shouldBe` True
        other -> expectationFailure ("expected a fruitless atom, got " <> show other)
      case genQuickSearchParams allSymbols populatedRepo "2020 Spain" of
        Right (_, Just atom) -> do
          folderSearchFunction atom spainDir `shouldBe` True
        other -> expectationFailure ("expected a combined search, got " <> show other)
      case genQuickSearchParams allSymbols populatedRepo "andalusia" of
        Right (_, Just atom) -> do
          folderSearchFunction atom spainDir `shouldBe` True
          atom `shouldBe` Province (OpFuzzy (makeFuzzy "andalusia"))
        other -> expectationFailure ("expected a combined search, got " <> show other)

    it "finds events in quick searches by kind and by name" $ do
      let finds search = case genQuickSearchParams allSymbols populatedRepo search of
            Right (_, Just atom) ->
              [ pdName dir
              | dir <- [spainDir, blankDir, getawayDir, vacationDir, workDir, occasionDir]
              , folderSearchFunction atom dir ]
            other -> error ("no search for " <> show search <> ": " <> show other)
      -- The kind and the event atoms together, where a kind's own
      -- atom was used before ("birthday:john").
      finds "kind:birthday event:john" `shouldBe` ["spain"]
      finds "kind:getaway event:john" `shouldBe` []
      finds "event:paris" `shouldBe` ["getaway"]
      -- Not by the people of an event: Eve is one of the getaway's.
      finds "event:eve" `shouldBe` []
      -- Nothing after the colon: every declared event.
      finds "event:" `shouldBe` ["spain", "getaway", "vacation", "work", "occasion"]
      -- A bare word is tried as a kind too.
      finds "birthday" `shouldBe` ["spain"]
      -- A kind's keyword, as leniently as elsewhere, but in one word:
      -- a space ends a word of a quick search.
      finds "kind:work-trip" `shouldBe` ["work"]
      finds "kind:Vacation" `shouldBe` ["vacation"]
      finds "work_trip" `shouldBe` ["work"]
      finds "kind:work trip" `shouldBe` []
      -- A category is a value of the kind atom as a kind is, and a
      -- bare word is tried as one too (the birthday is found by the
      -- word in the title of a picture).
      finds "kind:trip" `shouldBe` ["getaway", "vacation", "work"]
      finds "kind:Yearly" `shouldBe` ["spain"]
      finds "yearly" `shouldBe` ["spain"]
      finds "trip" `shouldBe` ["spain", "getaway", "vacation", "work"]
      -- The former atom of a kind is no atom: the word is searched
      -- whole, as any word with an unknown prefix, and finds nothing.
      finds "birthday:john" `shouldBe` []

    it "uses only the allowed symbols in quick searches" $ do
      let noProblems = (/= TProblem)
          usesProblems = elem TProblem . atomSymbols
          atomsOf (skipped, atom) = maybe skipped (:skipped) atom
          queries = ["problem:trunc", "problem:trunc Spain"]
      -- The image in Spain has a problem matching these.
      forM_ queries $ \q -> do
        case genQuickSearchParams allSymbols populatedRepo q of
          Right (_, Just atom) -> do
            atom `shouldSatisfy` usesProblems
            imageSearchFunction atom richImg `shouldBe` True
          other -> expectationFailure ("expected a problem search, got " <> show other)
        case genQuickSearchParams noProblems populatedRepo q of
          Right r -> atomsOf r `shouldSatisfy` not . any usesProblems
          Left err -> expectationFailure ("quick search failed: " <> show err)
      -- A refused symbol is like an unknown one: the whole word is
      -- searched for, with the other symbols.
      case genQuickSearchParams noProblems populatedRepo "problem:trunc" of
        Right (_, Just (Any as)) ->
          as `shouldSatisfy` elem (Folder (OpFuzzy (makeFuzzy "problem:trunc")))
        other -> expectationFailure ("expected a fruitless search, got " <> show other)
      -- The allowed symbols still work as prefixes.
      genQuickSearchParams noProblems populatedRepo "country:Spain"
        `shouldBe` genQuickSearchParams allSymbols populatedRepo "country:Spain"
  withConfig $ describe "buildImageMap and composite images" $ do
    -- Three raws, covered by the composite image d_01-03; d_02 also has
    -- its own JPEG, so it stays visible. The raws have their own ISO
    -- values, which the composite image doesn't get.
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
    it "steps to the years of hidden components, whose composite it shows" $ \config -> do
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
      imageSearchSteps repo (year 2030) `shouldBe` Just (SearchSteps (atomTypeDescriptions TYear) (step (2022 :: Integer)) Nothing)
      imageSearchSteps repo (year 2020) `shouldBe` Just (SearchSteps (atomTypeDescriptions TYear) Nothing (step (2021 :: Integer)))
      -- And the search for such a year shows the composite image.
      map imgName (Map.elems . fst $ buildImageMap (year 2022) repo) `shouldBe` ["d_01-02"]
    it "shows the composite image for a hidden component found" $ \config -> do
      found config (iso 100) `shouldBe` ["d_01-03"]
    it "shows the composite image once, however many components are found" $ \config ->
      found config (Any [iso 100, iso 300]) `shouldBe` ["d_01-03"]
    it "shows a component with its own output" $ \config ->
      found config (iso 200) `shouldBe` ["d_02"]
    it "shows every composite image covering a hidden component" $ \config -> do
      let repo = testRepo [compositeFolderWith isoCache config
                             [[("d_01.nef", 10), ("d_02.nef", 10), ("d_03.nef", 10),
                               ("d_04.nef", 10)]]
                             [[("d_01-03.jpg", 50), ("d_03-04.jpg", 40)]]]
          names atom = map imgName . Map.elems . fst $ buildImageMap atom repo
      names ConstTrue `shouldMatchList` ["d_01-03", "d_03-04"]
      names (iso 300) `shouldMatchList` ["d_01-03", "d_03-04"]
    it "shows the composite image for any search its components match" $ \config ->
      -- Even a negated one: the composite image doesn't match (it has
      -- no ISO value), but its hidden components do.
      found config (Not (Iso OpNa)) `shouldMatchList` ["d_01-03", "d_02"]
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
            -- reads it again, in each notation.
            target s = ( stepLabel s
                       , results <$> parseAtomParams (atomToParams (stepSearch s))
                       , results <$> readSearch (writeSearch (stepSearch s)) )
            results a = (folders a, images a)
            targets = fmap (\s -> (target <$> stepsPrev s, target <$> stepsNext s))
            expected finds =
              let found = filter (finds . search) [1980 .. 2040]
                  to y' = ( tshow y', Right (results (search y'))
                          , Right (results (search y')) )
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
-- combination of its terms. Its lists are short, so that the address
-- of a search three levels deep can be read back (a search has a
-- largest number of parameters).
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
