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

module ExifSpec (spec) where

import           Exif
import           TestImport

import           ClassyPrelude.Yesod
import           Data.Aeson
import           Data.Aeson.Types    (Parser, parseMaybe)
import           Data.Either         (isLeft)
import           Data.List.NonEmpty  (NonEmpty (..))
import           Data.Text.Arbitrary ()
import           Data.Time           (LocalTime (..), TimeOfDay (..),
                                      ZonedTime (..), TimeZone (..), utc)
import           Control.Monad.Trans.Writer.Strict (runWriter, tell)
import           Data.Data           (constrFields, toConstr)
import           Test.QuickCheck
import           Text.Blaze.Html.Renderer.Text (renderHtml)

-- Arbitrary instances for testing

instance Arbitrary Orientation where
  arbitrary = chooseEnum (minBound, maxBound)

instance Arbitrary FlashSource where
  arbitrary = chooseEnum (minBound, maxBound)

-- | Any exif, its values drawn from a few each, so that the files of an
-- image often share some, and people and keywords share names.
genExif :: Gen Exif
genExif = do
  let maybeOf xs = elements (Nothing : map Just xs)
      symOf = maybeOf . map mkSym
      setOf xs = setFromList <$> sublistOf xs
      names = map mkSym ["Alice", "Bob", "sea"]
      time d = zonedExifTime (ZonedTime (LocalTime (fromGregorian 2024 6 d) (TimeOfDay 10 0 0))
                                   (TimeZone 0 False ""))
  lens <- LensInfo <$> elements [liName unknownLens, mkSym "Unknown (35)", mkSym "Lens A", mkSym "Lens B"]
                   <*> elements [liSpec unknownLens, mkSym "35mm F1.8"]
                   <*> maybeOf [Prime 35, Zoom 24 70]
                   <*> maybeOf [FixedAperture 1.8, VariableAperture 3.5 5.6]
                   <*> symOf ["lens 1", "lens 2"]
  flash <- FlashInfo <$> oneof [pure Nothing, Just <$> arbitrary] <*> symOf ["on", "off"]
  Exif <$> setOf names <*> setOf names
       <*> symOf ["Country A", "Country B"] <*> symOf ["Province A", "Province B"]
       <*> symOf ["City A"] <*> symOf ["Place A", "Place B"]
       <*> symOf ["Cam A", "Cam B"] <*> symOf ["Model A"] <*> symOf ["1", "2"]
       <*> pure lens <*> arbitrary <*> maybeOf [time 1, time 2]
       <*> symOf ["Title A", "Title B"] <*> symOf ["Caption A"]
       <*> maybeOf [1.8, 4] <*> maybeOf [35, 50] <*> maybeOf [52.5, 75] <*> maybeOf [100, 200]
       <*> symOf ["1/250", "1/60"] <*> maybeOf [0.004, 0.0167] <*> maybeOf [1000, 2000]
       <*> symOf ["image/jpeg", "image/x-raw"] <*> maybeOf [0, 3]
       <*> pure flash <*> maybeOf [6000, 2048] <*> maybeOf [4000, 1365] <*> maybeOf [24, 2.8]
       <*> symOf ["Make A", "Make B"] <*> symOf ["Lens make A"]
       <*> setOf ["warning A", "warning B"]

instance Arbitrary Exif where
  arbitrary = genExif

-- | The exif of a few components whose exposure values are taken from
-- small pools, so that they often all have the same value, sometimes
-- differ, and sometimes lack one.
genExposures :: Gen (NonEmpty Exif)
genExposures = do
  howMany <- chooseInt (1, 3)
  -- Mostly one value for all, so that sharing is common.
  let pool :: [v] -> Gen (Gen (Maybe v))
      pool values = frequency
        [ (3, pure . Just <$> elements values)
        , (1, pure (frequency [(4, Just <$> elements values), (1, pure Nothing)])) ]
  aperture <- pool [2.8, 8]
  focal <- pool [35, 50]
  equivalent <- pool [52.5, 75]
  iso <- pool [100, 400]
  -- Forms that differ in one of the two only, and one without either.
  speed <- pool [ (Just (mkSym "1/250"), Just 0.004), (Just (mkSym "1/250"), Nothing)
                , (Nothing, Just 0.004), (Just (mkSym "1/60"), Just 0.004) ]
  let exposed = do
        e <- genExif
        a <- aperture
        f <- focal
        q <- equivalent
        i <- iso
        s <- speed
        return e { exifAperture = a, exifFocalLength = f, exifFL35mm = q, exifISO = i
                 , exifSSpeedDesc = s >>= fst, exifSSpeedVal = s >>= snd }
  firstExif <- exposed
  others <- vectorOf (howMany - 1) exposed
  return (firstExif :| others)

-- | A field's value, shown, to compare it between exifs.
shownField :: ExifField -> Exif -> String
shownField field e =
  case field of
    FieldPeople       -> show (exifPeople e)
    FieldKeywords     -> show (exifKeywords e)
    FieldCountry      -> show (exifCountry e)
    FieldProvince     -> show (exifProvince e)
    FieldCity         -> show (exifCity e)
    FieldLocation     -> show (exifLocation e)
    FieldCamera       -> show (exifCamera e)
    FieldModel        -> show (exifModel e)
    FieldSerial       -> show (exifSerial e)
    FieldMake         -> show (exifMake e)
    FieldLensName     -> show (liName (exifLens e))
    FieldLensSpec     -> show (liSpec (exifLens e))
    FieldLensFL       -> show (liFL (exifLens e))
    FieldLensAperture -> show (liAp (exifLens e))
    FieldLensSerial   -> show (liSerial (exifLens e))
    FieldLensMake     -> show (exifLensMake e)
    FieldCreateDate   -> show (exifCreateDate e)
    FieldTitle        -> show (exifTitle e)
    FieldCaption      -> show (exifCaption e)
    FieldAperture     -> show (exifAperture e)
    FieldFocalLength  -> show (exifFocalLength e)
    FieldFL35mm       -> show (exifFL35mm e)
    FieldISO          -> show (exifISO e)
    FieldSSpeedDesc   -> show (exifSSpeedDesc e)
    FieldSSpeedVal    -> show (exifSSpeedVal e)
    FieldShutterCount -> show (exifShutterCount e)
    FieldOrientation  -> show (exifOrientation e)
    FieldRating       -> show (exifRating e)
    FieldFlashSource  -> show (fiSource (exifFlashInfo e))
    FieldFlashMode    -> show (fiMode (exifFlashInfo e))
    FieldWidth        -> show (exifWidth e)
    FieldHeight       -> show (exifHeight e)
    FieldMegapixels   -> show (exifMegapixels e)
    FieldMimeType     -> show (exifMimeType e)
    FieldWarnings     -> show (exifWarning e)

-- | The fields whose values are sets, combined from all files.
setFields :: [ExifField]
setFields = [FieldPeople, FieldKeywords, FieldWarnings]

-- | Merges files' exif (as processed files, so in their order), with
-- the notes of where each field comes from, each file named by the
-- files before it and its exif.
mergeNoted :: [Exif] -> (Exif, [(ExifField, ([Exif], Exif))])
mergeNoted exifs =
  runWriter $ mergeFileExifs (\field file -> tell [(field, file)]) snd
                Nothing Nothing (zip (inits exifs) exifs) Nothing []

-- | Whether an exif has a field's default value.
-- | The one value of a field that the given exifs all have, if there
-- is one: what 'componentsExif' should share, worked out apart from
-- it.
oneForAll :: Ord v => (Exif -> v) -> v -> NonEmpty Exif -> v
oneForAll field none exifs =
  case ordNub (map field (toList exifs)) of
    [value] -> value
    _       -> none

-- | The two forms of an exif's shutter speed.
speedForms :: Exif -> (Maybe SymbolizedItem, Maybe Double)
speedForms e = (exifSSpeedDesc e, exifSSpeedVal e)

-- | Whether 'componentsExif' gives each exposure value, but the
-- shutter speed, that the components all have the same.
sharesExposure :: NonEmpty Exif -> Property
sharesExposure exifs =
  conjoin [ same "aperture" exifAperture, same "focal length" exifFocalLength
          , same "35 mm" exifFL35mm, same "ISO" exifISO ]
  where
    same :: (Ord v, Show v) => String -> (Exif -> Maybe v) -> Property
    same name field =
      counterexample name $
        field (componentsExif exifs) === oneForAll field Nothing exifs

-- | Whether 'componentsExif' gives the two forms of the shutter speed
-- together, when the components all have the same two, or neither.
sharesSpeed :: NonEmpty Exif -> Property
sharesSpeed exifs =
  counterexample "shutter speed" $
    speedForms (componentsExif exifs) ===
      oneForAll speedForms (Nothing, Nothing) exifs

hasDefault :: ExifField -> Exif -> Bool
hasDefault field e = shownField field e == shownField field def

spec :: Spec
spec = parallel $ do
  describe "fNumber" $ do
    it "writes the f of the f-number in italics" $
      renderHtml (fNumber "2.8") `shouldBe` "<i>f</i>/2.8"
    it "escapes the value" $
      renderHtml (fNumber "<?>") `shouldBe` "<i>f</i>/&lt;?&gt;"
  describe "ISO parsing" $ do
    let iso = parseMaybe parseValOrList
    it "parses numbers" $
      iso (Number 100) `shouldBe` Just 100
    it "parses single-element lists" $ do
      iso (toJSON [200 :: Int]) `shouldBe` Just 200
      parseMaybe (parseSingletonList :: Value -> Parser Int) (toJSON [1, 2 :: Int])
        `shouldBe` Nothing
    it "parses the string formats" $ do
      iso (String "400") `shouldBe` Just 400
      iso (String "ISO 800") `shouldBe` Just 800
      -- As written by some old Android versions.
      iso (String "1600, 0, 0") `shouldBe` Just 1600
    it "rejects other strings" $ do
      iso (String "fast") `shouldBe` Nothing
      iso (String "100x") `shouldBe` Nothing
      iso (String "a b c") `shouldBe` Nothing
      iso (String "") `shouldBe` Nothing
    it "rejects other values" $
      iso (Bool True) `shouldBe` Nothing
    it "reads integers without leftovers" $ do
      parseMaybe readInt "42" `shouldBe` Just 42
      parseMaybe readInt "42a" `shouldBe` Nothing
      parseMaybe readInt "a" `shouldBe` Nothing
      parseMaybe parseIsoString (Number 1) `shouldBe` Nothing

  withConfig $ describe "parsing exiftool output" $ do
    let parse config json = case parseExifs json of
          Left err -> Left ("invalid JSON: " <> err)
          Right [Right raw] -> Right (exifFromRaw config raw)
          Right [Left fre] -> Left (freMessage fre)
          Right other -> Left ("unexpected results: " <> tshow (length other))
        sym = mkSym
        localDate = fmap etLocal . exifCreateDate
        exactTime t = (etLocal t, timeZoneMinutes <$> etZone t)
    it "parses the exif information" $ \config -> do
      let json = "[{\"SourceFile\": \"a.nef\",\
                 \ \"Model\": {\"val\": \"D850\"},\
                 \ \"SerialNumber\": {\"val\": 1234},\
                 \ \"LensID\": {\"val\": \"AF-S 24-70\"},\
                 \ \"LensSpec\": {\"val\": \"24-70mm f/2.8\"},\
                 \ \"MinFocalLength\": {\"val\": \"24.0 mm\", \"num\": 24},\
                 \ \"MaxFocalLength\": {\"val\": \"70.0 mm\", \"num\": 70},\
                 \ \"MaxApertureAtMinFocal\": {\"num\": 2.8},\
                 \ \"MaxApertureAtMaxFocal\": {\"num\": 2.8},\
                 \ \"LensSerialNumber\": {\"val\": \"\"},\
                 \ \"HierarchicalSubject\": {\"val\": [\"_People|Ann\", \"Places|Paris\", \"_Ignored|x\"]},\
                 \ \"PersonInImage\": {\"val\": [\"Bob\"]},\
                 \ \"Country\": {\"val\": \"France\"},\
                 \ \"State\": {\"val\": \"IdF\"},\
                 \ \"City\": {\"val\": \"\"},\
                 \ \"Location\": {\"val\": \"Louvre\"},\
                 \ \"DateTimeOriginal\": {\"val\": \"2024:03:05 10:11:12\"},\
                 \ \"ISO\": {\"val\": \"200, 0, 0\"},\
                 \ \"ShutterSpeed\": {\"val\": \"1/100\", \"num\": 0.01},\
                 \ \"ShutterCount\": {\"val\": 20000000},\
                 \ \"Orientation\": {\"num\": 6},\
                 \ \"ImageWidth\": {\"num\": 0}\
                 \}]"
      case parse config json of
        Left err -> expectationFailure (unpack err)
        Right e -> do
          exifCamera e `shouldBe` Just (sym "D850 (#1234)")
          exifSerial e `shouldBe` Just (sym "1234")
          liName (exifLens e) `shouldBe` sym "AF-S 24-70"
          liSpec (exifLens e) `shouldBe` sym "24-70mm f/2.8"
          liFL (exifLens e) `shouldBe` Just (Zoom 24 70)
          liAp (exifLens e) `shouldBe` Just (FixedAperture 2.8)
          liSerial (exifLens e) `shouldBe` Nothing
          exifPeople e `shouldBe` setFromList [sym "Ann", sym "Bob"]
          exifKeywords e `shouldBe` setFromList [sym "Places", sym "Paris", sym "x"]
          exifCountry e `shouldBe` Just (sym "France")
          exifProvince e `shouldBe` Just (sym "IdF")
          exifCity e `shouldBe` Nothing
          exifLocation e `shouldBe` Just (sym "Louvre")
          localDate e `shouldBe`
            Just (LocalTime (fromGregorian 2024 3 5) (TimeOfDay 10 11 12))
          -- The file gives no zone: the time has none (it is not UTC).
          fmap etZone (exifCreateDate e) `shouldBe` Just Nothing
          exifISO e `shouldBe` Just 200
          exifSSpeedDesc e `shouldBe` Just (sym "1/100")
          exifSSpeedVal e `shouldBe` Just 0.01
          exifShutterCount e `shouldBe` Nothing
          exifOrientation e `shouldBe` OrientationRightTop
          exifWidth e `shouldBe` Nothing
          exifWarning e `shouldBe` setFromList
            [ "Empty city information"
            , "Unlikely shutter count: 20000000"
            , "Invalid (Exif) image width 0"
            ]
    it "parses prime lenses, and serial numbers without a model" $ \config -> do
      let json = "[{\"SourceFile\": \"a.nef\",\
                 \ \"SerialNumber\": {\"val\": \"S1\"},\
                 \ \"LensModel\": {\"val\": \"50mm\"},\
                 \ \"MinFocalLength\": {\"num\": 50},\
                 \ \"MaxFocalLength\": {\"num\": 50},\
                 \ \"MaxApertureAtMinFocal\": {\"num\": 1.8},\
                 \ \"MaxApertureAtMaxFocal\": {\"num\": 2},\
                 \ \"LensSerialNumber\": {\"val\": 98765},\
                 \ \"CreateDate\": {\"val\": \"2024:03:05 10:11:12.5+02:00\"},\
                 \ \"ISO\": {\"val\": [100]}\
                 \}]"
      case parse config json of
        Left err -> expectationFailure (unpack err)
        Right e -> do
          exifCamera e `shouldBe` Just (sym "#S1")
          liName (exifLens e) `shouldBe` sym "50mm"
          liFL (exifLens e) `shouldBe` Just (Prime 50)
          liAp (exifLens e) `shouldBe` Just (VariableAperture 1.8 2)
          liSerial (exifLens e) `shouldBe` Just (sym "98765")
          fmap etLocal (exifCreateDate e) `shouldBe`
            Just (LocalTime (fromGregorian 2024 3 5) (TimeOfDay 10 11 12.5))
          fmap (fmap timeZoneMinutes . etZone) (exifCreateDate e)
            `shouldBe` Just (Just 120)
          exifISO e `shouldBe` Just 100
    it "takes the 35 mm focal length from the file, or from exiftool when it knows the crop factor" $ \config -> do
      let fl35 fields = exifFL35mm <$> parse config
            ("[{\"SourceFile\": \"a.jpg\", \"FocalLength\": {\"num\": 4.25}" <> fields <> "}]")
      -- exiftool gives a 35 mm focal length even when it doesn't know
      -- the crop factor: the physical one, times 1.
      fl35 ", \"FocalLength35efl\": {\"num\": 4.25}" `shouldBe` Right Nothing
      fl35 ", \"ScaleFactor35efl\": {\"num\": 6.12}, \"FocalLength35efl\": {\"num\": 26}"
        `shouldBe` Right (Just 26)
      fl35 ", \"FocalLengthIn35mmFormat\": {\"num\": 28}, \"FocalLength35efl\": {\"num\": 4.25}"
        `shouldBe` Right (Just 28)
      -- A file gives 0 when it doesn't know it.
      fl35 (", \"FocalLengthIn35mmFormat\": {\"num\": 0}, \"ScaleFactor35efl\": {\"num\": 6.12}"
            <> ", \"FocalLength35efl\": {\"num\": 26}")
        `shouldBe` Right (Just 26)
      fl35 ", \"FocalLengthIn35mmFormat\": {\"num\": 0}, \"FocalLength35efl\": {\"num\": 4.25}"
        `shouldBe` Right Nothing
    it "keeps the zone of a time, or that it has none" $ \config -> do
      -- By its fields: equal times compare their instants, which
      -- don't tell a time without a zone from one in UTC.
      let dated value = "[{\"SourceFile\": \"a.jpg\",\
                        \ \"SubSecDateTimeOriginal\": {\"val\": \"" <> value <> "\"}}]"
          parsed value = map (fmap exactTime . exifCreateDate . exifFromRaw config) . rights
                         <$> parseExifs (dated value)
          at = LocalTime (fromGregorian 2012 3 5)
      parsed "2012:03:05 15:13:51.40+09:00" `shouldBe`
        Right [Just (at (TimeOfDay 15 13 51.4), Just 540)]
      parsed "2012:03:05 15:13:51Z" `shouldBe`
        Right [Just (at (TimeOfDay 15 13 51), Just 0)]
      parsed "2012:03:05 15:13:51.40" `shouldBe`
        Right [Just (at (TimeOfDay 15 13 51.4), Nothing)]
      parsed "2012:03:05 15:13:51" `shouldBe`
        Right [Just (at (TimeOfDay 15 13 51), Nothing)]
      parsed "0000:00:00 00:00:00" `shouldBe` Right [Nothing]
    it "takes a movie's date from the tag that has its zone" $ \config -> do
      let dates tags = map (fmap exactTime . exifCreateDate . exifFromRaw config) . rights
                       <$> parseExifs ("[{\"SourceFile\": \"a.mov\"" <> tags <> "}]")
          created = ", \"CreateDate\": {\"val\": \"2020:01:02 08:00:00\"}"
          creation = ", \"CreationDate\": {\"val\": \"2020:01:02 10:00:00+02:00\"}"
          original = ", \"DateTimeOriginal\": {\"val\": \"2020:01:02 09:00:00\"}"
          at h = LocalTime (fromGregorian 2020 1 2) (TimeOfDay h 0 0)
      dates created `shouldBe` Right [Just (at 8, Nothing)]
      dates (created <> creation) `shouldBe` Right [Just (at 10, Just 120)]
      dates (created <> creation <> original) `shouldBe` Right [Just (at 9, Nothing)]
      -- One that can't be read is passed over.
      dates (created <> ", \"CreationDate\": {\"val\": \"2020:01:02\"}") `shouldBe`
        Right [Just (at 8, Nothing)]
      dates (created <> ", \"DateTimeOriginal\": {\"val\": \"0000:00:00 00:00:00\"}") `shouldBe`
        Right [Just (at 8, Nothing)]
    it "gives a movie that plays on its side the sizes that it plays in" $ \config -> do
      let sizes mime rotation =
            map ((\e -> (exifWidth e, exifHeight e)) . exifFromRaw config) . rights
            <$> parseExifs ("[{\"SourceFile\": \"a.mov\"" <> mime
                            <> ", \"ImageWidth\": {\"val\": 320}"
                            <> ", \"ImageHeight\": {\"val\": 180}"
                            <> rotation <> "}]")
          ofType mime = ", \"MIMEType\": {\"val\": \"" <> mime <> "\"}"
          turned degrees = ", \"Rotation\": {\"desc\": \"Rotation\", \"val\": "
                           <> degrees <> "}"
          stored = Right [(Just 320, Just 180)]
          swapped = Right [(Just 180, Just 320)]
      sizes (ofType "video/quicktime") (turned "90") `shouldBe` swapped
      sizes (ofType "video/mp4") (turned "270") `shouldBe` swapped
      sizes (ofType "video/quicktime") (turned "0") `shouldBe` stored
      sizes (ofType "video/quicktime") (turned "180") `shouldBe` stored
      sizes (ofType "video/quicktime") "" `shouldBe` stored
      -- A picture is turned by its orientation, and keeps its sizes.
      sizes (ofType "image/heic") (turned "90") `shouldBe` stored
      sizes (ofType "image/jpeg") (turned "270") `shouldBe` stored
      -- A file of an unknown type is not known to be a movie.
      sizes "" (turned "90") `shouldBe` stored
      -- A camera's own tag of that name has a text. It is not read,
      -- and the file is still read.
      sizes (ofType "image/jpeg") (turned "\"Rotate 90 CW\"") `shouldBe` stored
      sizes (ofType "video/mp4") (turned "\"Rotate 90 CW\"") `shouldBe` stored
    it "works out the zone of a Nikon camera's clock" $ \config -> do
      let zones date zone summer =
            map (fmap (fmap timeZoneMinutes . etZone) . exifCreateDate . exifFromRaw config) . rights
            <$> parseExifs ("[{\"SourceFile\": \"a.mov\", " <> date
                            <> ", \"TimeZone\": {\"num\": 60, \"val\": \"" <> zone <> "\"}"
                            <> summer <> "}]")
          original = "\"DateTimeOriginal\": {\"val\": \"2020:07:02 09:00:00\"}"
          savings value = ", \"DaylightSavings\": {\"num\": 1, \"val\": \"" <> value <> "\"}"
      zones original "+01:00" (savings "Yes") `shouldBe` Right [Just (Just 120)]
      zones original "+01:00" (savings "No") `shouldBe` Right [Just (Just 60)]
      zones original "-08:00" (savings "Yes") `shouldBe` Right [Just (Just (-420))]
      zones original "+05:45" (savings "No") `shouldBe` Right [Just (Just 345)]
      -- Without Nikon's pair of fields: Canon's values, no field for
      -- the summer time, and a zone in another form.
      zones original "+01:00" (savings "On") `shouldBe` Right [Just Nothing]
      zones original "+01:00" "" `shouldBe` Right [Just Nothing]
      zones original "+01:00 (Somewhere)" (savings "No") `shouldBe` Right [Just Nothing]
      -- The zone that the time itself has wins.
      zones "\"SubSecDateTimeOriginal\": {\"val\": \"2020:07:02 09:00:00.5+09:00\"}"
            "+01:00" (savings "No") `shouldBe` Right [Just (Just 540)]
      -- Only the camera's own date is by its clock.
      zones "\"CreateDate\": {\"val\": \"2020:07:02 09:00:00\"}"
            "+01:00" (savings "No") `shouldBe` Right [Just Nothing]
    it "reports the errors from exiftool" $ \config ->
      parse config "[{\"SourceFile\": \"b.jpg\", \"Error\": {\"val\": \"File not found\"}}]"
        `shouldBe` Left "File not found"
    it "reports invalid values" $ \config -> do
      parse config "[{\"SourceFile\": \"b.jpg\", \"Orientation\": {\"num\": 9}}]"
        `shouldSatisfy` isLeft
      parse config "[{\"SourceFile\": \"b.jpg\", \"Orientation\": {\"num\": 1.5}}]"
        `shouldSatisfy` isLeft
    it "skips results without a file name" $ \config ->
      parse config "[{\"Model\": {\"val\": \"D850\"}}]"
        `shouldBe` Left "unexpected results: 0"
    it "reports invalid JSON" $ \config ->
      parse config "not json" `shouldSatisfy` isLeft

  describe "capture times" $ do
    let at h = LocalTime (fromGregorian 2012 3 5) (TimeOfDay h 13 51.4)
    it "encodes a time with its zone, if it has one" $ do
      toJSON (ExifTime (at 15) (Just (TimeZone 540 False "")))
        `shouldBe` String "2012-03-05 15:13:51.4+0900"
      toJSON (ExifTime (at 15) Nothing) `shouldBe` String "2012-03-05 15:13:51.4"
    it "orders a time without a zone as if it were in UTC" $ do
      let noZone = ExifTime (at 10) Nothing
      -- 11:13+02:00 is 09:13 UTC.
      compare noZone (ExifTime (at 11) (Just (TimeZone 120 False ""))) `shouldBe` GT
      compare noZone (ExifTime (at 10) (Just utc)) `shouldBe` EQ
      compare noZone (ExifTime (at 11) Nothing) `shouldBe` LT

  describe "JSON encoding" $ do
    it "encodes focal lengths" $ do
      toJSON (Prime 50) `shouldBe` object ["type" .= ("prime" :: Text), "focal" .= (50 :: Double)]
      toJSON (Zoom 24 70) `shouldBe`
        object [ "type" .= ("zoom" :: Text), "minFocal" .= (24 :: Double)
               , "maxFocal" .= (70 :: Double)]
    it "encodes apertures" $ do
      toJSON (FixedAperture 2) `shouldBe`
        object ["type" .= ("fixed" :: Text), "aperture" .= (2 :: Double)]
      toJSON (VariableAperture 3.5 5.6) `shouldBe`
        object [ "type" .= ("variable" :: Text), "minAperture" .= (3.5 :: Double)
               , "maxAperture" .= (5.6 :: Double)]
    it "encodes lens information" $ do
      let lens = unknownLens { liFL = Just (Prime 50), liSerial = Just (mkSym "123") }
          field k = parseMaybe (withObject "lens" (.: k)) (toJSON lens) :: Maybe Value
      field "name" `shouldBe` Just "unknown"
      field "focalLength" `shouldBe` Just (toJSON (Prime 50))
      field "aperture" `shouldBe` Just Null
      field "serial" `shouldBe` Just "123"
    it "encodes flash information" $
      toJSON (FlashInfo (Just FlashSourceInternal) (Just (mkSym "auto"))) `shouldBe`
        object ["source" .= (2 :: Int), "mode" .= ("auto" :: Text)]
    it "encodes exif times" $
      toJSON (exifDate 2024 3 5) `shouldBe` String "2024-03-05 00:00:00+0000"
    it "encodes exif information" $ do
      let exif = (def :: Exif) { exifCamera = Just (mkSym "Nikon")
                               , exifISO = Just 100
                               , exifCreateDate = Just (exifDate 2024 3 5) }
          field k = parseMaybe (withObject "exif" (.: k)) (toJSON exif) :: Maybe Value
      field "camera" `shouldBe` Just "Nikon"
      field "iso" `shouldBe` Just (Number 100)
      field "createDate" `shouldBe` Just "2024-03-05 00:00:00+0000"
      field "title" `shouldBe` Just Null
      field "lens" `shouldBe` Just (toJSON unknownLens)

  describe "Orientation JSON roundtrip" $ do
    -- Orientation has both ToJSON and FromJSON
    prop "toJSON/fromJSON roundtrip" $ \orientation ->
      decode (encode orientation) === Just (orientation :: Orientation)

    it "checks specific values" $ do
      decode (encode OrientationTopLeft) `shouldBe` Just OrientationTopLeft
      decode (encode OrientationRightBot) `shouldBe` Just OrientationRightBot

  describe "FlashSource JSON roundtrip" $ do
    prop "toJSON/fromJSON conversion matches parseFlashSource" $ \flashSource ->
      let encoded = encode flashSource
          asNumber = decode encoded :: Maybe Int
      in case asNumber of
           Just n  -> parseFlashSource n === Just (flashSource :: FlashSource)
           Nothing -> counterexample "Failed to decode as number" False

    it "checks specific mappings" $ do
      decode (encode FlashSourceNone) `shouldBe` Just (0 :: Int)
      decode (encode FlashSourceExternal) `shouldBe` Just (1 :: Int)
      decode (encode FlashSourceInternal) `shouldBe` Just (2 :: Int)

      parseFlashSource (0 :: Int) `shouldBe` Just FlashSourceNone
      parseFlashSource (1 :: Int) `shouldBe` Just FlashSourceExternal
      parseFlashSource (2 :: Int) `shouldBe` Just FlashSourceInternal

    it "checks that Maybe fields become null in JSON" $ do
      let province = mkSymbolizedItem ("CA"::Text)
          exif = def { exifCountry = Nothing, exifProvince = Just province }
          encoded = encode exif
          decoded = decode encoded :: Maybe Value
      case decoded of
        Just val -> do
            parseMaybe (withObject "test" (.: "country")) val `shouldBe` Just Null
            parseMaybe (withObject "test" (.: "province")) val `shouldBe` Just (String "CA")
        _ -> expectationFailure "Failed to decode as Value"

  describe "Orientation helpers" $ do
    it "tells the orientations that turn a picture on its side" $
      -- Orientations 5 to 8: a quarter turn, possibly mirrored.
      filter orientationTurnsSideways [minBound..maxBound] `shouldBe`
        [ OrientationLeftTop, OrientationRightTop
        , OrientationRightBot, OrientationLeftBot ]

  describe "Lens helpers" $ do
    let unknownNamedLens = LensInfo
          (mkSym "Unknown (Canon)")
          (mkSym "Canon EF 50mm")
          (Just (Prime 50))
          (Just (FixedAperture 1.8))
          (Just (mkSym "123"))
        zoomLens = LensInfo
          (mkSym "Canon EF 70-200mm")
          (mkSym "Canon EF 70-200mm")
          (Just (Zoom 70 200))
          (Just (VariableAperture 2.8 4.0))
          Nothing
        showLensType :: LensType -> String
        showLensType lt = case lt of
          LensPrime -> "prime"
          LensConstantApertureZoom -> "constant-zoom"
          LensVariableApertureZoom -> "variable-zoom"
          LensUnknown -> "unknown"
    it "chooses the most useful display name" $ do
      lensDisplayName unknownNamedLens `shouldBe` mkSym "Canon EF 50mm"
      lensDisplayName zoomLens `shouldBe` mkSym "Canon EF 70-200mm"

    it "formats short names and serials" $ do
      lensShortName unknownNamedLens `shouldBe` "Canon EF 50mm (#123)"
      lensShortName zoomLens `shouldBe` "Canon EF 70-200mm"

    it "classifies lens types" $ do
      showLensType (lensType (LensInfo (mkSym "prime") (mkSym "prime") (Just (Prime 50)) (Just (FixedAperture 1.8)) Nothing))
        `shouldBe` "prime"
      showLensType (lensType zoomLens) `shouldBe` "variable-zoom"
      case lensType (LensInfo (mkSym "fixed") (mkSym "fixed") (Just (Zoom 24 70)) (Just (FixedAperture 4.0)) Nothing) of
        LensConstantApertureZoom -> pure ()
        _ -> expectationFailure "Expected constant-zoom"
      showLensType (lensType (LensInfo (mkSym "unknown") (mkSym "unknown") Nothing Nothing Nothing))
        `shouldBe` "unknown"

  describe "promoteFileExif" $ do
    let sym = Just . mkSym
        withCountry c = def { exifCountry = sym c }
        names = setFromList . map mkSym
    it "gives the default exif for an image without files" $
      promoteFileExif Nothing Nothing [] Nothing [] `shouldBe` def
    it "takes a value from the first file that has it" $ do
      let country re se je mm me = exifCountry (promoteFileExif re se je mm me)
      -- The order is: the raw file, the sidecar, the processed files,
      -- the master movie, then the other movies.
      country (Just (withCountry "raw")) (Just (withCountry "sidecar"))
              [withCountry "jpeg 1", withCountry "jpeg 2"]
              (Just (withCountry "master movie")) [withCountry "movie"]
        `shouldBe` sym "raw"
      country (Just def) (Just (withCountry "sidecar")) [withCountry "jpeg 1"]
              Nothing [] `shouldBe` sym "sidecar"
      country (Just def) (Just def) [def, withCountry "jpeg 2"]
              (Just (withCountry "master movie")) [] `shouldBe` sym "jpeg 2"
      country Nothing Nothing [def] (Just (withCountry "master movie"))
              [withCountry "movie"] `shouldBe` sym "master movie"
      country Nothing Nothing [] (Just def) [def, withCountry "movie 2"]
        `shouldBe` sym "movie 2"
    it "takes each field on its own" $ do
      let raw = def { exifCountry = sym "raw", exifRating = Just 0 }
          sidecar = def { exifCountry = sym "sidecar", exifRating = Just 3
                        , exifTitle = sym "sidecar" }
          merged = promoteFileExif (Just raw) (Just sidecar) [] Nothing []
      (exifCountry merged, exifRating merged, exifTitle merged) `shouldBe`
        (sym "raw", Just 0, sym "sidecar")
    it "takes the orientation of the first file, even if it is the default one" $ do
      let turned = def { exifOrientation = OrientationRightTop }
      exifOrientation (promoteFileExif (Just def) Nothing [turned] Nothing [])
        `shouldBe` OrientationTopLeft
      exifOrientation (promoteFileExif Nothing Nothing [turned] Nothing [])
        `shouldBe` OrientationRightTop
    it "takes the lens name from the first file that knows it" $ do
      let raw = def { exifLens = unknownLens { liFL = Just (Prime 50) } }
          jpeg = def { exifLens = unknownLens { liName = mkSym "Lens B"
                                              , liFL = Just (Prime 35) } }
          lens = exifLens (promoteFileExif (Just raw) Nothing [jpeg] Nothing [])
      (liName lens, liFL lens) `shouldBe` (mkSym "Lens B", Just (Prime 50))
    it "combines the people, keywords and warnings of all files" $ do
      let raw = def { exifPeople = names ["Alice"], exifKeywords = names ["sea", "Bob"]
                    , exifWarning = setFromList ["raw warning"] }
          jpeg = def { exifPeople = names ["Bob"], exifKeywords = names ["sky"]
                     , exifWarning = setFromList ["jpeg warning"] }
          merged = promoteFileExif (Just raw) Nothing [jpeg] Nothing []
      exifPeople merged `shouldBe` names ["Alice", "Bob"]
      -- A keyword that is a person in another file is a person.
      exifKeywords merged `shouldBe` names ["sea", "sky"]
      exifWarning merged `shouldBe` setFromList ["raw warning", "jpeg warning"]
    it "never takes the MIME type, which is each file's own" $ do
      let jpeg = def { exifMimeType = sym "image/jpeg" }
      exifMimeType (promoteFileExif Nothing Nothing [jpeg] Nothing []) `shouldBe` Nothing

  describe "mergeFileExifs" $ do
    let sym = Just . mkSym
        filesOf field notes = [ e | (f, (_, e)) <- notes, f == field ]
    it "names the file each value comes from" $ do
      let raw = def { exifProvince = sym "Province A", exifRating = Just 0 }
          sidecar = def { exifProvince = sym "Province Á", exifRating = Just 3
                        , exifTitle = sym "Title" }
          jpeg = def { exifTitle = sym "Title", exifCity = sym "City A" }
          movie = def { exifCity = sym "City B", exifCaption = sym "Caption" }
          (_, notes) = runWriter $
            mergeFileExifs (\field (name, _) -> tell [(field, name)]) snd
              (Just ("raw", raw)) (Just ("sidecar", sidecar)) [("jpeg", jpeg)]
              (Just ("movie", movie)) []
          from field = [ name | (f, name) <- notes, f == field ] :: [Text]
      map from [FieldProvince, FieldRating, FieldTitle, FieldCity, FieldCaption, FieldCountry]
        `shouldBe` [["raw"], ["raw"], ["sidecar"], ["jpeg"], ["movie"], []]
    it "names the first file that knows the lens" $ do
      let raw = def { exifLens = unknownLens { liName = mkSym "Lens A" } }
          jpeg = def { exifLens = unknownLens { liName = mkSym "Lens B" } }
          (merged, notes) = mergeNoted [raw, jpeg]
      liName (exifLens merged) `shouldBe` mkSym "Lens A"
      filesOf FieldLensName notes `shouldBe` [raw]
    it "names the file of the lens specification when it names the lens" $ do
      let raw = def { exifLens = unknownLens { liName = mkSym "Unknown (35)" } }
          jpeg = def { exifLens = unknownLens { liSpec = mkSym "35mm F1.8" } }
          (merged, notes) = mergeNoted [raw, jpeg]
      liName (exifLens merged) `shouldBe` mkSym "35mm F1.8"
      (filesOf FieldLensName notes, filesOf FieldLensSpec notes) `shouldBe` ([jpeg], [jpeg])
    it "names every file that has people, keywords or warnings" $ do
      let raw = def { exifPeople = setFromList [mkSym "Alice"] }
          jpeg = def { exifPeople = setFromList [mkSym "Alice"]
                     , exifKeywords = setFromList [mkSym "Alice"] }
          (_, notes) = mergeNoted [raw, jpeg]
      -- The jpeg's keyword is a person, so it is no keyword.
      (filesOf FieldPeople notes, filesOf FieldKeywords notes) `shouldBe` ([raw, jpeg], [])
    it "names a file for every field but the MIME type, when one file has them all" $ do
      let full = Exif { exifPeople = setFromList [mkSym "Alice"]
                      , exifKeywords = setFromList [mkSym "sea"]
                      , exifCountry = sym "Country A", exifProvince = sym "Province A"
                      , exifCity = sym "City A", exifLocation = sym "Place A"
                      , exifCamera = sym "Cam A", exifModel = sym "Model A"
                      , exifSerial = sym "1"
                      , exifLens = LensInfo (mkSym "Lens A") (mkSym "35mm F1.8")
                                            (Just (Prime 35)) (Just (FixedAperture 1.8))
                                            (sym "lens 1")
                      , exifOrientation = OrientationRightTop
                      , exifCreateDate = Just (zonedExifTime (ZonedTime (LocalTime (fromGregorian 2024 6 1)
                                                                              (TimeOfDay 10 0 0))
                                                                   (TimeZone 0 False "")))
                      , exifTitle = sym "Title", exifCaption = sym "Caption"
                      , exifAperture = Just 1.8, exifFocalLength = Just 35
                      , exifFL35mm = Just 52.5, exifISO = Just 100
                      , exifSSpeedDesc = sym "1/250", exifSSpeedVal = Just 0.004
                      , exifShutterCount = Just 1000, exifMimeType = sym "image/jpeg"
                      , exifRating = Just 3
                      , exifFlashInfo = FlashInfo (Just FlashSourceExternal) (sym "on")
                      , exifWidth = Just 6000, exifHeight = Just 4000, exifMegapixels = Just 24
                      , exifMake = sym "Make A", exifLensMake = sym "Lens make A"
                      , exifWarning = setFromList ["warning"]
                      }
          (_, notes) = mergeNoted [full]
      sort (map fst notes) `shouldBe` filter (/= FieldMimeType) [minBound .. maxBound]
    it "has a field for each field of an exif" $
      -- The lens has five fields of its own, and the flash two.
      length [minBound .. maxBound :: ExifField]
        `shouldBe` length (constrFields (toConstr (def :: Exif))) + 4 + 1
    it "takes each value from the file it names" $ property $ \exifs ->
      let (merged, notes) = mergeNoted exifs
          -- The lens name may be the file's lens specification.
          sameValue FieldLensName e =
            property $ liName (exifLens merged) `elem` [liName (exifLens e), liSpec (exifLens e)]
          sameValue field e = shownField field merged === shownField field e
      in conjoin [ counterexample (show field) (sameValue field e)
                 | (field, (_, e)) <- notes, field `notElem` setFields ]
    it "names one file per value, and none for a value no file has" $ property $ \exifs ->
      let (merged, notes) = mergeNoted exifs
      in conjoin [ counterexample (show field) $
                   let named = filesOf field notes
                   in if hasDefault field merged && all (hasDefault field) exifs
                        then named === []
                        else length named === 1
                 | field <- [minBound .. maxBound]
                 , field `notElem` (FieldMimeType : FieldOrientation : setFields) ]
    it "names the first file for the orientation, which every file has" $ property $ \exifs ->
      filesOf FieldOrientation (snd (mergeNoted exifs)) === take 1 exifs
    it "names the first file that has a value" $ property $ \exifs ->
      let (merged, notes) = mergeNoted exifs
          name = liName (exifLens merged)
          -- The files before a lens name's file don't know the name,
          -- nor the specification if it is the name.
          firstFile FieldLensName earlier e
            | liName (exifLens e) == name = all (hasDefault FieldLensName) earlier
            | otherwise = all (hasDefault FieldLensSpec) earlier
          firstFile field earlier _ = all (hasDefault field) earlier
      in conjoin [ counterexample (show field) $ firstFile field earlier e
                 | (field, (earlier, e)) <- notes
                 , field `notElem` (FieldOrientation : setFields) ]
    it "names the files that have people, keywords or warnings, in order" $ property $ \exifs ->
      let (merged, notes) = mergeNoted exifs
          people = exifPeople merged
          keywords = (`difference` people) . exifKeywords
          having part = filter (not . null . part) exifs
      in conjoin
           [ filesOf FieldPeople notes === having exifPeople
           , filesOf FieldKeywords notes === having keywords
           , filesOf FieldWarnings notes === having exifWarning
           , unions (map exifPeople exifs) === people
           , unions (map keywords exifs) === exifKeywords merged
           , unions (map exifWarning exifs) === exifWarning merged
           ]
    it "never names a file for the MIME type" $ property $ \exifs ->
      filesOf FieldMimeType (snd (mergeNoted exifs)) === []

  describe "componentsExif" $ do
    -- The fields that only the first component gives.
    let fromFirst = [ FieldCountry, FieldProvince, FieldCity, FieldLocation
                    , FieldCamera, FieldModel, FieldSerial, FieldMake
                    , FieldLensName, FieldLensSpec, FieldLensFL, FieldLensAperture
                    , FieldLensSerial, FieldLensMake, FieldCreateDate ]
    it "gives the first component's date, camera, lens and place" $ property $ \firstExif others ->
      let given = componentsExif (firstExif :| others)
      in conjoin [ counterexample (show field) $
                   shownField field given === shownField field firstExif
                 | field <- fromFirst ]
    it "gives the people of all the components" $ property $ \firstExif others ->
      exifPeople (componentsExif (firstExif :| others)) ===
        unions (map exifPeople (firstExif : others))
    it "gives the keywords of all the components, but for those naming a person" $
      property $ \firstExif others ->
        let exifs = firstExif : others
            given = componentsExif (firstExif :| others)
        in exifKeywords given ===
             unions (map exifKeywords exifs) `difference` exifPeople given
    it "leaves out a keyword of one component that is a person of another" $ do
      let named = setFromList . map mkSym
          given = componentsExif (def { exifKeywords = named ["Ann", "Sea"] } :|
                                  [def { exifPeople = named ["Ann"] }])
      (exifPeople given, exifKeywords given) `shouldBe` (named ["Ann"], named ["Sea"])
    it "gives each exposure value that all the components have the same" $
      forAll genExposures $ \exifs ->
        let given = componentsExif exifs
        in checkCoverage $
           cover 10 (isJust (exifISO given)) "shared" $
           cover 10 (isNothing (exifISO given)) "not shared" $
           sharesExposure exifs
    it "gives the two forms of the shutter speed together, or neither" $
      forAll genExposures $ \exifs ->
        let given = componentsExif exifs
        in checkCoverage $
           cover 5 (isJust (exifSSpeedVal given)) "shared" $
           cover 5 (speedForms given == (Nothing, Nothing)) "not shared" $
           sharesSpeed exifs
    it "gives the exposure values of any components in the same way" $
      property $ \firstExif others ->
        let exifs = firstExif :| others
        in conjoin [sharesExposure exifs, sharesSpeed exifs]
    it "shares no value that one component lacks" $ do
      let exposed = def { exifISO = Just 100, exifAperture = Just 8
                        , exifSSpeedDesc = Just (mkSym "1/250"), exifSSpeedVal = Just 0.004 }
          given = componentsExif (exposed :| [exposed { exifISO = Nothing, exifSSpeedVal = Nothing }])
      (exifISO given, exifAperture given, exifSSpeedDesc given, exifSSpeedVal given)
        `shouldBe` (Nothing, Just 8, Nothing, Nothing)
      -- Nor one form of the shutter speed, when the other is lacking.
      let textless = componentsExif (exposed :| [exposed { exifSSpeedDesc = Nothing }])
      (exifSSpeedDesc textless, exifSSpeedVal textless) `shouldBe` (Nothing, Nothing)
    it "gives nothing else" $ property $ \firstExif others ->
      let given = componentsExif (firstExif :| others)
          exposure = [ FieldAperture, FieldFocalLength, FieldFL35mm, FieldISO
                     , FieldSSpeedDesc, FieldSSpeedVal ]
      in conjoin [ counterexample (show field) (hasDefault field given)
                 | field <- [minBound .. maxBound]
                 , field `notElem` (FieldPeople : FieldKeywords : exposure ++ fromFirst) ]
    it "is what a composite image with nothing of its own gets" $ property $ \firstExif others ->
      fillCompositeExif (firstExif :| others) def === componentsExif (firstExif :| others)

  describe "fillCompositeExif" $ do
    let date d = Just (zonedExifTime (ZonedTime (LocalTime (fromGregorian 2024 6 d) (TimeOfDay 10 0 0)) (TimeZone 0 False "")))
        lens = LensInfo (mkSym "Lens A") (mkSym "Lens A") (Just (Prime 50)) Nothing Nothing
        component = def { exifCreateDate = date 1
                        , exifCamera = Just (mkSym "Cam A")
                        , exifModel = Just (mkSym "Model A")
                        , exifSerial = Just (mkSym "1")
                        , exifMake = Just (mkSym "Make A")
                        , exifLens = lens
                        , exifLensMake = Just (mkSym "Lens make A")
                        , exifCountry = Just (mkSym "Country A")
                        , exifCity = Just (mkSym "City A")
                        , exifPeople = setFromList [mkSym "Person A"]
                        , exifKeywords = setFromList [mkSym "Keyword A"]
                        , exifWidth = Just 6000
                        , exifHeight = Just 4000
                        , exifOrientation = OrientationRightTop
                        , exifISO = Just 100
                        }
    it "takes the date, camera, lens and place the composite lacks" $ do
      let filled = fillCompositeExif (component :| []) def
      exifCreateDate filled `shouldBe` exifCreateDate component
      (exifCamera filled, exifModel filled, exifSerial filled, exifMake filled) `shouldBe`
        (exifCamera component, exifModel component, exifSerial component, exifMake component)
      (exifLens filled, exifLensMake filled) `shouldBe` (lens, exifLensMake component)
      (exifCountry filled, exifCity filled) `shouldBe` (exifCountry component, exifCity component)
    it "takes them from the first component only" $ do
      -- A second component that differs only in these.
      let other = component { exifCreateDate = date 9
                            , exifCamera = Just (mkSym "Cam Z")
                            , exifLensMake = Just (mkSym "Lens make Z")
                            , exifProvince = Just (mkSym "Province Z")
                            }
      fillCompositeExif (component :| [other]) def `shouldBe`
        fillCompositeExif (component :| []) def
      -- Not even a field that the first component lacks.
      exifProvince (fillCompositeExif (component :| [other]) def) `shouldBe` Nothing
      exifCreateDate (fillCompositeExif (other :| [component]) def) `shouldBe` date 9
    it "never takes the size, orientation, title, caption or rating" $ do
      let judged = component { exifTitle = Just (mkSym "Title A")
                             , exifCaption = Just (mkSym "Caption A")
                             , exifRating = Just 5 }
          filled = fillCompositeExif (judged :| []) def
      (exifWidth filled, exifHeight filled) `shouldBe` (Nothing, Nothing)
      exifOrientation filled `shouldBe` OrientationTopLeft
      (exifTitle filled, exifCaption filled, exifRating filled)
        `shouldBe` (Nothing, Nothing, Nothing)
    it "takes each shared exposure value that the composite lacks" $ do
      let exposed = def { exifISO = Just 100, exifAperture = Just 8
                        , exifFocalLength = Just 50, exifFL35mm = Just 75
                        , exifSSpeedDesc = Just (mkSym "1/250"), exifSSpeedVal = Just 0.004 }
          slower = exposed { exifSSpeedDesc = Just (mkSym "1/60"), exifSSpeedVal = Just (1/60) }
          exposure e = ( exifISO e, exifAperture e, exifFocalLength e, exifFL35mm e
                       , exifSSpeedDesc e, exifSSpeedVal e )
      exposure (fillCompositeExif (exposed :| [exposed]) def) `shouldBe` exposure exposed
      -- A stack of two shutter speeds has an ISO, and no shutter speed.
      exposure (fillCompositeExif (exposed :| [slower]) def)
        `shouldBe` (Just 100, Just 8, Just 50, Just 75, Nothing, Nothing)
      -- Each value of its own stays; the others are taken.
      exposure (fillCompositeExif (exposed :| []) def { exifISO = Just 400, exifFL35mm = Just 28 })
        `shouldBe` (Just 400, Just 8, Just 50, Just 28, Just (mkSym "1/250"), Just 0.004)
    it "takes the shutter speed only when the composite has neither of its forms" $ do
      let exposed = def { exifSSpeedDesc = Just (mkSym "1/250"), exifSSpeedVal = Just 0.004 }
          forms e = (exifSSpeedDesc e, exifSSpeedVal e)
          ownText = def { exifSSpeedDesc = Just (mkSym "1/60") }
          ownNumber = def { exifSSpeedVal = Just 2 }
      map (forms . fillCompositeExif (exposed :| [])) [ownText, ownNumber]
        `shouldBe` [forms ownText, forms ownNumber]
    it "keeps every value of the composite's own" $
      property $ \firstExif others composite ->
        let filled = fillCompositeExif (firstExif :| others) composite
            own = [ field | field <- [minBound .. maxBound]
                          , field `notElem` [FieldPeople, FieldKeywords]
                          , not (hasDefault field composite) ]
            unchanged field =
              counterexample (show field) $
                shownField field filled === shownField field composite
        in conjoin $
             map unchanged own ++
             [ counterexample "people" $
                 exifPeople composite `difference` exifPeople filled === mempty
             , counterexample "keywords" $
                 exifKeywords composite `difference`
                   (exifKeywords filled `union` exifPeople filled) === mempty
             ]
    it "adds the people and keywords of every component to the composite's own" $ do
      let named = setFromList . map mkSym
          other = def { exifPeople = named ["Person B"], exifKeywords = named ["Keyword B"] }
          composite = def { exifPeople = named ["Person C"], exifKeywords = named ["Keyword C"] }
          filled = fillCompositeExif (component :| [other]) composite
      exifPeople filled `shouldBe` named ["Person A", "Person B", "Person C"]
      exifKeywords filled `shouldBe` named ["Keyword A", "Keyword B", "Keyword C"]
    it "keeps a person out of the keywords, whichever side names it" $ do
      let named = setFromList . map mkSym
          tagged people keywords = def { exifPeople = named people, exifKeywords = named keywords }
          tags e = (exifPeople e, exifKeywords e)
      -- A keyword of the composite that is a person of a component.
      tags (fillCompositeExif (tagged ["Ann"] [] :| []) (tagged [] ["Ann", "Sea"]))
        `shouldBe` (named ["Ann"], named ["Sea"])
      -- A keyword of a component that is a person of the composite.
      tags (fillCompositeExif (tagged [] ["Ann", "Sea"] :| []) (tagged ["Ann"] []))
        `shouldBe` (named ["Ann"], named ["Sea"])
    it "changes nothing when filling a second time" $ property $ \firstExif others composite ->
      let components = firstExif :| others
          filled = fillCompositeExif components composite
      in fillCompositeExif components filled === filled
    it "keeps what the composite has, taking each group whole or not at all" $ do
      let composite = def { exifCreateDate = date 5
                          , exifModel = Just (mkSym "Model B")
                          , exifLens = unknownLens { liFL = Just (Prime 24) }
                          , exifLocation = Just (mkSym "Place B")
                          }
          -- A component with nothing else to give.
          groupsOnly = component { exifPeople = mempty, exifKeywords = mempty
                                 , exifISO = Nothing }
          filled = fillCompositeExif (groupsOnly :| []) composite
      filled `shouldBe` composite
    it "fills each group on its own" $ do
      let composite = def { exifCreateDate = date 5
                          , exifCamera = Just (mkSym "Cam B")
                          }
          filled = fillCompositeExif (component :| []) composite
      exifCreateDate filled `shouldBe` date 5
      -- The camera is the composite's own, without the component's
      -- serial number or make.
      (exifCamera filled, exifModel filled, exifSerial filled, exifMake filled) `shouldBe`
        (Just (mkSym "Cam B"), Nothing, Nothing, Nothing)
      -- The lens and the place come from the component.
      (exifLens filled, exifLensMake filled) `shouldBe` (lens, exifLensMake component)
      (exifCountry filled, exifCity filled) `shouldBe` (exifCountry component, exifCity component)
    it "keeps a group whole when the composite has any one of its fields" $ do
      let sym = Just (mkSym "B")
          camera e = (exifCamera e, exifModel e, exifSerial e, exifMake e)
          place e = (exifCountry e, exifProvince e, exifCity e, exifLocation e)
          lensOf e = (exifLens e, exifLensMake e)
          sameCamera a b = camera a == camera b
          samePlace a b = place a == place b
          sameLens a b = lensOf a == lensOf b
          -- A composite with one field of a group, and that group.
          composites =
            [ (def { exifCamera = sym }, sameCamera), (def { exifModel = sym }, sameCamera)
            , (def { exifSerial = sym }, sameCamera), (def { exifMake = sym }, sameCamera)
            , (def { exifCountry = sym }, samePlace), (def { exifProvince = sym }, samePlace)
            , (def { exifCity = sym }, samePlace), (def { exifLocation = sym }, samePlace)
            , (def { exifLensMake = sym }, sameLens)
            , (def { exifLens = unknownLens { liSerial = sym } }, sameLens)
            ]
      forM_ composites $ \(composite, sameGroup) ->
        fillCompositeExif (component :| []) composite `shouldSatisfy` sameGroup composite

  describe "fillCompositeExifWith" $ do
    let fillNoted component composite =
          runWriter $ fillCompositeExifWith (\field () -> tell [field]) () component composite
        -- Composites lacking whole groups of fields (a generated exif
        -- rarely lacks the camera, the lens or the place), and any
        -- composites.
        genComposite = oneof [genExif, genExif >>= lackGroups]
        lackGroups e = do
          exposure <- arbitrary
          date <- arbitrary
          camera <- arbitrary
          lens <- arbitrary
          place <- arbitrary
          let onlyIf c f = if c then f else id
          return . onlyIf exposure (\x -> x { exifAperture = Nothing, exifFocalLength = Nothing
                                            , exifFL35mm = Nothing, exifISO = Nothing
                                            , exifSSpeedDesc = Nothing
                                            , exifSSpeedVal = Nothing })
                 . onlyIf date (\x -> x { exifCreateDate = Nothing })
                 . onlyIf camera (\x -> x { exifCamera = Nothing, exifModel = Nothing
                                          , exifSerial = Nothing, exifMake = Nothing })
                 . onlyIf lens (\x -> x { exifLens = unknownLens, exifLensMake = Nothing })
                 . onlyIf place (\x -> x { exifCountry = Nothing, exifProvince = Nothing
                                         , exifCity = Nothing, exifLocation = Nothing })
                 $ e
    it "names the fields the composite takes from its component" $ do
      let component = def { exifCountry = Just (mkSym "Country A")
                           , exifCity = Just (mkSym "City A")
                           , exifCamera = Just (mkSym "Cam A")
                           , exifISO = Just 100
                           , exifWidth = Just 6000
                           }
          composite = def { exifModel = Just (mkSym "Model B") }
      snd (fillNoted component composite) `shouldBe` [FieldISO, FieldCountry, FieldCity]
    it "names the people and keywords when the components give any" $ do
      let named = setFromList . map mkSym
          tagged people keywords = def { exifPeople = named people, exifKeywords = named keywords }
          notedFor component composite = snd (fillNoted component composite)
      notedFor (tagged ["Ann"] ["Sea"]) def `shouldBe` [FieldPeople, FieldKeywords]
      -- Also when the composite has them already, as a file that
      -- repeats another's people is named (see 'mergeFileExifs').
      notedFor (tagged ["Ann"] []) (tagged ["Ann"] []) `shouldBe` [FieldPeople]
      -- Not for a keyword that the composite has as a person.
      notedFor (tagged [] ["Ann"]) (tagged ["Ann"] []) `shouldBe` []
    it "takes each field it names from the component" $ property $ \component -> forAll genComposite $ \composite ->
      let (filled, fields) = fillNoted component composite
          -- The people and the keywords are added, the others replaced.
          takenFrom FieldPeople =
            property (null (exifPeople component `difference` exifPeople filled))
          takenFrom FieldKeywords =
            property (not (null (exifKeywords component `intersection` exifKeywords filled)))
          takenFrom field = shownField field filled === shownField field component
      in conjoin [ counterexample (show field) (takenFrom field) | field <- fields ]
    it "names each field the composite takes, once" $ property $ \component -> forAll genComposite $ \composite ->
      let (filled, fields) = fillNoted component composite
          added = [FieldPeople, FieldKeywords]
      in conjoin
           [ filter (`notElem` added) (sort fields) ===
               [ field | field <- [minBound .. maxBound], field `notElem` added
                       , shownField field filled /= shownField field composite ]
           -- People or keywords that the composite gets are named.
           , counterexample "people" $
               exifPeople filled == exifPeople composite || FieldPeople `elem` fields
           , counterexample "keywords" $
               null (exifKeywords filled `difference` exifKeywords composite) ||
               FieldKeywords `elem` fields
           , counterexample "once" $ fields === ordNub fields
           ]

  describe "Person formatting" $ do
    it "formats slash and space-separated names" $ do
      formatPerson False "Doe/John" `shouldBe` "John Doe"
      formatPerson True "Doe/John" `shouldBe` "John D."
      formatPerson False "John Doe" `shouldBe` "John Doe"
      formatPerson False "SingleName" `shouldBe` "SingleName"

  describe "NFData" $ do
    it "forces previously skipped exif fields" $ do
      evaluate (rnf (def :: Exif)) `shouldReturn` ()
      evaluate (rnf (def { exifMake = Just (error "make") } :: Exif))
        `shouldThrow` anyErrorCall
      evaluate (rnf (def { exifLensMake = Just (error "lensmake") } :: Exif))
        `shouldThrow` anyErrorCall

  describe "FlashSource parseFlashSource function" $ do
    it "handles valid values" $ do
      parseFlashSource (0 :: Int) `shouldBe` Just FlashSourceNone
      parseFlashSource (1 :: Int) `shouldBe` Just FlashSourceExternal
      parseFlashSource (2 :: Int) `shouldBe` Just FlashSourceInternal

    it "handles invalid values" $ do
      parseFlashSource (3 :: Int) `shouldBe` Nothing
      parseFlashSource (-1 :: Int) `shouldBe` Nothing
      parseFlashSource (999 :: Int) `shouldBe` Nothing
