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

module Repository.BuildSpec (spec) where

import           Data.Char        (isDigit)
import           Data.Default
import           Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map         as Map
import qualified Data.Set         as Set
import qualified Data.Text        as Text
import qualified Data.Text.Short  as TS
import           Data.Time (LocalTime (..), TimeOfDay (..), ZonedTime (..),
                            hoursToTimeZone, midnight, showGregorian)
import           Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import           Test.QuickCheck   (Gen, arbitrary, choose, elements,
                                    forAll, listOf, oneof, (===))

import           Exif
import           Pics              (imageViewSource)
import           Repository
import           Repository.Build
import           System.Posix.Types (FileOffset)
import           TestImport
import           Utils.Timestamp    (Timestamp (..), timestampFromPOSIX)

parentSym :: SymbolizedItem
parentSym = mkSym "/pics/folder"

runLoad :: Config -> Bool -> InodeInfo -> Image
runLoad config isSource =
  loadImage config "folder" parentSym isSource Map.empty

runLoadExif :: Config -> Bool -> InodeInfo -> Map Text EExif -> Image
runLoadExif config isSource ii cache =
  loadImage config "folder" parentSym isSource cache ii

withProdNameRegexes :: Config -> Config
withProdNameRegexes config =
  config
    { cfgRangeRegex = fromMaybe (cfgRangeRegex config) $
        mkRegex "^(.*_)([0-9]+)-([0-9]+)$"
    , cfgCopyRegex = fromMaybe (cfgCopyRegex config) $
        mkRegex "^(.*)(-(close_view|copy_|publish|published|aspect_change))$"
    }

-- | Checks that a finished folder's links go both ways: a composite
-- image lists a component exactly when the component lists it.
linksAreConsistent :: PicDir -> Expectation
linksAreConsistent dir =
  forM_ (pdImages dir) $ \img -> do
    let name = imgName img
        roleOf n = imgRole <$> Map.lookup n (pdImages dir)
    case imgRole img of
      CompositeOf _ components ->
        forM_ components $ \c -> case roleOf c of
          Just (ComponentOf composites) -> toList composites `shouldContain` [name]
          other -> expectationFailure $ show c ++ " is not a component: " ++ show other
      ComponentOf composites ->
        forM_ composites $ \c -> case roleOf c of
          Just (CompositeOf _ components) -> components `shouldContain` [name]
          other -> expectationFailure $ show c ++ " is not a composite: " ++ show other
      PlainImage -> return ()

-- | Changes to an exif, for the pictures of the cover tests.
rated :: Int -> Exif -> Exif
rated n e = e { exifRating = Just n }

people, keywords :: [Text] -> Exif -> Exif
people names e = e { exifPeople = Set.fromList (map mkSym names) }
keywords words' e = e { exifKeywords = Set.fromList (map mkSym words') }

titled, captioned :: Exif -> Exif
titled e = e { exifTitle = Just (mkSym "A title") }
captioned e = e { exifCaption = Just (mkSym "A caption") }

-- | Any day whose year has four digits, as dates are written in names.
genFourDigitDay :: Gen Day
genFourDigitDay =
  ModifiedJulianDay <$> choose (toModifiedJulianDay (fromGregorian 0 1 1),
                                toModifiedJulianDay (fromGregorian 9999 12 31))

-- | Text that may hold dates (real ones or not) anywhere, among
-- digits, dashes and words, as folders' names do.
genDatedText :: Gen Text
genDatedText = Text.concat <$> listOf (oneof
  [ pack . showGregorian <$> genFourDigitDay
  , elements ["2024-02-30", "2024-13-01", "1", "12", "-", " ", "_", "trip"]
  ])

-- | A file's time, as a scan reads it, at 12:30 UTC of a day.
fileTimeOn :: Integer -> Int -> Int -> Timestamp
fileTimeOn y m d =
  timestampFromPOSIX . utcTimeToPOSIXSeconds $
    UTCTime (fromGregorian y m d) (12 * 3600 + 30 * 60)

-- | A file with the given modification and change times.
fileWithTimes :: Text -> Timestamp -> Timestamp -> File
fileWithTimes name mtime ctime =
  (simpleFile name) { fileMTime = mtime, fileCTime = ctime }

-- | A file's inode with the given modification and change times.
inodeWithTimes :: FilePath -> Timestamp -> Timestamp -> InodeInfo
inodeWithTimes name mtime ctime =
  (mkInode name) { inodeMTime = mtime, inodeCTime = ctime }

-- | A folder's stored counts: unprocessed, standalone, processed and
-- movies.
folderCounts :: PicDir -> (Int, Int, Int, Int)
folderCounts dir = let s = pdStats dir in (sRaw s, sStandalone s, sProcessed s, sMovies s)

-- | A folder's stored sizes: raw, processed, standalone and movies.
folderSizes :: PicDir -> (FileOffset, FileOffset, FileOffset, FileOffset)
folderSizes dir =
  let s = pdStats dir in (sRawSize s, sProcSize s, sStandaloneSize s, sMovieSize s)

spec :: Spec
spec = parallel $ do
  describe "build file from inode" $ do
    it "builds a file from an inode with no subdirs" $ \_ -> do
      let ii = InodeInfo "file.jpg" [] False (Timestamp 1) (Timestamp 2) 0
          exif = def
          f = mkFileFromInode (mkSym "/pics/2022") ii exif
      fileName f `shouldBe` "file.jpg"
      fileParent f `shouldBe` mkSym "/pics/2022"
      fileDirs f `shouldBe` mkSym ""
      fileMTime f `shouldBe` Timestamp 1
      fileCTime f `shouldBe` Timestamp 2
      fileSize f `shouldBe` 0
      fileExif f `shouldBe` exif
      fileFullPath f `shouldBe` "/pics/2022/file.jpg"
      fileRelPath f `shouldBe` "file.jpg"
    it "builds a file from an inode" $ \_ -> do
      let ii = InodeInfo "file.jpg" ["subdir", "dir"] False (Timestamp 1) (Timestamp 2) 0
          exif = def
          f = mkFileFromInode (mkSym "/pics/2022") ii exif
      fileName f `shouldBe` "file.jpg"
      fileParent f `shouldBe` mkSym "/pics/2022"
      fileDirs f `shouldBe` mkSym "dir/subdir"
      fileMTime f `shouldBe` Timestamp 1
      fileCTime f `shouldBe` Timestamp 2
      fileSize f `shouldBe` 0
      fileExif f `shouldBe` exif
      fileFullPath f `shouldBe` "/pics/2022/dir/subdir/file.jpg"
      fileRelPath f `shouldBe` "dir/subdir/file.jpg"

  describe "hintFromDateRange" $ do
    let day d = LocalTime (fromGregorian 2024 6 d) midnight
        range a b = Just (day a, day b)
    it "gives nothing without a date range" $ \_ ->
      hintFromDateRange Nothing `shouldBe` Nothing
    it "gives nothing for a same-day span" $ \_ ->
      hintFromDateRange (range 1 1) `shouldBe` Nothing
    it "gives nothing for a two-day span" $ \_ ->
      hintFromDateRange (range 1 3) `shouldBe` Nothing
    it "gives several days for a three-day span" $ \_ ->
      hintFromDateRange (range 1 4) `shouldBe` Just SeveralDays
    it "gives several days for a six-day span" $ \_ ->
      hintFromDateRange (range 1 7) `shouldBe` Just SeveralDays
    it "gives a week or more for a seven-day span" $ \_ ->
      hintFromDateRange (range 1 8) `shouldBe` Just AWeekOrMore
    it "gives a week or more for a longer span" $ \_ ->
      hintFromDateRange (range 1 15) `shouldBe` Just AWeekOrMore

  describe "hintFromPicCount" $ do
    it "starts at 52 pictures, as documented" $ \_ ->
      hintMinPics `shouldBe` 52
    it "gives nothing for an empty folder" $ \_ ->
      hintFromPicCount 0 `shouldBe` Nothing
    it "gives nothing just below the minimum" $ \_ ->
      hintFromPicCount (hintMinPics - 1) `shouldBe` Nothing
    it "gives many pictures at the minimum" $ \_ ->
      hintFromPicCount hintMinPics `shouldBe` Just ManyPictures
    it "gives many pictures above the minimum" $ \_ ->
      hintFromPicCount (hintMinPics * 10) `shouldBe` Just ManyPictures

  describe "eventHint" $ do
    let day d = LocalTime (fromGregorian 2024 6 d) midnight
        range a b = Just (day a, day b)
        tooFew = hintMinPics - 1
        enough = hintMinPics
    it "gives nothing for few pictures of a short span, or of no date" $ \_ -> do
      eventHint (range 1 3) tooFew `shouldBe` Nothing
      eventHint Nothing tooFew `shouldBe` Nothing
    it "gives many pictures for those of a short span, or of no date" $ \_ -> do
      eventHint (range 1 1) enough `shouldBe` Just ManyPictures
      eventHint (range 1 3) enough `shouldBe` Just ManyPictures
      eventHint Nothing enough `shouldBe` Just ManyPictures
    it "prefers the hint of the dates to the one of the count" $ \_ -> do
      eventHint (range 1 4) enough `shouldBe` Just SeveralDays
      eventHint (range 1 8) enough `shouldBe` Just AWeekOrMore
    it "keeps the hint of the dates for few pictures" $ \_ -> do
      eventHint (range 1 4) tooFew `shouldBe` Just SeveralDays
      eventHint (range 1 8) 0 `shouldBe` Just AWeekOrMore

  describe "leadingDate" $ do
    it "reads a date, and gives the rest of the text" $ \_ -> do
      leadingDate "2024-07-11 Norway" `shouldBe` Just (fromGregorian 2024 7 11, " Norway")
      leadingDate "2024-07-11" `shouldBe` Just (fromGregorian 2024 7 11, "")
    it "gives nothing for a text that doesn't start with a date" $ \_ -> do
      leadingDate "Norway 2024-07-11" `shouldBe` Nothing
      leadingDate "2024-7-11 Norway" `shouldBe` Nothing
      leadingDate "2024_07_11 Norway" `shouldBe` Nothing
      -- Numbers that read well, but aren't written as a date.
      leadingDate "024-007-11 Norway" `shouldBe` Nothing
      leadingDate " 024-07-11 Norway" `shouldBe` Nothing
    it "gives nothing for a date shape that is no real day" $ \_ -> do
      leadingDate "2024-02-30 trip" `shouldBe` Nothing
      leadingDate "2024-13-01 trip" `shouldBe` Nothing
    it "gives nothing for ten characters followed by a digit" $ \_ -> do
      leadingDate "2024-05-045 trip" `shouldBe` Nothing
      leadingDate "2024-05-0456" `shouldBe` Nothing
    it "gives nothing for a text shorter than a date" $ \_ -> do
      leadingDate "2024-07-1" `shouldBe` Nothing
      leadingDate "" `shouldBe` Nothing
    it "reads any day with a four-digit year, before any text not starting with a digit" $
      forAll genFourDigitDay $ \day text ->
        let rest = Text.dropWhile isDigit text
        in leadingDate (pack (showGregorian day) <> rest) === Just (day, rest)
    let readsOnlyTheStart text = case leadingDate text of
          Nothing -> True
          Just (day, rest) ->
            text == pack (showGregorian day) <> rest &&
            not (maybe False (isDigit . fst) (Text.uncons rest))
    it "gives only the date at the start, for texts starting with a date" $
      forAll ((\day rest -> pack (showGregorian day) <> rest) <$> genFourDigitDay <*> arbitrary)
        readsOnlyTheStart
    it "gives only the date at the start, for any text" $
      forAll arbitrary readsOnlyTheStart

  describe "nameDate" $ do
    let day = fromGregorian
    it "reads a date at the start of a name" $ \_ ->
      nameDate "2019-05-04 trip" `shouldBe` Just (day 2019 5 4)
    it "reads a date in the middle or at the end of a name" $ \_ -> do
      nameDate "trip 2019-05-04" `shouldBe` Just (day 2019 5 4)
      nameDate "trip 2019-05-04, day 2" `shouldBe` Just (day 2019 5 4)
    it "reads the first real date, after an impossible one" $ \_ ->
      nameDate "2024-02-30 trip 2024-03-02" `shouldBe` Just (day 2024 3 2)
    it "reads the first of two dates" $ \_ ->
      nameDate "2024-03-02 to 2024-03-05" `shouldBe` Just (day 2024 3 2)
    it "reads a date followed by a dash and more digits" $ \_ ->
      nameDate "2024-05-04-06 trip" `shouldBe` Just (day 2024 5 4)
    it "gives nothing for a name without a date" $ \_ -> do
      nameDate "scans" `shouldBe` Nothing
      nameDate "" `shouldBe` Nothing
      nameDate "1987 scans" `shouldBe` Nothing
      nameDate "2024-05 trip" `shouldBe` Nothing
    it "gives nothing for ten characters inside a longer number" $ \_ -> do
      nameDate "12024-05-04" `shouldBe` Nothing
      nameDate "2024-05-045" `shouldBe` Nothing
      nameDate "trip 12024-05-04 x" `shouldBe` Nothing
    it "reads a date between texts that hold no date" $
      forAll genFourDigitDay $ \date prefix rest ->
        let noDigits = Text.filter (not . isDigit)
            name = noDigits prefix <> pack (showGregorian date) <>
                   Text.dropWhile isDigit rest
        in nameDate name === Just date
    it "skips a date inside a longer number, for a later one" $ \_ ->
      nameDate "12024-05-04 2024-06-01" `shouldBe` Just (day 2024 6 1)
    -- The date given is written in the name, with no digit right
    -- before or after it, and the name holds no such date before it.
    let readsTheFirstFreeDate text = case nameDate text of
          Nothing -> True
          Just date ->
            let isFree (lead, found) =
                  not (maybe False (isDigit . snd) (Text.unsnoc lead)) &&
                  not (maybe False (isDigit . fst) (Text.uncons (Text.drop 10 found)))
            in case filter isFree (Text.breakOnAll (pack (showGregorian date)) text) of
                 (lead, _) : _ -> isNothing (nameDate lead)
                 [] -> False
    it "gives the first date written in the name, for names with dates" $
      forAll genDatedText readsTheFirstFreeDate
    it "gives the first date written in the name, for any text" $
      forAll arbitrary readsTheFirstFreeDate

  describe "chooseFolderDate" $ do
    let picturesDate = fromGregorian 2019 5 6
        earlier = fileTimeOn 2018 1 2
        later = fileTimeOn 2021 1 2
        files = [fileWithTimes "a.nef" earlier earlier]
    it "dates a folder by its pictures first" $ \_ ->
      chooseFolderDate "2019-05-04 trip" (Just picturesDate) files `shouldBe`
        (picturesDate, DateFromPictures)
    it "dates a folder by its name when no picture has a date" $ \_ ->
      chooseFolderDate "2019-05-04 trip" Nothing files `shouldBe`
        (fromGregorian 2019 5 4, DateFromName)
    it "guesses a date from the earliest modification time of the files" $ \_ ->
      chooseFolderDate "scans" Nothing
        [ fileWithTimes "a.nef" later later
        , fileWithTimes "b.jpg" (fileTimeOn 2020 3 4) later ]
        `shouldBe` (fromGregorian 2020 3 4, DateGuessed)
    it "guesses a date from the earliest change time of the files" $ \_ ->
      chooseFolderDate "scans" Nothing
        [ fileWithTimes "a.nef" later (fileTimeOn 2020 3 4)
        , fileWithTimes "b.jpg" later later ]
        `shouldBe` (fromGregorian 2020 3 4, DateGuessed)
    it "dates a folder without files at the start of file times" $ \_ ->
      chooseFolderDate "scans" Nothing [] `shouldBe` (epochDate, DateUnknown)

  withConfig $ do
    describe "folderHighlighted" $ do
      let pic config i = mkImage config (ImageName (TS.fromText ("img" <> tshow i))) "many" Nothing Nothing
                           [simpleFile ("img" <> tshow i <> ".jpg")] Nothing [] [] Nothing MediaImage def
          manyPics config = picDirWith "many" (map (pic config) [1 .. hintMinPics])
          fewPics = createTestPicDir "few"
          ev = Event { eventKind = BirthdayEvent, eventName = "party", eventPeople = [] }
      it "highlights a folder declaring an event" $ \config -> do
        folderHighlighted fewPics { pdEvent = Tagged "c.yaml" ev } `shouldBe` True
        folderHighlighted (manyPics config) { pdEvent = Tagged "c.yaml" ev } `shouldBe` True
      it "highlights an undeclared folder that looks like an event" $ \config -> do
        folderHint (manyPics config) `shouldBe` Just ManyPictures
        folderHighlighted (manyPics config) `shouldBe` True
      it "doesn't highlight a day-to-day folder, whatever it looks like" $ \config ->
        folderHighlighted (manyPics config) { pdEvent = DayToDay "c.yaml" } `shouldBe` False
      it "doesn't highlight an undeclared folder that doesn't look like one" $ \_ -> do
        folderHint fewPics `shouldBe` Nothing
        folderHighlighted fewPics `shouldBe` False

    describe "coverCandidates" $ do
      let pic config = exifImage config "f"
          candidatesOf = coverCandidates . pdImages . picDirWith "f"
      it "leaves out the pictures without any signal" $ \config -> do
        candidatesOf [pic config "a" id, pic config "b" id] `shouldBe` []
        candidatesOf [pic config "a" id, pic config "b" (rated 1), pic config "c" id]
          `shouldBe` ["b"]
      it "ranks the rating, the people, the keywords, then a title or caption" $ \config ->
        -- In the order of their names, they would come the other way round.
        candidatesOf [ pic config "b" titled, pic config "c" (keywords ["k"])
                     , pic config "d" (people ["P"]), pic config "e" (rated 1) ]
          `shouldBe` ["e", "d", "c", "b"]
      it "counts a caption as a title" $ \config -> do
        candidatesOf [pic config "a" id, pic config "b" captioned] `shouldBe` ["b"]
        candidatesOf [ pic config "b" titled, pic config "a" captioned
                     , pic config "c" (keywords ["k"]) ]
          `shouldBe` ["c", "a", "b"]
      it "lets each signal outweigh any amount of the later ones" $ \config -> do
        let allButRating = people ["P", "Q", "R"] . keywords ["k", "l"] . titled
        candidatesOf [pic config "a" allButRating, pic config "b" (rated 1)]
          `shouldBe` ["b", "a"]
        candidatesOf [ pic config "a" (people ["P"] . keywords ["k", "l", "m"] . titled)
                     , pic config "b" (people ["P", "Q"]) ]
          `shouldBe` ["b", "a"]
        candidatesOf [ pic config "a" (keywords ["k"] . titled)
                     , pic config "b" (keywords ["k", "l"]) ]
          `shouldBe` ["b", "a"]
        candidatesOf [ pic config "a" (rated 4), pic config "b" (rated 5) ]
          `shouldBe` ["b", "a"]
      it "keeps equal pictures in the order of their names" $ \config ->
        candidatesOf [pic config "b" (rated 3), pic config "c" (rated 5), pic config "a" (rated 3)]
          `shouldBe` ["c", "a", "b"]
      it "never takes a rejected picture, whatever else it has" $ \config ->
        candidatesOf [ pic config "a" (rated (-1) . people ["P"] . keywords ["k"] . titled)
                     , pic config "b" id ]
          `shouldBe` []
      it "keeps at most ten, the best ones" $ \config -> do
        maxCoverCandidates `shouldBe` 10
        -- Better ones come later by name, so that the cap keeps
        -- neither the first ten by name nor the first ten read.
        let name :: Int -> Text
            name i = pack ("p" <> show (100 + i))
            pics = [ pic config (name i) (rated i) | i <- [1 .. 12] ]
        candidatesOf pics `shouldBe` map (ImageName . TS.fromText . name) [12, 11 .. 3]
      it "is computed when finishing a folder" $ \config -> do
        let images = [pic config "a" id, pic config "b" (rated 2)]
            unfinished = (createTestPicDir "f")
                           { pdImages = Map.fromList [(imgName i, i) | i <- images] }
        pdCoverCandidates unfinished `shouldBe` []
        pdCoverCandidates (finishFolder unfinished) `shouldBe` ["b"]
      it "never takes a hidden component, whatever it has" $ \config -> do
        -- d_01 and d_02 are the components of d_01-03, which has no
        -- signal in its own file.
        let cache = Map.fromList [("d_01.nef", Right (rated 3 . people ["P"] $ def))]
            dir = compositeFolderWith cache config [[("d_01.nef", 10), ("d_02.nef", 10)]]
                    [[("d_01-03.jpg", 50)]]
            component = Map.lookup "d_01" (pdImages dir)
        fmap isHiddenComponent component `shouldBe` Just True
        fmap (exifRating . imgExif) component `shouldBe` Just (Just 3)
        -- The composite image stands out in its place, by the person
        -- that it takes from the component.
        pdCoverCandidates dir `shouldBe` ["d_01-03"]
        -- A rating is not taken, so nothing stands out by one alone.
        let ratedOnly = Map.fromList [("d_01.nef", Right (rated 3 def))]
        pdCoverCandidates
          (compositeFolderWith ratedOnly config [[("d_01.nef", 10), ("d_02.nef", 10)]]
             [[("d_01-03.jpg", 50)]])
          `shouldBe` []

    describe "folderCoverOrder" $ do
      it "tries the candidates, then the images by name, the rejected ones last" $ \config -> do
        let pic = exifImage config "f"
            dir = picDirWith "f" [ pic "a" (rated (-1)), pic "b" id, pic "c" (rated 2)
                                 , pic "d" (rated 4), pic "e" id ]
        map imgName (folderCoverOrder dir) `shouldBe` ["d", "c", "b", "c", "d", "e", "a"]

    describe "splitPathExt and isKnownMediaInode" $ do
      it "recognises configured media extensions" $ \config -> do
        isKnownMediaInode config (mkInode "a.nef") `shouldBe` True
        isKnownMediaInode config (mkInode "a.jpg") `shouldBe` True
        isKnownMediaInode config (mkInode "a.xmp") `shouldBe` True
        isKnownMediaInode config (mkInode "a.mov") `shouldBe` True
      it "rejects unknown extensions and extensionless names" $ \config -> do
        isKnownMediaInode config (mkInode "notes.other") `shouldBe` False
        isKnownMediaInode config (mkInode "SHA1SUMS") `shouldBe` False
        isKnownMediaInode config (mkInode "corydalis.yaml") `shouldBe` False
        splitPathExt "SHA1SUMS" `shouldBe` ("SHA1SUMS", "")
        splitPathExt "a.nef" `shouldBe` ("a", "nef")
        splitPathExt "sub/a.nef" `shouldBe` ("sub/a", "nef")

    describe "loadImage" $ do
      it "treats a source raw as unprocessed" $ \config -> do
        let img = runLoad config True (mkInode "a.nef")
        imgName img `shouldBe` "a"
        imgStatus img `shouldBe` ImageUnprocessed
        imgType img `shouldBe` MediaImage
        isJust (imgRawPath img) `shouldBe` True
      it "treats an output jpeg as standalone" $ \config -> do
        let img = runLoad config False (mkInode "a.jpg")
        imgStatus img `shouldBe` ImageStandalone
        null (imgJpegPath img) `shouldBe` False
        isNothing (imgRawPath img) `shouldBe` True
      it "treats a source jpeg as a soft master" $ \config -> do
        let img = runLoad config True (mkInode "a.jpg")
        flagsSoftMaster (imgFlags img) `shouldBe` True
        isJust (imgRawPath img) `shouldBe` True
        imgJpegPath img `shouldBe` []
        imgStatus img `shouldBe` ImageUnprocessed
      it "treats a sidecar-only file as orphaned" $ \config -> do
        let img = runLoad config False (mkInode "a.xmp")
        imgStatus img `shouldBe` ImageOrphaned
        isJust (imgSidecarPath img) `shouldBe` True
      it "classifies source movies as master movies" $ \config -> do
        let img = runLoad config True (mkInode "clip.mov")
        imgType img `shouldBe` MediaMovie
        isJust (imgMasterMov img) `shouldBe` True
        imgMovs img `shouldBe` []
      it "classifies output movies as processed movies" $ \config -> do
        let img = runLoad config False (mkInode "clip.mp4")
        imgType img `shouldBe` MediaMovie
        imgMasterMov img `shouldBe` Nothing
        null (imgMovs img) `shouldBe` False
      it "classifies unknown extensions as untracked" $ \config -> do
        let img = runLoad config True (mkInode "notes.other")
        imgType img `shouldBe` MediaUnknown
        null (imgUntracked img) `shouldBe` False
      it "classifies extensionless files as untracked" $ \config -> do
        let img = runLoad config True (mkInode "SHA1SUMS")
        imgType img `shouldBe` MediaUnknown
        null (imgUntracked img) `shouldBe` False
      it "reads the range of a range jpeg, as one image" $ \config -> do
        let img = runLoad (withProdNameRegexes config) False (mkInode "a_1-3.jpg")
        imgName img `shouldBe` "a_1-3"
        -- Linked only when the folder is finished: no components yet.
        imgRole img `shouldBe` CompositeOf (ImageRange "a_" 1 3 1) []
      it "gives a movie named like a range no range" $ \config -> do
        let img = runLoad config False (mkInode "a_1-3.mov")
        imgName img `shouldBe` "a_1-3"
        imgRole img `shouldBe` PlainImage
      it "drops copy suffixes from the image name" $ \config -> do
        let img = runLoad config True (mkInode "foo-1.nef")
        imgName img `shouldBe` "foo"
      it "warns when exif is missing from the cache" $ \config -> do
        let img = runLoad config True (mkInode "a.nef")
        imgProblems img `shouldBe` Set.singleton "exif: Internal error: exif not read"
      it "warns when exif reading failed" $ \config -> do
        let cache = Map.singleton "a.nef" (Left "boom")
            img = runLoadExif config True (mkInode "a.nef") cache
        imgProblems img `shouldBe` Set.singleton "exif: Cannot read exif: boom"
      it "attaches a successful exif entry" $ \config -> do
        let ex = datedExif 2021 3 4
            cache = Map.singleton "a.nef" (Right ex)
            img = runLoadExif config True (mkInode "a.nef") cache
        imageYear img `shouldBe` Just 2021
        imageYearMonth img `shouldBe` Just (2021, 3)
      it "classifies nested inodes as raw with relative dirs" $ \config -> do
        let ii = (mkInode "a.nef") { inodeDirs = ["sub"] }
            img = runLoad config True ii
        imgName img `shouldBe` "sub/a"
        fileRelPath <$> imgRawPath img `shouldBe` Just "sub/a.nef"

    describe "buildFolderFromInodes" $ do
      it "assembles a folder from raw inodes" $ \config -> do
        let folder = buildFolderFromInodes config "2024-01-01" "/pics/2024-01-01" True
                       [mkInode "a.nef"] Map.empty Unreviewed
        pdName folder `shouldBe` "2024-01-01"
        imgStatus (pdImages folder Map.! "a") `shouldBe` ImageUnprocessed
        pdEvent folder `shouldBe` Unreviewed
      it "keeps an explicit yaml event" $ \config -> do
        let ev = Event { eventKind = BirthdayEvent, eventName = "Birthday", eventPeople = [] }
            folder = buildFolderFromInodes config "folder" "/p" True [mkInode "a.nef"] Map.empty (Tagged "c.yaml" ev)
        pdEvent folder `shouldBe` Tagged "c.yaml" ev
      it "hints at a getaway for a multi-day date range" $ \config -> do
        let e1 = datedExif 2024 6 1
            e2 = datedExif 2024 6 5
            cache = Map.fromList [("a.nef", Right e1), ("b.nef", Right e2)]
            folder = finishFolder $ buildFolderFromInodes config "folder" "/p" True
                       [mkInode "a.nef", mkInode "b.nef"] cache Unreviewed
        folderHint folder `shouldBe` Just SeveralDays
      it "hints at an event for many pictures, without storing it" $ \config -> do
        let names n = [ "img" ++ show (1000 + i) ++ ".nef" | i <- [1 .. n] ]
            -- All of the same day, so that only the count matters.
            build n = finishFolder $ buildFolderFromInodes config "folder" "/p" True
                        (map mkInode (names n))
                        (Map.fromList [ (pack name, Right (datedExif 2024 6 1)) | name <- names n ])
                        Unreviewed
            below = build (hintMinPics - 1)
            at = build hintMinPics
        Map.size (pdImages at) `shouldBe` hintMinPics
        folderHint below `shouldBe` Nothing
        folderHint at `shouldBe` Just ManyPictures
        pdEvent at `shouldBe` Unreviewed
      it "counts the pictures of all the directories of a folder, once each" $ \config -> do
        let n = hintMinPics
            half = n `div` 2
            names ext ks = [ "img" ++ show (1000 + i) ++ ext | i <- ks ]
            dir path isSrc files = buildFolderFromInodes config "folder" path isSrc
                                     (map mkInode files) Map.empty Unreviewed
            merged dirs = finishFolder $
                            foldl' (flip (addDirToRepo config)) Map.empty dirs Map.! "folder"
            -- Neither directory reaches the minimum; together they do.
            split = merged [ dir "/src/folder" True (names ".nef" [1 .. half])
                           , dir "/out/folder" False (names ".jpg" [half + 1 .. n]) ]
            -- Twice as many files as pictures: each raw with its JPEG.
            paired = merged [ dir "/src/folder" True (names ".nef" [1 .. n - 1])
                            , dir "/out/folder" False (names ".jpg" [1 .. n - 1]) ]
        Map.size (pdImages split) `shouldBe` n
        folderHint split `shouldBe` Just ManyPictures
        Map.size (pdImages paired) `shouldBe` n - 1
        folderHint paired `shouldBe` Nothing
      it "counts movies as pictures, but not untracked files" $ \config -> do
        let nefs = [ "img" ++ show (1000 + i) ++ ".nef" | i <- [1 .. hintMinPics - 1] ]
            build extra = finishFolder $ buildFolderFromInodes config "folder" "/p" True
                            (map mkInode (nefs ++ extra)) Map.empty Unreviewed
        folderHint (build ["clip.mov"]) `shouldBe` Just ManyPictures
        folderHint (build ["notes.other", "SHA1SUMS"]) `shouldBe` Nothing
      it "keeps an explicit yaml event over the number of pictures" $ \config -> do
        let ev = Event { eventKind = BirthdayEvent, eventName = "Birthday", eventPeople = [] }
            names = [ "img" ++ show (1000 + i) ++ ".nef" | i <- [1 .. hintMinPics] ]
            folder = finishFolder $ buildFolderFromInodes config "folder" "/p" True
                       (map mkInode names) Map.empty (Tagged "c.yaml" ev)
        pdEvent folder `shouldBe` Tagged "c.yaml" ev
      it "dates a folder by its earliest dated image" $ \config -> do
        let cache = Map.fromList [ ("a.nef", Right (datedExif 2024 6 5))
                                 , ("c.nef", Right (datedExif 2024 6 1))
                                 , ("e.nef", Right (datedExif 2024 6 3))
                                 ]
            -- With undated images before, between and after.
            names = ["0.nef", "a.nef", "b.nef", "c.nef", "d.nef", "e.nef", "f.nef"]
            folder = finishFolder $ buildFolderFromInodes config "folder" "/p" True
                       (map mkInode names) cache Unreviewed
        Map.size (pdImages folder) `shouldBe` length names
        pdDate folder `shouldBe` fromGregorian 2024 6 1
        pdYear folder `shouldBe` 2024
      it "dates a folder over all its directories, once merged" $ \config -> do
        let src = buildFolderFromInodes config "folder" "/src/folder" True [mkInode "a.nef"]
                    (Map.fromList [("a.nef", Right (datedExif 2023 6 20))]) Unreviewed
            out = buildFolderFromInodes config "folder" "/out/folder" False [mkInode "b.jpg"]
                    (Map.fromList [("b.jpg", Right (datedExif 2023 6 1))]) Unreviewed
            folder = finishFolder $ foldl' (flip (addDirToRepo config)) Map.empty [src, out] Map.! "folder"
        pdDate folder `shouldBe` fromGregorian 2023 6 1
        pdYear folder `shouldBe` 2023
        -- The hint spans both directories' dates.
        folderHint folder `shouldBe` Just AWeekOrMore
      it "ends a folder's years with its last dated image, over all its directories" $ \config -> do
        let src = buildFolderFromInodes config "folder" "/src/folder" True
                    [mkInode "a.nef", mkInode "c.nef", mkInode "d.nef"]
                    (Map.fromList [ ("a.nef", Right (datedExif 2024 1 2))
                                  , ("c.nef", Right (datedExif 2023 7 1)) ]) Unreviewed
            out = buildFolderFromInodes config "folder" "/out/folder" False [mkInode "b.jpg"]
                    (Map.fromList [("b.jpg", Right (datedExif 2022 12 30))]) Unreviewed
            folder = finishFolder $ foldl' (flip (addDirToRepo config)) Map.empty [src, out] Map.! "folder"
        pdYear folder `shouldBe` 2022
        pdEndYear folder `shouldBe` 2024
      it "dates a folder by the day where its picture was taken, not in UTC" $ \config -> do
        let takenAt y m d hour zone =
              def { exifCreateDate = Just . zonedExifTime $
                      ZonedTime (LocalTime (fromGregorian y m d) (TimeOfDay hour 0 0))
                                (hoursToTimeZone zone) }
            folder exif = finishFolder $ buildFolderFromInodes config "folder" "/p" True
                            [mkInode "a.nef"] (Map.singleton "a.nef" (Right exif)) Unreviewed
        -- In UTC, 2024-06-01 17:00: a day earlier.
        pdDate (folder (takenAt 2024 6 2 2 9)) `shouldBe` fromGregorian 2024 6 2
        -- In UTC, 2024-06-02 07:00: a day later.
        pdDate (folder (takenAt 2024 6 1 23 (-8))) `shouldBe` fromGregorian 2024 6 1
        -- And its last year: in UTC, 2024-01-01 07:00.
        pdEndYear (folder (takenAt 2023 12 31 23 (-8))) `shouldBe` 2023
      it "keeps an explicit yaml event over the dates of a finished folder" $ \config -> do
        let ev = Event { eventKind = BirthdayEvent, eventName = "Birthday", eventPeople = [] }
            cache = Map.fromList [("a.nef", Right (datedExif 2024 6 1)), ("b.nef", Right (datedExif 2024 6 20))]
            folder = finishFolder $ buildFolderFromInodes config "folder" "/p" True
                       [mkInode "a.nef", mkInode "b.nef"] cache (Tagged "c.yaml" ev)
        pdEvent folder `shouldBe` Tagged "c.yaml" ev
      it "computes the hint from the folder's current pictures" $ \config -> do
        let cache = Map.fromList [("a.nef", Right (datedExif 2024 6 1)), ("b.nef", Right (datedExif 2024 6 4))]
            folder = finishFolder $ buildFolderFromInodes config "folder" "/p" True
                       [mkInode "a.nef", mkInode "b.nef"] cache Unreviewed
            later = mkImage config "c" "folder" Nothing Nothing [simpleFile "c.jpg"] Nothing [] [] Nothing MediaImage def
            dated = later { imgExif = datedExif 2024 6 20 }
            again = finishFolder folder { pdImages = Map.insert "c" dated (pdImages folder) }
        folderHint folder `shouldBe` Just SeveralDays
        folderHint again `shouldBe` Just AWeekOrMore
      it "dates a folder by its name when no picture has a date" $ \config -> do
        let folder = finishFolder $ buildFolderFromInodes config "2019-05-04 scans" "/p" True
                       [mkInode "a.nef"] Map.empty Unreviewed
        pdDate folder `shouldBe` fromGregorian 2019 5 4
        pdYear folder `shouldBe` 2019
        pdEndYear folder `shouldBe` 2019
      it "dates a folder by the times of its images' files, without a date" $ \config -> do
        let later = fileTimeOn 2021 1 2
            folder = finishFolder $ buildFolderFromInodes config "scans" "/p" True
                       [ inodeWithTimes "a.nef" later later
                       , inodeWithTimes "a.jpg" later (fileTimeOn 2020 3 4)
                       , inodeWithTimes "notes.other" later later
                       ] Map.empty Unreviewed
        pdDate folder `shouldBe` fromGregorian 2020 3 4
        pdYear folder `shouldBe` 2020
        pdEndYear folder `shouldBe` 2020
      it "dates a folder by the times of its untracked files, without a date" $ \config -> do
        let later = fileTimeOn 2021 1 2
            folder = finishFolder $ buildFolderFromInodes config "scans" "/p" True
                       [ inodeWithTimes "a.nef" later later
                       , inodeWithTimes "corydalis.yaml" (fileTimeOn 2020 3 4) later
                       ] Map.empty Unreviewed
        map fileName (pdUntracked folder) `shouldBe` ["corydalis.yaml"]
        pdDate folder `shouldBe` fromGregorian 2020 3 4
        pdYear folder `shouldBe` 2020
      it "keeps unknown and extensionless files out of the image map" $ \config -> do
        let eImg = datedExif 2024 6 1
            eOther = datedExif 1999 1 1
            cache = Map.fromList
              [ ("a.nef", Right eImg)
              , ("notes.other", Right eOther)
              , ("SHA1SUMS", Right eOther)
              , ("corydalis.yaml", Right eOther)
              ]
            folder = finishFolder $ buildFolderFromInodes config "folder" "/p" True
                       [ mkInode "a.nef"
                       , mkInode "notes.other"
                       , mkInode "SHA1SUMS"
                       , mkInode "corydalis.yaml"
                       ] cache Unreviewed
        Map.keys (pdImages folder) `shouldBe` ["a"]
        map fileName (pdUntracked folder) `shouldMatchList`
          ["notes.other", "SHA1SUMS", "corydalis.yaml"]
        let captured = LocalTime (fromGregorian 2024 6 1) midnight
        pdDate folder `shouldBe` localDay captured
        sDateRange (pdStats folder) `shouldBe` Just (captured, captured)
        sUntracked (pdStats folder) `shouldBe` 3
        Map.notMember "notes" (pdImages folder) `shouldBe` True
        Map.notMember "SHA1SUMS" (pdImages folder) `shouldBe` True
        Map.notMember "corydalis" (pdImages folder) `shouldBe` True
      it "does not attach unknown same-basename files to images" $ \config -> do
        let folder = buildFolderFromInodes config "folder" "/p" True
                       [mkInode "a.nef", mkInode "a.txt"] Map.empty Unreviewed
        imgUntracked (pdImages folder Map.! "a") `shouldBe` []
        map fileName (pdUntracked folder) `shouldBe` ["a.txt"]

    describe "guessedDates" $ do
      it "reports the folders dated by a guess, with their dates" $ \config -> do
        let finished name inode cache = finishFolder $
              buildFolderFromInodes config name ("/p/" <> name) True
                [inode] cache Unreviewed
            byPicture = finished "pictures" (mkInode "a.nef")
                          (Map.singleton "a.nef" (Right (datedExif 2024 6 1)))
            byName = finished "2019-05-04 scans" (mkInode "a.nef") Map.empty
            guessed = finished "scans"
                        (inodeWithTimes "a.nef" (fileTimeOn 2020 3 4) (fileTimeOn 2020 3 4))
                        Map.empty
            noFiles = finishFolder $
              buildFolderFromInodes config "empty" "/p/empty" True [] Map.empty Unreviewed
            errs = guessedDates [byPicture, byName, guessed, noFiles]
        map peItem errs `shouldBe` ["scans", "empty"]
        forM_ (zip errs [["2020-03-04", "times"], ["1970-01-01", "no files"]]) $
          \(err, needles) ->
            peError err `shouldSatisfy` (\e -> all (`Text.isInfixOf` e) needles)

    describe "isBetterMaster" $ do
      it "prefers earlier extensions" $ \_ -> do
        isBetterMaster ["nef", "raf"] "nef" "raf" `shouldBe` True
        isBetterMaster ["nef", "raf"] "raf" "nef" `shouldBe` False
      it "chooses the first file when neither extension matches" $ \_ ->
        isBetterMaster ["nef"] "xxx" "yyy" `shouldBe` True
      it "chooses the first file on an empty extension list" $ \_ ->
        isBetterMaster [] "a" "b" `shouldBe` True

    describe "selectMasterFile and mergePictures" $ do
      it "keeps a hard master over a soft one" $ \config -> do
        let hard = simpleRawImage config
            jpeg = simpleFile "a.jpg"
            soft = mkImage config "a" "test" (Just jpeg) Nothing [] Nothing [] [] Nothing MediaImage (Flags True)
            (chosen, softFlag, extra) = selectMasterFile (cfgRawExts config) imgRawPath hard soft
        chosen `shouldBe` imgRawPath hard
        softFlag `shouldBe` False
        extra `shouldBe` [jpeg]
      it "merges raw and jpeg into a processed image" $ \config -> do
        let raw = simpleRawImage config
            jpegImg = mkImage config "a" "test" Nothing Nothing [simpleFile "a.jpg"] Nothing [] [] Nothing MediaImage def
            merged = mergePictures config raw jpegImg
        imgStatus merged `shouldBe` ImageProcessed
        isJust (imgRawPath merged) `shouldBe` True
        null (imgJpegPath merged) `shouldBe` False
      it "selects nef over raf as the real master" $ \config -> do
        let nef = mkImage config "a" "test" (Just $ simpleFile "a.nef") Nothing [] Nothing [] [] Nothing MediaImage def
            raf = mkImage config "a" "test" (Just $ simpleFile "a.raf") Nothing [] Nothing [] [] Nothing MediaImage def
            merged = mergePictures config nef raf
        fileName <$> imgRawPath merged `shouldBe` Just "a.nef"
        map fileName (imgJpegPath merged) `shouldBe` ["a.raf"]

    describe "mergeFolders" $ do
      it "keeps the directory with more masters as main, before finishing" $ \config -> do
        -- Directories as a scan builds them, with no stats yet.
        let raws = buildFolderFromInodes config "trip" "/raw/trip" True
                     [mkInode "a.nef"] Map.empty Unreviewed
            jpegs = buildFolderFromInodes config "trip" "/jpg/trip" False
                      [mkInode "b.jpg", mkInode "c.jpg"] Map.empty Unreviewed
        pdMainPath (mergeFolders config raws jpegs) `shouldBe` "/raw/trip"
        pdMainPath (mergeFolders config jpegs raws) `shouldBe` "/raw/trip"
      it "keeps the path with more raw files as main" $ \config -> do
        let raw = simpleRawImage config
            jpegImg = mkImage config "b" "trip" Nothing Nothing [simpleFile "b.jpg"] Nothing [] [] Nothing MediaImage def
            d1 = (picDirWith "trip" [raw]) { pdMainPath = "/raw/trip" }
            d2 = (picDirWith "trip" [jpegImg]) { pdMainPath = "/jpg/trip" }
            merged = mergeFolders config d1 d2
        pdMainPath merged `shouldBe` "/raw/trip"
        pdSecPaths merged `shouldContain` ["/jpg/trip"]
      it "counts raw and jpeg of the same image as one processed image" $ \config -> do
        let raw = simpleRawImage config
            jpegImg = mkImage config "a" "test" Nothing Nothing [simpleFile "a.jpg"] Nothing [] [] Nothing MediaImage def
            merged = finishFolder $ mergeFolders config (picDirWith "test" [raw]) (picDirWith "test" [jpegImg])
        imgStatus (pdImages merged Map.! "a") `shouldBe` ImageProcessed
        sProcessed (pdStats merged) `shouldBe` 1
        sRaw (pdStats merged) `shouldBe` 0
        sStandalone (pdStats merged) `shouldBe` 0
      it "concatenates untracked files and counts them in stats" $ \config -> do
        let d1 = (picDirWith "test" [simpleRawImage config])
                   { pdUntracked = [fileSized "SHA1SUMS" 10] }
            d2 = (createTestPicDir "test")
                   { pdUntracked = [fileSized "notes.other" 7] }
            merged = finishFolder $ mergeFolders config d1 d2
        map fileName (pdUntracked merged) `shouldMatchList` ["SHA1SUMS", "notes.other"]
        sUntracked (pdStats merged) `shouldBe` 2
        sUntrackedSize (pdStats merged) `shouldBe` 17
        Map.member "a" (pdImages merged) `shouldBe` True

    describe "composite images" $ do
      -- The cases of docs/composite-images.md: one folder, with three
      -- raws in a source directory unless said otherwise. The sizes are
      -- made up, to show double counting: a raw is 10, the range JPEG
      -- 50, a TIFF or DNG 100, a component's own JPEG 5, a movie 70.
      let nefs = [("d_01.nef", 10), ("d_02.nef", 10), ("d_03.nef", 10)]
          check config srcs outs counts sizes = do
            let dir = compositeFolder config srcs outs
            folderCounts dir `shouldBe` counts
            folderSizes dir `shouldBe` sizes
            -- The stored numbers are the final ones.
            show (pdStats dir) `shouldBe` show (computeFolderStats dir)
            linksAreConsistent dir
            restoresAsIs dir
            return dir
          roleOf dir name = imgRole (pdImages dir Map.! name)
          componentsOf dir name = case roleOf dir name of
                                    CompositeOf _ components -> Just components
                                    _                        -> Nothing
          statusOf dir name = imgStatus (pdImages dir Map.! name)
          viewedFrom config dir name =
            fileName . fst <$> imageViewSource config (pdImages dir Map.! name)
      it "links a range jpeg with its raws (case 1)" $ \config -> do
        dir <- check config [nefs] [[("d_01-03.jpg", 50)]] (0, 0, 4, 0) (30, 50, 0, 0)
        componentsOf dir "d_01-03" `shouldBe` Just ["d_01", "d_02", "d_03"]
        forM_ ["d_01", "d_02", "d_03"] $ \name -> do
          roleOf dir name `shouldBe` ComponentOf ("d_01-03" :| [])
          -- Each component is viewed from its own raw.
          viewedFrom config dir name `shouldBe` Just (TS.fromString (TS.toString (unImageName name) <> ".nef"))
        viewedFrom config dir "d_01-03" `shouldBe` Just "d_01-03.jpg"
      it "counts an intermediate file as the master (case 2)" $ \config -> do
        dir <- check config [nefs ++ [("d_01-03.tif", 100)]] [[("d_01-03.jpg", 50)]]
                 (0, 0, 4, 0) (130, 50, 0, 0)
        viewedFrom config dir "d_01" `shouldBe` Just "d_01.nef"
      it "covers the components as soon as the composite exists (case 3)" $ \config -> do
        dir <- check config [nefs ++ [("d_01-03.tif", 100)]] [] (1, 0, 3, 0) (130, 0, 0, 0)
        statusOf dir "d_01-03" `shouldBe` ImageUnprocessed
        statusOf dir "d_01" `shouldBe` ImageProcessed
      it "keeps the links whatever directory has the composite (cases 4, 5)" $ \config -> do
        void $ check config [nefs ++ [("d_01-03.tif", 100)]] [[("d_01.jpg", 5)]]
                 (1, 0, 3, 0) (130, 5, 0, 0)
        void $ check config [nefs] [[("d_01-03.jpg", 50)], [("d_02.jpg", 5)]]
                 (0, 0, 4, 0) (30, 55, 0, 0)
      it "doesn't make a movie a composite image (case 6)" $ \config -> do
        dir <- check config [nefs] [[("d_01-03.mov", 70)]] (3, 0, 0, 1) (30, 0, 0, 70)
        roleOf dir "d_01" `shouldBe` PlainImage
        roleOf dir "d_01-03" `shouldBe` PlainImage
      it "uses any component with a master (case 7)" $ \config -> do
        dir <- check config [[("d_02.nef", 10), ("d_03.nef", 10)]] [[("d_01-03.jpg", 50)]]
                 (0, 0, 3, 0) (20, 50, 0, 0)
        componentsOf dir "d_01-03" `shouldBe` Just ["d_02", "d_03"]
        -- The composite keeps only its own files.
        imgRawPath (pdImages dir Map.! "d_01-03") `shouldBe` Nothing
      it "views components with their own jpeg from it (case 8)" $ \config -> do
        dir <- check config [nefs] [[("d_01.jpg", 5), ("d_02.jpg", 5), ("d_03.jpg", 5), ("d_01-03.jpg", 50)]]
                 (0, 0, 4, 0) (30, 65, 0, 0)
        viewedFrom config dir "d_02" `shouldBe` Just "d_02.jpg"
      it "reads an unpadded name as a range (case 9)" $ \config -> do
        dir <- check config [[("x_1.nef", 10), ("x_2.nef", 10), ("x_3.nef", 10)]] [[("x_1-3.jpg", 50)]]
                 (0, 0, 4, 0) (30, 50, 0, 0)
        componentsOf dir "x_1-3" `shouldBe` Just ["x_1", "x_2", "x_3"]
      it "treats a range jpeg in a source directory as a master (case 10)" $ \config ->
        void $ check config [nefs ++ [("d_01-03.jpg", 50)]] [] (1, 0, 3, 0) (80, 0, 0, 0)
      it "links a component to all the composites covering it (case 11)" $ \config -> do
        dir <- check config [nefs] [[("d_01-02.jpg", 50), ("d_02-03.jpg", 40)]]
                 (0, 0, 5, 0) (30, 90, 0, 0)
        roleOf dir "d_02" `shouldBe` ComponentOf ("d_01-02" :| ["d_02-03"])
        roleOf dir "d_01" `shouldBe` ComponentOf ("d_01-02" :| [])
      it "counts a range-named raw as the master (case 12)" $ \config ->
        void $ check config [nefs ++ [("d_01-03.dng", 100)]] [[("d_01-03.jpg", 50)]]
                 (0, 0, 4, 0) (130, 50, 0, 0)
      it "keeps a copy of a range jpeg with the composite (case 13)" $ \config -> do
        dir <- check config [nefs] [[("d_01-03.jpg", 50), ("d_01-03-Edit.jpg", 45)]]
                 (0, 0, 4, 0) (30, 95, 0, 0)
        viewedFrom config dir "d_01" `shouldBe` Just "d_01.nef"
      it "leaves a composite without components standalone (case 14)" $ \config -> do
        dir <- check config [] [[("d_01-03.jpg", 50)]] (0, 1, 0, 0) (0, 0, 50, 0)
        componentsOf dir "d_01-03" `shouldBe` Just []
      it "covers the components of a composite that only has a sidecar" $ \config -> do
        let dir = compositeFolder config [nefs] [[("d_01-03.xmp", 1)]]
        componentsOf dir "d_01-03" `shouldBe` Just ["d_01", "d_02", "d_03"]
        statusOf dir "d_01-03" `shouldBe` ImageOrphaned
        statusOf dir "d_01" `shouldBe` ImageProcessed
      it "dates, and names the camera of, a composite from its first component" $ \config -> do
        let output = def { exifPeople = setFromList [mkSym "Person"]
                         , exifWidth = Just 9000
                         }
            cache = Map.fromList
              [ ("d_02.nef", Right (datedExif 2024 6 2) { exifCamera = Just (mkSym "Cam")
                                                        , exifWidth = Just 6000 })
              , ("d_03.nef", Right (datedExif 2024 6 1))
              , ("d_01-03.jpg", Right output)
              ]
            dir = compositeFolderWith cache config [[("d_02.nef", 10), ("d_03.nef", 10)]]
                    [[("d_01-03.jpg", 50)]]
            exifOf name = imgExif (pdImages dir Map.! name)
            date = LocalTime (fromGregorian 2024 6 2) midnight
        -- d_01 doesn't exist, so the first component is d_02, even if
        -- d_03 is earlier.
        exifLocalCreateDate (exifOf "d_01-03") `shouldBe` Just date
        exifCamera (exifOf "d_01-03") `shouldBe` Just (mkSym "Cam")
        exifWidth (exifOf "d_01-03") `shouldBe` Just 9000
        Set.member (Just date, "d_01-03") (pdTimeSort dir) `shouldBe` True
        -- A component gets nothing from the composite.
        exifPeople (exifOf "d_02") `shouldBe` Set.empty
        exifPeople (exifOf "d_01-03") `shouldBe` setFromList [mkSym "Person"]
        restoresAsIs dir
      it "adds the people and keywords of all the components to a composite's own" $ \config -> do
        let named = setFromList . map mkSym
            tagged persons tags =
              Right def { exifPeople = named persons, exifKeywords = named tags }
            cache = Map.fromList
              [ ("d_01.nef", tagged [] ["Sea"])
              , ("d_02.nef", tagged ["Ann"] [])
              , ("d_03.nef", tagged ["Bob"] ["Ann", "Sky"])
              , ("d_01-03.jpg", tagged ["Cat"] ["Bob", "Sun"])
              ]
            dir = compositeFolderWith cache config
                    [[("d_01.nef", 10), ("d_02.nef", 10), ("d_03.nef", 10)]]
                    [[("d_01-03.jpg", 50)]]
            exifOf name = imgExif (pdImages dir Map.! name)
        exifPeople (exifOf "d_01-03") `shouldBe` named ["Ann", "Bob", "Cat"]
        -- A keyword that names one of the people is left out.
        exifKeywords (exifOf "d_01-03") `shouldBe` named ["Sea", "Sky", "Sun"]
        -- The components keep their own.
        map (exifPeople . exifOf) ["d_01", "d_02", "d_03"]
          `shouldBe` [named [], named ["Ann"], named ["Bob"]]
        -- The folder counts the composite image for its people too.
        Map.lookup (Just (mkSym "Ann")) (gExifPeople (pdExif dir)) `shouldBe` Just 2
        Map.lookup (Just (mkSym "Cat")) (gExifPeople (pdExif dir)) `shouldBe` Just 1
        restoresAsIs dir
      it "gives a composite the exposure values that all its components share" $ \config -> do
        let exposed speed = Right def { exifISO = Just 100, exifAperture = Just 8
                                      , exifSSpeedVal = Just speed }
            cache = Map.fromList
              [ ("d_01.nef", exposed 0.004), ("d_02.nef", exposed 0.016)
              , ("s_01.nef", exposed 0.004), ("s_02.nef", exposed 0.004)
              , ("s_01-02.jpg", Right def { exifISO = Just 400 })
              ]
            dir = compositeFolderWith cache config
                    [[("d_01.nef", 10), ("d_02.nef", 10), ("s_01.nef", 10), ("s_02.nef", 10)]]
                    [[("d_01-02.jpg", 50), ("s_01-02.jpg", 50)]]
            exposure name = let e = imgExif (pdImages dir Map.! name)
                            in (exifISO e, exifAperture e, exifSSpeedVal e)
        -- The shutter speeds of d_01 and d_02 differ.
        exposure "d_01-02" `shouldBe` (Just 100, Just 8, Nothing)
        -- s_01-02 keeps its own ISO.
        exposure "s_01-02" `shouldBe` (Just 400, Just 8, Just 0.004)
        restoresAsIs dir
      it "leaves a finished folder unchanged when restoring its sharing" $ \config -> do
        let dir = compositeFolder config [nefs ++ [("d_01-03.tif", 100)]]
                    [[("d_01-03.jpg", 50)], [("d_02.jpg", 5)]]
            explicit = Tagged "/src1/f/corydalis.yaml"
                         Event { eventKind = BirthdayEvent, eventName = "f"
                               , eventPeople = [] }
        restoresAsIs dir
        restoresAsIs dir { pdEvent = explicit }
      it "leaves a folder with merged exif unchanged when restoring its sharing" $ \config -> do
        let dir = mixedExifFolder config
            exifOf name = imgExif (pdImages dir Map.! name)
        -- The folder is what it should be: the images' exif come from
        -- several files, and differ.
        length (imgJpegPath (pdImages dir Map.! "a")) `shouldBe` 2
        exifCamera (exifOf "a") `shouldBe` Just (mkSym "NefCam")
        exifKeywords (exifOf "a") `shouldBe` setFromList [mkSym "K1", mkSym "K2"]
        exifPeople (exifOf "a") `shouldBe` setFromList [mkSym "P"]
        exifCamera (exifOf "d_01-02") `shouldBe` Just (mkSym "Cam")
        length (imgMovs (pdImages dir Map.! "b")) `shouldBe` 1
        pdUntracked dir `shouldNotBe` []
        restoresAsIs dir
      it "gives the same result whatever order the directories are in" $ \config -> do
        let srcs = [nefs ++ [("d_01-03.tif", 100)]]
            outs = [[("d_01-03.jpg", 50)], [("d_02.jpg", 5)]]
            forward = compositeFolder config srcs outs
            backward = finishFolder $
                         foldl' (flip (addDirToRepo config)) Map.empty
                           (reverse $ compositeDirs config srcs outs) Map.! "f"
        -- The images' files can be listed in another order.
        Map.map imgStatus (pdImages forward) `shouldBe` Map.map imgStatus (pdImages backward)
        Map.map imgRole (pdImages forward) `shouldBe` Map.map imgRole (pdImages backward)
        show (pdStats forward) `shouldBe` show (pdStats backward)
      it "makes a composite processed by components with a JPEG master" $ \config -> do
        dir <- check config [[("d_01.jpg", 10), ("d_02.jpg", 10), ("d_03.jpg", 10)]] [[("d_01-03.jpg", 50)]]
                 (0, 0, 4, 0) (30, 50, 0, 0)
        componentsOf dir "d_01-03" `shouldBe` Just ["d_01", "d_02", "d_03"]
      it "doesn't link across sub-directories of the folder" $ \config -> do
        dir <- check config [[("d_01.nef", 10), ("d_02.nef", 10)]] [[("sub/d_01-02.jpg", 50)]]
                 (2, 1, 0, 0) (20, 0, 50, 0)
        componentsOf dir "sub/d_01-02" `shouldBe` Just []
        roleOf dir "d_01" `shouldBe` PlainImage
        dir' <- check config [[("sub/d_01.nef", 10)]] [[("d_01-02.jpg", 50)]]
                  (1, 1, 0, 0) (10, 0, 50, 0)
        roleOf dir' "sub/d_01" `shouldBe` PlainImage
      it "reads a range in a sub-directory of the folder" $ \config -> do
        dir <- check config [[("sub/d_01.nef", 10), ("sub/d_02.nef", 10)]] [[("sub/d_01-02.jpg", 50)]]
                 (0, 0, 3, 0) (20, 50, 0, 0)
        componentsOf dir "sub/d_01-02" `shouldBe` Just ["sub/d_01", "sub/d_02"]
      it "links the names of a wrapped camera counter" $ \config -> do
        dir <- check config [[("d_9999.nef", 10), ("d_0001.nef", 10)]] [[("d_9999-0001.jpg", 50)]]
                 (0, 0, 3, 0) (20, 50, 0, 0)
        componentsOf dir "d_9999-0001" `shouldBe` Just ["d_9999", "d_0001"]
      it "never links a composite image as a component" $ \config' -> do
        -- A range regex under which a composite's name can be in
        -- another one's range: a_1-2-3 has the root a_1- and covers
        -- a_1-2 (itself a composite image) and a_1-3.
        let config = config' { cfgRangeRegex = fromMaybe (error "Invalid range regex") $
                                 mkRegex "^(.*[_-])([0-9]+)-([0-9]+)$" }
            dir = compositeFolder config [[("a_1.nef", 10)]]
                    [[("a_1-2.jpg", 50), ("a_1-2-3.jpg", 50), ("a_1-3.jpg", 5)]]
        componentsOf dir "a_1-2-3" `shouldBe` Just []
        componentsOf dir "a_1-2" `shouldBe` Just ["a_1"]
        componentsOf dir "a_1-3" `shouldBe` Just ["a_1"]
        linksAreConsistent dir
      it "doesn't make components of frames without a master processed" $ \config -> do
        -- Only JPEGs: the composite image, its components and their
        -- statuses stay standalone.
        dir <- check config [] [[("d_01.jpg", 5), ("d_02.jpg", 5), ("d_01-03.jpg", 50)]]
                 (0, 3, 0, 0) (0, 0, 60, 0)
        componentsOf dir "d_01-03" `shouldBe` Just ["d_01", "d_02"]
        forM_ ["d_01", "d_02", "d_01-03"] $ \name ->
          statusOf dir name `shouldBe` ImageStandalone
      it "leaves a component that is only a sidecar orphaned" $ \config -> do
        let dir = compositeFolder config [] [[("d_01-03.jpg", 50), ("d_03.xmp", 1)]]
        roleOf dir "d_03" `shouldBe` ComponentOf ("d_01-03" :| [])
        statusOf dir "d_03" `shouldBe` ImageOrphaned
        statusOf dir "d_01-03" `shouldBe` ImageStandalone
      it "doesn't make a movie a composite image, even with a poster" $ \config -> do
        let dir = compositeFolder config [nefs] [[("d_01-03.mov", 70), ("d_01-03.jpg", 50)]]
        roleOf dir "d_01-03" `shouldBe` PlainImage
        statusOf dir "d_01" `shouldBe` ImageUnprocessed
        linksAreConsistent dir
      it "doesn't link a movie as a component" $ \config -> do
        let dir = compositeFolder config [[("d_01.nef", 10), ("d_02.mov", 70)]]
                    [[("d_01-03.jpg", 50)]]
        componentsOf dir "d_01-03" `shouldBe` Just ["d_01"]
        roleOf dir "d_02" `shouldBe` PlainImage
        linksAreConsistent dir

  withContext $ do
    describe "addDirToRepo event merge" $ do
      let tagged path kind = Tagged path Event
            { eventKind = kind
            , eventName = "trip"
            , eventPeople = []
            }
          birthday = tagged "/src/trip/corydalis.yaml" BirthdayEvent
          getaway = tagged "/out/trip/corydalis.yaml" GetawayEvent
          picDirnoEvent = createTestPicDir "trip"
          withEvent ev = picDirnoEvent { pdEvent = ev }
          trees config = config { cfgSourceDirs = ["/src", "/src2"], cfgOutputDirs = ["/out"] }
      it "keeps an event when merging a new folder into one without" $ \ctx -> do
        let merged = addDirToRepo (ctxConfig ctx) (withEvent birthday) (Map.singleton "trip" picDirnoEvent)
        pdEvent (merged Map.! "trip") `shouldBe` birthday
        pdEventErrors (merged Map.! "trip") `shouldBe` []
      it "keeps an event when merging a folder without one into one with" $ \ctx -> do
        let merged = addDirToRepo (ctxConfig ctx) picDirnoEvent (Map.singleton "trip" (withEvent birthday))
        pdEvent (merged Map.! "trip") `shouldBe` birthday
      it "keeps the event of the source directory, if both have one" $ \ctx -> do
        let config = trees (ctxConfig ctx)
            mergedNew = addDirToRepo config (withEvent birthday) (Map.singleton "trip" (withEvent getaway))
            mergedOld = addDirToRepo config (withEvent getaway) (Map.singleton "trip" (withEvent birthday))
        pdEvent (mergedNew Map.! "trip") `shouldBe` birthday
        pdEvent (mergedOld Map.! "trip") `shouldBe` birthday
        -- The other file is kept as unused.
        pdEventErrors (mergedNew Map.! "trip") `shouldBe` [EventFileUnused "/out/trip/corydalis.yaml"]
        pdEventErrors (mergedOld Map.! "trip") `shouldBe` [EventFileUnused "/out/trip/corydalis.yaml"]
      it "keeps one of the events, if both are in source directories" $ \ctx -> do
        let config = trees (ctxConfig ctx)
            other = tagged "/src2/trip/corydalis.yaml" GetawayEvent
            merged = addDirToRepo config (withEvent birthday) (Map.singleton "trip" (withEvent other))
        pdEvent (merged Map.! "trip") `shouldSatisfy` (`elem` [birthday, other])
        pdEventErrors (merged Map.! "trip") `shouldSatisfy`
          (`elem` [[EventFileUnused "/src/trip/corydalis.yaml"], [EventFileUnused "/src2/trip/corydalis.yaml"]])
      it "keeps a day-to-day folder's file as for an event" $ \ctx -> do
        let dayToDay = DayToDay "/src/trip/corydalis.yaml"
            mergedNew = addDirToRepo (ctxConfig ctx) (withEvent dayToDay) (Map.singleton "trip" picDirnoEvent)
            mergedOld = addDirToRepo (ctxConfig ctx) picDirnoEvent (Map.singleton "trip" (withEvent dayToDay))
        pdEvent (mergedNew Map.! "trip") `shouldBe` dayToDay
        pdEvent (mergedOld Map.! "trip") `shouldBe` dayToDay
        pdEventErrors (mergedNew Map.! "trip") `shouldBe` []
        pdEventErrors (mergedOld Map.! "trip") `shouldBe` []
      it "keeps a day-to-day file of the source directory over an event" $ \ctx -> do
        let config = trees (ctxConfig ctx)
            dayToDay = DayToDay "/src/trip/corydalis.yaml"
            mergedNew = addDirToRepo config (withEvent dayToDay) (Map.singleton "trip" (withEvent getaway))
            mergedOld = addDirToRepo config (withEvent getaway) (Map.singleton "trip" (withEvent dayToDay))
        pdEvent (mergedNew Map.! "trip") `shouldBe` dayToDay
        pdEvent (mergedOld Map.! "trip") `shouldBe` dayToDay
      it "doesn't take a directory merely named like a source one for it" $ \ctx -> do
        let config = trees (ctxConfig ctx)
            -- "/src-old" starts like "/src", but isn't under it. Neither
            -- file is in a source directory, so this merge keeps the
            -- output one, from the folder being added; if "/src-old"
            -- counted as a source directory, its file would win instead.
            lookalike = tagged "/src-old/trip/corydalis.yaml" GetawayEvent
            out = tagged "/out/trip/corydalis.yaml" BirthdayEvent
            merged = addDirToRepo config (withEvent out) (Map.singleton "trip" (withEvent lookalike))
        pdEvent (merged Map.! "trip") `shouldBe` out
        pdEventErrors (merged Map.! "trip") `shouldBe` [EventFileUnused "/src-old/trip/corydalis.yaml"]
        -- And a real source directory's file wins over it, whatever the
        -- order: if both counted as source directories, the merge
        -- would keep the folder being added's file, the look-alike one.
        let real = addDirToRepo config (withEvent lookalike) (Map.singleton "trip" (withEvent birthday))
        pdEvent (real Map.! "trip") `shouldBe` birthday
        pdEventErrors (real Map.! "trip") `shouldBe` [EventFileUnused "/src-old/trip/corydalis.yaml"]
      it "keeps the errors of both directories, and adds the unused file" $ \ctx -> do
        let config = trees (ctxConfig ctx)
            ignored path = EventFileIgnored path "bad"
            withErrors ev errs = (withEvent ev) { pdEventErrors = errs }
            merged = addDirToRepo config
                       (withErrors getaway [ignored "/out2/trip/corydalis.yaml"])
                       (Map.singleton "trip" (withErrors birthday [ignored "/src2/trip/corydalis.yaml"]))
            -- A third directory, with a third file.
            third = addDirToRepo config
                      (withEvent (DayToDay "/out3/trip/corydalis.yaml")) merged
        pdEvent (merged Map.! "trip") `shouldBe` birthday
        sortOn show (pdEventErrors (merged Map.! "trip")) `shouldBe`
          sortOn show [ ignored "/out2/trip/corydalis.yaml", ignored "/src2/trip/corydalis.yaml"
                      , EventFileUnused "/out/trip/corydalis.yaml" ]
        pdEvent (third Map.! "trip") `shouldBe` birthday
        sort [ f | EventFileUnused f <- pdEventErrors (third Map.! "trip") ] `shouldBe`
          ["/out/trip/corydalis.yaml", "/out3/trip/corydalis.yaml"]

    describe "eventFileConflicts" $ do
      let dir name ev errs = (createTestPicDir name) { pdEvent = ev, pdEventErrors = errs }
          event = Event { eventKind = BirthdayEvent, eventName = "x", eventPeople = [] }
      it "reports nothing for folders without unused files" $ \_ ->
        map peItem (eventFileConflicts
          [ dir "a" (Tagged "/src/a/corydalis.yaml" event) []
          , dir "b" (DayToDay "/out/b/corydalis.yaml") [EventFileIgnored "/src/b/corydalis.yaml" "bad"]
          , dir "c" Unreviewed [] ])
          `shouldBe` []
      it "reports a folder with more than one file, naming them, the used one first" $ \_ -> do
        let errs = eventFileConflicts
                     [ dir "a" (Tagged "/src/a/corydalis.yaml" event)
                         [ EventFileUnused "/out/a/corydalis.yaml"
                         , EventFileIgnored "/out2/a/corydalis.yaml" "bad"
                         , EventFileUnused "/src2/a/corydalis.yaml" ]
                     , dir "b" Unreviewed [] ]
        map (peItem &&& peError) errs `shouldBe`
          [("a", "more than one corydalis.yaml: /src/a/corydalis.yaml, \
                 \/out/a/corydalis.yaml, /src2/a/corydalis.yaml")]

    describe "isUnderSourceDir" $ do
      let config ctx = (ctxConfig ctx) { cfgSourceDirs = ["/src", "/data/raw/"]
                                       , cfgOutputDirs = ["/out"] }
      it "finds paths under any source directory" $ \ctx -> do
        isUnderSourceDir (config ctx) "/src/2020/a/corydalis.yaml" `shouldBe` True
        isUnderSourceDir (config ctx) "/data/raw/a/corydalis.yaml" `shouldBe` True
      it "doesn't take other paths for them" $ \ctx -> do
        isUnderSourceDir (config ctx) "/out/a/corydalis.yaml" `shouldBe` False
        isUnderSourceDir (config ctx) "/src-old/a/corydalis.yaml" `shouldBe` False
        isUnderSourceDir (config ctx) "/data/rawer/a" `shouldBe` False
        isUnderSourceDir (config ctx) "src/a" `shouldBe` False

-- | Checks that restoring the sharing in a finished folder (as when it
-- is read from the repository cache) gives the same folder.
restoresAsIs :: PicDir -> Expectation
restoresAsIs dir = show (restoreSharing dir) `shouldBe` show dir
