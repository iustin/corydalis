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

module RepositorySpec (spec) where

import           Data.Default
import           Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map         as Map
import qualified Data.Set         as Set
import qualified Data.Text.Short  as TS
import           Data.Time (LocalTime (..), midnight)

import           Exif
import           Repository
import           Repository.Build  (finishFolder)
import           Repository.ValueIndex
import           Test.QuickCheck   (Gen, arbitrary, arbitraryBoundedEnum,
                                    checkCoverage, choose, cover, elements,
                                    forAll, listOf, oneof, (===))
import           TestImport
import           Utils.Timestamp   (Timestamp (..))

-- | A file for which exiftool reported the given MIME type.
fileWithMimeType :: Maybe Text -> File
fileWithMimeType mime =
  (simpleFile "a.jpg") { fileExif = def { exifMimeType = mkSym <$> mime } }

-- | A folder's declaration of an event of the given name, with a
-- person in it.
declared :: ShortText -> EventCuration
declared name = Tagged "c.yaml" (Event BirthdayEvent name ["Zed"])

-- | Folders by name, whose names and days are chosen apart, so that
-- the order of their days is not that of their names: often from a
-- few shared ones, so that days hold several folders, and sometimes
-- any.
genDatedFolders :: Gen RepoDirs
genDatedFolders = Map.fromList <$> listOf (do
  name <- oneof [ elements ["a", "b", "c", "2024-01-02 x"]
                , TS.fromText . pack <$> arbitrary ]
  day <- oneof [ elements [ fromGregorian 2023 12 31, fromGregorian 2024 1 1
                          , fromGregorian 2024 1 2 ]
               , ModifiedJulianDay <$> arbitrary ]
  return (name, (createTestPicDir name) { pdDate = day }))

-- | The width and the height of a picture: any two sides, or two
-- that are close to each other, so that sizes near a square, on
-- either side of the limit, are tried often.
genSize :: Gen (Int, Int)
genSize = oneof [(,) <$> side <*> side, nearSquare]
  where
    side = choose (1, 9000)
    nearSquare = do
      width <- side
      longer <- choose (- (width `div` 6), width `div` 6)
      return (width, max 1 (width + longer))

-- | The width and the height of a picture whose aspect ratio is
-- close to a border between two values of the aspect ratio, within a
-- few percent on either side, with either side as the longer one. The
-- borders are given in thousandths.
genSizeNearBorder :: Gen (Int, Int)
genSizeNearBorder = do
  border <- elements [1100, 1291, 1414, 1633, 1886, 3000]
  short <- choose (100, 6000)
  percent <- choose (96, 104)
  let long = (short * border * percent) `div` (1000 * 100)
  elements [(long, short), (short, long)]

spec :: Spec
spec = parallel $ do
  describe "inode info" $ do
    it "works without directories" $ \_ -> do
      let ii = InodeInfo "file.jpg" [] False (Timestamp 0) (Timestamp 0) 0
      inodeFullName ii `shouldBe` "file.jpg"
    it "returns the full path for an inode" $ \_ -> do
      let ii = InodeInfo "file.jpg" ["subdir", "dir"] False (Timestamp 0) (Timestamp 0) 0
      inodeFullName ii `shouldBe` "dir/subdir/file.jpg"

  describe "file info" $ do
    it "empty parents return the file name" $ \_ -> do
      let f = File { fileName = "file.jpg", fileCTime = Timestamp 0, fileMTime = Timestamp 0, fileSize = 0, fileParent = mkSym "", fileDirs = mkSym "", fileExif = def }
      fileFullPath f `shouldBe` "file.jpg"
      fileRelPath f `shouldBe` "file.jpg"
    it "returns the full path for a file" $ \_ -> do
      let f = File { fileName = "file.jpg", fileCTime = Timestamp 0, fileMTime = Timestamp 0, fileSize = 0, fileDirs = mkSym "", fileParent = mkSym "/pics/2022", fileExif = def }
      fileFullPath f `shouldBe` "/pics/2022/file.jpg"
      fileRelPath f `shouldBe` "file.jpg"
    it "returns the full path for a file with dirs" $ \_ -> do
      let f = File { fileName = "file.jpg", fileCTime = Timestamp 0, fileMTime = Timestamp 0, fileSize = 0, fileDirs = mkSym "dir/subdir", fileParent = mkSym "/pics/2022", fileExif = def }
      fileFullPath f `shouldBe` "/pics/2022/dir/subdir/file.jpg"
      fileRelPath f `shouldBe` "dir/subdir/file.jpg"

  describe "file MIME type" $ do
    forM_ ["image/jpeg", "image/png", "image/avif", "image/x-canon-cr2",
           "video/mp4", "video/quicktime"] $ \mime ->
      it ("uses the type reported by exiftool for " ++ show mime) $ \_ ->
        fileMimeType "image/jpeg" (fileWithMimeType (Just mime)) `shouldBe` mime
    -- Types that browsers treat as documents, malformed types, and header
    -- injection attempts all get the default.
    forM_ ["image/svg+xml", "IMAGE/SVG+XML", "text/html", "text/plain",
           "application/xhtml+xml", "application/pdf", "text/xml", "",
           "image/jpeg; charset=utf-8", "image/jpeg\r\nX-Injected: 1"] $ \mime ->
      it ("uses the default instead of " ++ show mime) $ \_ ->
        fileMimeType "image/jpeg" (fileWithMimeType (Just mime)) `shouldBe` "image/jpeg"
    it "uses the default without a reported type" $ \_ ->
      fileMimeType "video/mp4" (fileWithMimeType Nothing) `shouldBe` "video/mp4"

  describe "computeRepoStats" $ do
    it "returns empty event stats for an empty repository" $ \_ -> do
      rsEventStats (computeRepoStats Map.empty) `shouldBe` Map.empty
    it "counts the folders that declare an event, by its kind" $ \_ -> do
      let noEvent = createTestPicDir "none"
          birthday = (createTestPicDir "bday")
           { pdEvent = Tagged "c.yaml" Event { eventKind = BirthdayEvent, eventName = "x", eventPeople = [] } }
          occasion1 = (createTestPicDir "g1")
           { pdEvent = Tagged "c.yaml" Event { eventKind = GenericEvent, eventName = "a", eventPeople = [] } }
          occasion2 = (createTestPicDir "g2")
           { pdEvent = Tagged "c.yaml" Event { eventKind = GenericEvent, eventName = "b", eventPeople = [] } }
          dayToDay = (createTestPicDir "day") { pdEvent = DayToDay "c.yaml" }
          dirs = Map.fromList [(pdName d, d) | d <- [noEvent, birthday, occasion1, occasion2, dayToDay]]
      rsEventStats (computeRepoStats dirs) `shouldBe` Map.fromList
        [ (BirthdayEvent, 1)
        , (GenericEvent, 2)
        ]

  withConfig $ do
    describe "isHiddenComponent" $
      it "hides a component without a JPEG of its own" $ \config -> do
        let dir = compositeFolder config
                    [[("d_01.nef", 10), ("d_02.nef", 10), ("d_03.nef", 10), ("x.nef", 10)]]
                    [[("d_01-03.jpg", 50), ("d_02.jpg", 5)]]
            img n = pdImages dir Map.! n
        map (isHiddenComponent . img) ["d_01", "d_02", "d_03", "d_01-03", "x"]
          `shouldBe` [True, False, True, False, False]
    describe "bestMovie" $ do
      let movie = simpleFile "a.mp4"
          master = simpleFile "a.mov"
          withMovies config movs mmaster =
            (mkImage config "a" "folder" Nothing Nothing [simpleFile "a.jpg"]
               Nothing [] [] Nothing MediaImage def)
              { imgMovs = movs, imgMasterMov = mmaster }
      it "prefers the processed movies" $ \config ->
        bestMovie (withMovies config [movie] (Just master)) `shouldBe` Just movie
      it "falls back to the master movie" $ \config ->
        bestMovie (withMovies config [] (Just master)) `shouldBe` Just master
      it "returns nothing for images without movies" $ \config ->
        bestMovie (withMovies config [] Nothing) `shouldBe` Nothing
    describe "displaySizeForImage" $ do
      let sized w h o = def { exifWidth = Just w, exifHeight = Just h, exifOrientation = o }
          jpeg e = (simpleFile "a.jpg") { fileExif = e }
          raw e = (simpleFile "a.nef") { fileExif = e }
          image config r js =
            mkImage config "a" "test" r Nothing js Nothing [] [] Nothing MediaImage def
      it "is unknown without a file to view, or without both dimensions" $ \config -> do
        displaySizeForImage (simpleUntrackedImage config "test" "a") `shouldBe` Nothing
        displaySizeForImage (simpleRawImage config) `shouldBe` Nothing
        displaySizeForImage (image config Nothing [jpeg def { exifWidth = Just 10 }])
          `shouldBe` Nothing
        displaySizeForImage (image config Nothing [jpeg def { exifHeight = Just 10 }])
          `shouldBe` Nothing
      it "is unknown if a dimension isn't positive" $ \config ->
        -- Such a size has no aspect ratio.
        forM_ [(0, 10), (10, 0), (-10, 10), (10, -10)] $ \(w, h) ->
          displaySizeForImage (image config Nothing [jpeg $ sized w h OrientationTopLeft])
            `shouldBe` Nothing
      it "is the size of the file to view" $ \config -> do
        let rawFile = raw $ sized 600 400 OrientationTopLeft
        displaySizeForImage (image config (Just rawFile) []) `shouldBe` Just (600, 400)
        -- The jpeg is the one shown, as in the viewer.
        displaySizeForImage
          (image config (Just rawFile) [jpeg $ sized 300 200 OrientationTopLeft])
          `shouldBe` Just (300, 200)
      it "is the size of the movie, for an image with only movies" $ \config -> do
        let movie name w h = (simpleFile name) { fileExif = sized w h OrientationTopLeft }
            master = movie "a.mov" 1920 1080
            processed = movie "a.mp4" 720 1280
            withMovies r js movs mmaster =
              mkImage config "a" "test" r Nothing js mmaster movs [] Nothing MediaMovie def
        displaySizeForImage (withMovies Nothing [] [] (Just master))
          `shouldBe` Just (1920, 1080)
        -- The movie that is played: a processed one before the master.
        displaySizeForImage (withMovies Nothing [] [processed] (Just master))
          `shouldBe` Just (720, 1280)
        -- A picture comes before any movie.
        displaySizeForImage
          (withMovies Nothing [jpeg $ sized 300 200 OrientationTopLeft] [processed] (Just master))
          `shouldBe` Just (300, 200)
        displaySizeForImage
          (withMovies (Just (raw $ sized 600 400 OrientationTopLeft)) [] [processed] Nothing)
          `shouldBe` Just (600, 400)
        -- A movie whose size isn't known gives none.
        displaySizeForImage (withMovies Nothing [] [simpleFile "a.mp4"] (Just master))
          `shouldBe` Nothing
      it "keeps the size for the orientations that don't turn the image on its side" $ \config ->
        forM_ [ OrientationTopLeft, OrientationTopRight
              , OrientationBotRight, OrientationBotLeft ] $ \o ->
          displaySizeForImage (image config Nothing [jpeg $ sized 600 400 o])
            `shouldBe` Just (600, 400)
      it "swaps the size for the orientations that turn the image on its side" $ \config ->
        forM_ [ OrientationLeftTop, OrientationRightTop
              , OrientationRightBot, OrientationLeftBot ] $ \o ->
          displaySizeForImage (image config Nothing [jpeg $ sized 600 400 o])
            `shouldBe` Just (400, 600)

    describe "imageShape" $ do
      let sized w h o = def { exifWidth = Just w, exifHeight = Just h, exifOrientation = o }
          jpeg e = (simpleFile "a.jpg") { fileExif = e }
          raw e = (simpleFile "a.nef") { fileExif = e }
          image config r js =
            mkImage config "a" "test" r Nothing js Nothing [] [] Nothing MediaImage def
          shapeOf config w h o = imageShape (image config Nothing [jpeg $ sized w h o])
      it "is by the longer side" $ \config -> do
        shapeOf config 600 400 OrientationTopLeft `shouldBe` Just ShapeLandscape
        shapeOf config 400 600 OrientationTopLeft `shouldBe` Just ShapePortrait
      it "is a square when the longer side is at most a tenth longer" $ \config -> do
        shapeOf config 500 500 OrientationTopLeft `shouldBe` Just ShapeSquare
        shapeOf config 550 500 OrientationTopLeft `shouldBe` Just ShapeSquare
        shapeOf config 500 550 OrientationTopLeft `shouldBe` Just ShapeSquare
        shapeOf config 551 500 OrientationTopLeft `shouldBe` Just ShapeLandscape
        shapeOf config 500 551 OrientationTopLeft `shouldBe` Just ShapePortrait
        -- The tenth is of the shorter side, not of the longer one.
        shapeOf config 1000 909 OrientationTopLeft `shouldBe` Just ShapeLandscape
        shapeOf config 1000 910 OrientationTopLeft `shouldBe` Just ShapeSquare
      it "is that of the picture as shown, when the orientation turns it on its side" $ \config -> do
        shapeOf config 600 400 OrientationRightTop `shouldBe` Just ShapePortrait
        shapeOf config 400 600 OrientationLeftBot `shouldBe` Just ShapeLandscape
        shapeOf config 500 500 OrientationRightTop `shouldBe` Just ShapeSquare
        -- Upside down is not on its side.
        shapeOf config 600 400 OrientationBotRight `shouldBe` Just ShapeLandscape
      it "is that of the shown size, for any size and orientation" $ \config ->
        forAll ((,) <$> genSize <*> arbitraryBoundedEnum) $
          \((w, h), o) ->
            let img = image config Nothing [jpeg $ sized w h o]
                ratio :: (Int, Int) -> Rational
                ratio (shownWidth, shownHeight) =
                  toRational shownWidth / toRational shownHeight
                expected size
                  | ratio size > 11 / 10 = ShapeLandscape
                  | ratio size < 10 / 11 = ShapePortrait
                  | otherwise            = ShapeSquare
                shape = imageShape img
            in checkCoverage $
               cover 20 (shape == Just ShapeLandscape) "landscape" $
               cover 20 (shape == Just ShapePortrait) "portrait" $
               cover 20 (shape == Just ShapeSquare) "square" $
               shape === (expected <$> displaySizeForImage img)
      it "is that of the processed file, when the raw file has another" $ \config -> do
        -- A landscape, cropped to a portrait.
        let cropped = image config (Just (raw $ sized 600 400 OrientationTopLeft))
                        [jpeg $ sized 400 500 OrientationTopLeft]
            stats = updateStatsWithPic zeroStats cropped
        imageShape cropped `shouldBe` Just ShapePortrait
        shapeCount (Just ShapePortrait) stats `shouldBe` 1
        shapeCount (Just ShapeLandscape) stats `shouldBe` 0
      it "is unknown without a known size" $ \config -> do
        imageShape (simpleUntrackedImage config "test" "a") `shouldBe` Nothing
        imageShape (simpleRawImage config) `shouldBe` Nothing
      it "is that of the movie, for an image with only a movie" $ \config -> do
        let movieOf w h =
              mkImage config "a" "test" Nothing Nothing []
                (Just (simpleFile "a.mov") { fileExif = sized w h OrientationTopLeft })
                [] [] Nothing MediaMovie def
        imageShape (movieOf 1920 1080) `shouldBe` Just ShapeLandscape
        imageShape (movieOf 1080 1920) `shouldBe` Just ShapePortrait
        imageAspect (movieOf 1080 1920) `shouldBe` Just Aspect16x9
        shapeCount (Just ShapePortrait) (updateStatsWithPic zeroStats (movieOf 1080 1920))
          `shouldBe` 1
      it "is that of its own file for any role, also for a hidden component" $ \config -> do
        let alone = image config (Just (raw $ sized 600 400 OrientationTopLeft)) []
            hidden = alone { imgRole = ComponentOf ("a-b" :| []) }
            composite = alone { imgRole = CompositeOf (ImageRange "a" 1 2 1) [] }
        map isHiddenComponent [alone, hidden, composite] `shouldBe` [False, True, False]
        map imageShape [alone, hidden, composite]
          `shouldBe` replicate 3 (Just ShapeLandscape)
        shapeCount (Just ShapeLandscape) (computeImagesStats [alone, hidden, composite])
          `shouldBe` 3
    describe "imageAspect" $ do
      let sized w h o = def { exifWidth = Just w, exifHeight = Just h, exifOrientation = o }
          jpeg e = (simpleFile "a.jpg") { fileExif = e }
          image config js =
            mkImage config "a" "test" Nothing Nothing js Nothing [] [] Nothing MediaImage def
          aspectOf config w h = imageAspect (image config [jpeg $ sized w h OrientationTopLeft])
      it "is the named ratio that the sides have" $ \config -> do
        aspectOf config 1000 1000 `shouldBe` Just Aspect1x1
        aspectOf config 1000 800 `shouldBe` Just Aspect5x4
        aspectOf config 4000 3000 `shouldBe` Just Aspect4x3
        aspectOf config 6000 4000 `shouldBe` Just Aspect3x2
        aspectOf config 1920 1080 `shouldBe` Just Aspect16x9
      it "is the ratio of the longer side to the shorter, whichever is the width" $ \config -> do
        aspectOf config 4000 6000 `shouldBe` Just Aspect3x2
        aspectOf config 1080 1920 `shouldBe` Just Aspect16x9
        imageAspect (image config [jpeg $ sized 6000 4000 OrientationRightTop])
          `shouldBe` Just Aspect3x2
      it "is the nearest named ratio for sides that are not exactly one" $ \config -> do
        aspectOf config 4288 2848 `shouldBe` Just Aspect3x2
        aspectOf config 1920 1088 `shouldBe` Just Aspect16x9
        aspectOf config 4592 3448 `shouldBe` Just Aspect4x3
        -- 16:10 and 7:5 are no values of their own.
        aspectOf config 1920 1200 `shouldBe` Just Aspect3x2
        aspectOf config 1400 1000 `shouldBe` Just Aspect4x3
      it "changes from a ratio to the next at their geometric middle" $ \config -> do
        -- For a shorter side of 1000: the last longer side of a ratio
        -- and the first of the next. The middles are the square roots
        -- of 5/3, 2, 8/3 and 32/9, times 1000.
        let borders = [ (1290, Aspect5x4,  1291, Aspect4x3)
                      , (1414, Aspect4x3,  1415, Aspect3x2)
                      , (1632, Aspect3x2,  1633, Aspect16x9)
                      , (1885, Aspect16x9, 1886, AspectWide)
                      ]
        forM_ borders $ \(lastLong, lower, firstLong, upper) -> do
          aspectOf config lastLong 1000 `shouldBe` Just lower
          aspectOf config firstLong 1000 `shouldBe` Just upper
          -- The same with the height as the longer side.
          aspectOf config 1000 lastLong `shouldBe` Just lower
          aspectOf config 1000 firstLong `shouldBe` Just upper
      it "is 1:1 for a nearly square picture, and 5:4 from there on" $ \config -> do
        aspectOf config 1100 1000 `shouldBe` Just Aspect1x1
        aspectOf config 1000 1100 `shouldBe` Just Aspect1x1
        aspectOf config 1101 1000 `shouldBe` Just Aspect5x4
      it "is right for sides whose products don't fit a machine integer" $ \config -> do
        -- No picture is this large, but a damaged file can say so.
        let billion = 1000000000
        aspectOf config (3 * billion) (2 * billion) `shouldBe` Just Aspect3x2
        aspectOf config (16 * billion) (9 * billion) `shouldBe` Just Aspect16x9
        aspectOf config billion (6 * billion) `shouldBe` Just AspectUltraWide
        -- Ten times the difference of these sides doesn't fit either.
        let huge = billion * billion
            twoToOne = image config [jpeg $ sized (2 * huge) huge OrientationTopLeft]
        imageShape twoToOne `shouldBe` Just ShapeLandscape
        imageAspect twoToOne `shouldBe` Just AspectWide
      it "is wide up to three times the shorter side, and ultra-wide from there on" $ \config -> do
        aspectOf config 2000 1000 `shouldBe` Just AspectWide
        aspectOf config 1000 2000 `shouldBe` Just AspectWide
        aspectOf config 2999 1000 `shouldBe` Just AspectWide
        aspectOf config 3000 1000 `shouldBe` Just AspectUltraWide
        aspectOf config 1000 3000 `shouldBe` Just AspectUltraWide
        aspectOf config 9000 1000 `shouldBe` Just AspectUltraWide
      it "is unknown without a known size" $ \config -> do
        imageAspect (simpleUntrackedImage config "test" "a") `shouldBe` Nothing
        imageAspect (simpleRawImage config) `shouldBe` Nothing
      it "is that of its own file for any role, also for a hidden component" $ \config -> do
        let alone = image config [jpeg $ sized 600 400 OrientationTopLeft]
            hidden = (mkImage config "a" "test"
                        (Just (simpleFile "a.nef")
                                { fileExif = sized 600 400 OrientationTopLeft })
                        Nothing [] Nothing [] [] Nothing MediaImage def)
                       { imgRole = ComponentOf ("a-b" :| []) }
            composite = alone { imgRole = CompositeOf (ImageRange "a" 1 2 1) [] }
        map isHiddenComponent [alone, hidden, composite] `shouldBe` [False, True, False]
        map imageAspect [alone, hidden, composite]
          `shouldBe` replicate 3 (Just Aspect3x2)
        aspectCount (Just Aspect3x2) (computeImagesStats [alone, hidden, composite])
          `shouldBe` 3
      it "is the nearest ratio in proportion, for any size and orientation" $ \config ->
        forAll ((,) <$> oneof [genSize, genSizeNearBorder] <*> arbitraryBoundedEnum) $
          \((w, h), o) ->
            let img = image config [jpeg $ sized w h o]
                long = max w h
                short = min w h
                ratio :: Double
                ratio = fromIntegral long / fromIntegral short
                -- How far the ratio is from a named one in proportion:
                -- by their logarithms.
                apart :: (Double, ImageAspect) -> Double
                apart (named, _) = abs (log ratio - log named)
                nearest = minimumByEx (comparing apart)
                            [ (5 / 4, Aspect5x4), (4 / 3, Aspect4x3)
                            , (3 / 2, Aspect3x2), (16 / 9, Aspect16x9)
                            , (2, AspectWide) ]
                expected
                  | toRational long <= toRational short * (11 / 10) = Aspect1x1
                  | long >= 3 * short = AspectUltraWide
                  | otherwise         = snd nearest
                aspect = imageAspect img
                has value = aspect == Just value
            in checkCoverage $
               cover 5 (has Aspect1x1) "1:1" $
               cover 5 (has Aspect5x4) "5:4" $
               cover 5 (has Aspect4x3) "4:3" $
               cover 5 (has Aspect3x2) "3:2" $
               cover 5 (has Aspect16x9) "16:9" $
               cover 5 (has AspectWide) "wide" $
               cover 5 (has AspectUltraWide) "ultra-wide" $
               aspect === Just expected
      it "is 1:1 exactly for the pictures whose shape is a square" $ \config ->
        forAll (oneof [genSize, genSizeNearBorder]) $ \(w, h) ->
          let img = image config [jpeg $ sized w h OrientationTopLeft]
          in (imageAspect img == Just Aspect1x1)
               === (imageShape img == Just ShapeSquare)

    describe "roleName" $ do
      it "names a standard image, a composite image and a component" $ \config -> do
        let dir = compositeFolder config
                    [[("d_01.nef", 10), ("d_02.nef", 10), ("x.nef", 10), ("s_01-05.nef", 10)]]
                    [[("d_01-02.jpg", 50), ("d_02.jpg", 5)]]
            named n = roleName (imgRole (pdImages dir Map.! n))
        map named ["d_01-02", "d_01", "d_02", "x"]
          `shouldBe` [CompositeRole, ComponentRole, ComponentRole, PlainRole]
        -- A composite image also when none of its components exist.
        named "s_01-05" `shouldBe` CompositeRole
      it "counts the images of each role, hidden components included" $ \config -> do
        let dir = compositeFolder config
                    [[("d_01.nef", 10), ("d_02.nef", 10), ("d_03.nef", 10), ("x.nef", 10)]]
                    [[("d_01-03.jpg", 50), ("d_02.jpg", 5)]]
            stats = pdStats dir
            plain = pdStats (compositeFolder config [[("x.nef", 10)]] [])
        map (`roleCount` stats) [PlainRole, CompositeRole, ComponentRole]
          `shouldBe` [1, 1, 3]
        roleCount ComponentRole (sumStats stats stats) `shouldBe` 6
        -- A role that nothing has is not kept with a count of zero.
        sRoles plain `shouldBe` Map.singleton PlainRole 1
        roleCount CompositeRole plain `shouldBe` 0
      it "counts every image under exactly one role" $ \config ->
        forAll (listOf (elements [PlainImage, CompositeOf (ImageRange "a" 1 2 1) []
                                 , ComponentOf ("a-b" :| [])])) $ \roles ->
          let images = [ (simpleRawImage config) { imgRole = role } | role <- roles ]
              stats = computeImagesStats images
          in sum (Map.elems (sRoles stats)) === length images

    describe "compositeComponents" $
      it "gives a composite image's components in order, and nothing for others" $ \config -> do
        let dir = compositeFolder config
                    [[("d_02.nef", 10), ("d_03.nef", 10), ("s_01-05.nef", 10)]]
                    [[("d_01-03.jpg", 50)]]
            images = pdImages dir
            namesOf' among n =
              map imgName . toList <$> compositeComponents among (images Map.! n)
            namesOf = namesOf' images
        -- d_01 doesn't exist: d_02 is the first component.
        map namesOf ["d_01-03", "d_02", "s_01-05"]
          `shouldBe` [Just ["d_02", "d_03"], Nothing, Nothing]
        -- Only the components among the given images count.
        namesOf' (Map.delete "d_02" images) "d_01-03" `shouldBe` Just ["d_03"]
        namesOf' (Map.filterWithKey (\name _ -> name == "d_01-03") images) "d_01-03"
          `shouldBe` Nothing
    describe "NFData" $ do
      it "forces the media type" $ \_ ->
        evaluate (rnf (error "type" :: MediaType)) `shouldThrow` anyErrorCall
      it "forces image movie and untracked files" $ \config -> do
        let img = simpleRawImage config
        evaluate (rnf img) `shouldReturn` ()
        evaluate (rnf (img { imgMasterMov = Just (error "master-mov") }))
          `shouldThrow` anyErrorCall
        evaluate (rnf (img { imgMovs = [error "mov"] }))
          `shouldThrow` anyErrorCall
        evaluate (rnf (img { imgUntracked = [error "untracked"] }))
          `shouldThrow` anyErrorCall
      it "forces promoted image exif" $ \config -> do
        let img = simpleRawImage config
            thunked = img { imgExif = def { exifTitle = Just (error "title") } }
        evaluate (rnf thunked) `shouldThrow` anyErrorCall
      it "forces folder time sort, stats date range, and events" $ \_ -> do
        let dir = createTestPicDir "test"
        evaluate (rnf dir) `shouldReturn` ()
        evaluate (rnf (dir { pdTimeSort = Set.singleton (Just (error "time"), "a") }))
          `shouldThrow` anyErrorCall
        -- Inside the people list, as the event's own fields are strict
        -- and would throw before 'rnf' even runs.
        evaluate (rnf (dir { pdEvent = Tagged "c.yaml" (Event GenericEvent "x" [error "person"]) }))
          `shouldThrow` anyErrorCall
        evaluate (rnf (dir { pdStats = def { sDateRange = Just (error "range") } }))
          `shouldThrow` anyErrorCall

    describe "mkImageStatus" $ do
      it "classifies backing-file combinations" $ \config -> do
        let raw = simpleFile "a.nef"
            jpeg = simpleFile "a.jpg"
            sidecar = simpleFile "a.xmp"
        mkImageStatus config (Just raw) [] Nothing False `shouldBe` ImageUnprocessed
        mkImageStatus config (Just raw) [jpeg] Nothing False `shouldBe` ImageProcessed
        mkImageStatus config Nothing [jpeg] Nothing False `shouldBe` ImageStandalone
        mkImageStatus config Nothing [] (Just sidecar) False `shouldBe` ImageOrphaned
        mkImageStatus config Nothing [jpeg] (Just sidecar) False `shouldBe` ImageStandalone
        mkImageStatus config Nothing [] Nothing True `shouldBe` ImageProcessed
      it "errors when nothing backs the image" $ \config ->
        evaluate (mkImageStatus config Nothing [] Nothing False) `shouldThrow` anyErrorCall

    describe "stats and folder class" $ do
      it "counts sizes and files across image kinds" $ \config -> do
        let raw = mkImage config "a" "t" (Just $ fileSized "a.nef" 100) Nothing [] Nothing [] [] Nothing MediaImage def
            standalone = mkImage config "b" "t" Nothing Nothing [fileSized "b.jpg" 40] Nothing [] [] Nothing MediaImage def
            processed = mkImage config "c" "t" (Just $ fileSized "c.nef" 50) Nothing [fileSized "c.jpg" 20] Nothing [] [] Nothing MediaImage def
            orphaned = mkImage config "d" "t" Nothing (Just $ fileSized "d.xmp" 5) [] Nothing [] [] Nothing MediaImage def
            movie = mkImage config "e" "t" Nothing Nothing [] (Just $ fileSized "e.mov" 80) [] [] Nothing MediaMovie def
            untracked = mkImage config "f" "t" Nothing Nothing [] Nothing [] [fileSized "f.other" 7] Nothing MediaUnknown def
            stats = foldl' updateStatsWithPic zeroStats [raw, standalone, processed, orphaned, movie, untracked]
        sRaw stats `shouldBe` 1
        sStandalone stats `shouldBe` 1
        sProcessed stats `shouldBe` 1
        sOrphaned stats `shouldBe` 1
        sMovies stats `shouldBe` 1
        sUntracked stats `shouldBe` 1
        totalStatsCount stats `shouldBe` 6
        totalStatsSize stats `shouldBe` 100 + 40 + 50 + 20 + 5 + 80 + 7
        sRawSize stats `shouldBe` 150
      it "counts the images of each shape, and those without one" $ \config -> do
        let sized w h = def { exifWidth = Just w, exifHeight = Just h }
            jpegOf name w h =
              mkImage config name "t" Nothing Nothing
                [(simpleFile "x.jpg") { fileExif = sized w h }] Nothing [] [] Nothing MediaImage def
            unsized = mkImage config "d" "t" Nothing Nothing [simpleFile "d.jpg"]
                        Nothing [] [] Nothing MediaImage def
            stats = foldl' updateStatsWithPic zeroStats
                      [jpegOf "a" 600 400, jpegOf "b" 30 20, jpegOf "c" 400 600, unsized]
        shapeCount (Just ShapeLandscape) stats `shouldBe` 2
        shapeCount (Just ShapePortrait) stats `shouldBe` 1
        shapeCount (Just ShapeSquare) stats `shouldBe` 0
        shapeCount Nothing stats `shouldBe` 1
        -- A shape that nothing has is not kept with a count of zero.
        Map.keys (sShapes stats)
          `shouldBe` [Nothing, Just ShapePortrait, Just ShapeLandscape]
        Map.keys (sShapes (updateStatsWithPic zeroStats (jpegOf "e" 5 5)))
          `shouldBe` [Just ShapeSquare]
        shapeCount (Just ShapeLandscape) (sumStats stats stats) `shouldBe` 4
        shapeCount Nothing (sumStats stats stats) `shouldBe` 2
        shapeCount (Just ShapeSquare) (sumStats stats (updateStatsWithPic zeroStats (jpegOf "e" 5 5)))
          `shouldBe` 1
      it "counts the images of each aspect ratio, and those without one" $ \config -> do
        let sized w h = def { exifWidth = Just w, exifHeight = Just h }
            jpegOf name w h =
              mkImage config name "t" Nothing Nothing
                [(simpleFile "x.jpg") { fileExif = sized w h }] Nothing [] [] Nothing MediaImage def
            unsized = mkImage config "d" "t" Nothing Nothing [simpleFile "d.jpg"]
                        Nothing [] [] Nothing MediaImage def
            stats = foldl' updateStatsWithPic zeroStats
                      [jpegOf "a" 600 400, jpegOf "b" 30 20, jpegOf "c" 400 300, unsized]
        aspectCount (Just Aspect3x2) stats `shouldBe` 2
        aspectCount (Just Aspect4x3) stats `shouldBe` 1
        aspectCount (Just Aspect1x1) stats `shouldBe` 0
        aspectCount Nothing stats `shouldBe` 1
        -- A ratio that nothing has is not kept with a count of zero.
        Map.keys (sAspects stats)
          `shouldBe` [Nothing, Just Aspect4x3, Just Aspect3x2]
        Map.keys (sAspects (updateStatsWithPic zeroStats (jpegOf "e" 5 5)))
          `shouldBe` [Just Aspect1x1]
        aspectCount (Just Aspect3x2) (sumStats stats stats) `shouldBe` 4
        aspectCount Nothing (sumStats stats stats) `shouldBe` 2
        aspectCount (Just Aspect1x1) (sumStats stats (updateStatsWithPic zeroStats (jpegOf "e" 5 5)))
          `shouldBe` 1
      it "sums two stats structures" $ \_ -> do
        let a = zeroStats { sRaw = 1, sRawSize = 10 }
            b = zeroStats { sStandalone = 2, sStandaloneSize = 5 }
            s = sumStats a b
        sRaw s `shouldBe` 1
        sStandalone s `shouldBe` 2
        totalStatsSize s `shouldBe` 15
      it "maps stats onto folder classes" $ \_ -> do
        folderClassFromStats zeroStats `shouldBe` FolderEmpty
        folderClassFromStats (zeroStats { sRaw = 1 }) `shouldBe` FolderRaw
        folderClassFromStats (zeroStats { sRaw = 1, sProcessed = 1 }) `shouldBe` FolderUnprocessed
        folderClassFromStats (zeroStats { sStandalone = 1 }) `shouldBe` FolderStandalone
        folderClassFromStats (zeroStats { sStandalone = 1, sProcessed = 1 }) `shouldBe` FolderMixed
        folderClassFromStats (zeroStats { sOrphaned = 1 }) `shouldBe` FolderMixed
        folderClassFromStats (zeroStats { sProcessed = 1 }) `shouldBe` FolderProcessed
        folderClassFromStats (zeroStats { sMovies = 1 }) `shouldBe` FolderProcessed
      it "computes folderClass from the folder's stats" $ \config -> do
        folderClass (createTestPicDir "empty") `shouldBe` FolderEmpty
        folderClass (finishFolder (createTestPicDir "empty") { pdUntracked = [simpleFile "SHA1SUMS"] })
          `shouldBe` FolderEmpty
        folderClass (picDirWith "raw" [simpleRawImage config]) `shouldBe` FolderRaw

    describe "queries" $ do
      it "filters images by class" $ \config -> do
        let raw = simpleRawImage config
            jpeg = mkImage config "b" "test" Nothing Nothing [simpleFile "b.jpg"] Nothing [] [] Nothing MediaImage def
            dir = picDirWith "test" [raw, jpeg]
            repo = mkRepository (Map.singleton "test" dir)
        map imgName (filterImagesByClass [ImageUnprocessed] repo) `shouldBe` ["a"]
        map imgName (filterImagesByClass [ImageStandalone] repo) `shouldBe` ["b"]
      it "omits folder-level untracked files from allRepoFiles" $ \config -> do
        let dir = (picDirWith "test" [simpleRawImage config])
                    { pdUntracked = [simpleFile "SHA1SUMS"] }
            repo = mkRepository (Map.singleton "test" dir)
        map fileName (allRepoFiles repo) `shouldBe` ["a.nef"]
      it "reports image file kinds" $ \config -> do
        let raw = simpleRawImage config
            movie = mkImage config "m" "t" Nothing Nothing [] (Just $ simpleFile "m.mov") [] [] Nothing MediaMovie def
            untracked = simpleUntrackedImage config "t" "u"
        imageHasImages raw `shouldBe` True
        imageHasMovies raw `shouldBe` False
        imageHasMovies movie `shouldBe` True
        imageHasUntracked untracked `shouldBe` True
        imageHasUntracked raw `shouldBe` False
        null (allImageFiles raw) `shouldBe` False
        null (allViewableImageFiles raw) `shouldBe` False
      it "counts pictures in a folder" $ \config -> do
        let dir = picDirWith "test" [simpleRawImage config]
        numPics dir `shouldBe` 1
        numRawPics dir `shouldBe` 1
        hasViewablePics dir `shouldBe` False
        hasViewablePics (picDirWith "s" [mkImage config "b" "s" Nothing Nothing [simpleFile "b.jpg"] Nothing [] [] Nothing MediaImage def]) `shouldBe` True
      it "aggregates image problems" $ \config -> do
        let warned = (simpleRawImage config) { imgExif = def { exifWarning = Set.singleton "bad" } }
            clean = mkImage config "b" "test" Nothing Nothing [simpleFile "b.jpg"] Nothing [] [] Nothing MediaImage def
            dir = picDirWith "test" [warned, clean]
        imgProblems warned `shouldBe` Set.singleton "exif: bad"
        pdProblems dir Map.! Just "exif: bad" `shouldBe` 1
        pdProblems dir Map.! Nothing `shouldBe` 1
      it "builds time keys from exif dates" $ \config -> do
        let img = (simpleRawImage config) { imgExif = datedExif 2020 7 15 }
        imageYear img `shouldBe` Just 2020
        imageYearMonth img `shouldBe` Just (2020, 7)
        fst (imageTimeKey img) `shouldBe` Just (LocalTime (fromGregorian 2020 7 15) midnight)

  withContext $ do
    describe "countImagesBy" $ do
      it "counts images by attribute, the most frequent first" $ \ctx -> do
        let config = ctxConfig ctx
            imgs = [ simpleUntrackedImage config f n
                   | (f, n) <- [("a", "1"), ("b", "1"), ("b", "2"), ("c", "1")
                               , ("c", "2"), ("c", "3")] ]
        countImagesBy (Just . imgParent) imgs `shouldBe`
          [(3, "c"), (2, "b"), (1, "a")]
      it "orders equal counts by descending attribute" $ \ctx -> do
        let config = ctxConfig ctx
            imgs = map (simpleUntrackedImage config "f") ["x", "y", "z"]
        countImagesBy (Just . imgName) imgs `shouldBe`
          [(1, "z"), (1, "y"), (1, "x")]
      it "skips images without the attribute" $ \ctx -> do
        let config = ctxConfig ctx
            imgs = map (simpleUntrackedImage config "f") ["x", "y"]
            attr i = if imgName i == "x" then Nothing else Just (imgName i)
        countImagesBy attr imgs `shouldBe` [(1, "y")]
        countImagesBy (const (Nothing :: Maybe Int)) imgs `shouldBe` []

    describe "imageDateRange" $ do
      let dated config name date =
            exifImage config "f" name (\e -> e { exifCreateDate = date })
          day = localDay . etLocal
          dates = fmap (\((d1, a1), (d2, a2)) -> (day d1, a1, day d2, a2))
      it "finds the earliest and the latest dated images" $ \ctx -> do
        let config = ctxConfig ctx
            imgs = [ dated config "b" (Just (exifDate 2021 1 1))
                   , dated config "a" (Just (exifDate 2019 1 1))
                   , dated config "n" Nothing
                   , dated config "c" (Just (exifDate 2020 1 1))
                   ]
        dates (imageDateRange imgName imgs) `shouldBe`
          Just (fromGregorian 2019 1 1, "a", fromGregorian 2021 1 1, "b")
      it "orders images with the same date by attribute" $ \ctx -> do
        let config = ctxConfig ctx
            imgs = [ dated config n (Just (exifDate 2021 1 1)) | n <- ["y", "x", "z"] ]
        fmap (\((_, a1), (_, a2)) -> (a1, a2)) (imageDateRange imgName imgs)
          `shouldBe` Just ("x", "z")
      it "is the same image for a single dated image" $ \ctx -> do
        let imgs = [dated (ctxConfig ctx) "x" (Just (exifDate 2021 1 1))]
        fmap (\((_, a1), (_, a2)) -> (a1, a2)) (imageDateRange imgName imgs)
          `shouldBe` Just ("x", "x")
      it "is nothing without dated images" $ \ctx -> do
        let imgs = [dated (ctxConfig ctx) "x" Nothing]
        dates (imageDateRange imgName imgs) `shouldBe` Nothing
        dates (imageDateRange imgName []) `shouldBe` Nothing

    describe "folderDaySpan and folderDayCount" $ do
      let dated config name date =
            exifImage config "f" name (\e -> e { exifCreateDate = Just (exifDate 2021 1 date) })
      it "spans the days of the first and last dated pictures" $ \ctx -> do
        let config = ctxConfig ctx
            -- Its own day is another, as if it were dated by its name.
            dir = (picDirWith "f" [ dated config "b" 9
                                  , exifImage config "f" "n" id
                                  , dated config "a" 3 ])
                    { pdDate = fromGregorian 2019 5 4 }
        folderDaySpan dir `shouldBe` (fromGregorian 2021 1 3, fromGregorian 2021 1 9)
        folderDayCount dir `shouldBe` 7
      it "is the folder's own day without dated pictures" $ \ctx -> do
        let dir = (picDirWith "f" [exifImage (ctxConfig ctx) "f" "n" id])
                    { pdDate = fromGregorian 2019 5 4 }
        folderDaySpan dir `shouldBe` (fromGregorian 2019 5 4, fromGregorian 2019 5 4)
        folderDayCount dir `shouldBe` 1

    describe "setRepoDirs" $ do
      -- Over a repository that already has folders, which are all
      -- replaced.
      it "keeps the same folders by day, then by name" $ \_ ->
        forAll genDatedFolders $ \old -> forAll genDatedFolders $ \dirs ->
          let repo = setRepoDirs old startupRepository
              byDay = repoDirsByDay (setRepoDirs dirs repo)
              expected = sortOn (\dir -> (pdDate dir, pdName dir)) (Map.elems dirs)
          in map pdName (Map.elems byDay) `shouldBe` map pdName expected
      it "indexes the names of the same folders" $ \_ ->
        forAll genDatedFolders $ \old -> forAll genDatedFolders $ \dirs ->
          let repo = setRepoDirs old startupRepository
              values = repoValueIndex (setRepoDirs dirs repo)
          in map fst (valuesWithCounts (viFolders values))
               `shouldBe` Map.keys dirs
      it "counts each folder with its pictures" $ \ctx -> do
        let config = ctxConfig ctx
            two = picDirWith "two" [ exifImage config "two" "m" id
                                   , exifImage config "two" "n" id ]
            dirs = Map.fromList [ ("none", createTestPicDir "none")
                                , ("one", picDirWith "one"
                                            [exifImage config "one" "n" id])
                                , ("two", two) ]
            values = repoValueIndex (setRepoDirs dirs startupRepository)
        valuesWithCounts (viFolders values)
          `shouldBe` [("none", 0), ("one", 1), ("two", 2)]
      it "indexes the names of their declared events, each once with the\
         \ number of folders that declare it" $ \_ -> do
        let declaring name event =
              (name, (createTestPicDir name) { pdEvent = declared event })
            dayToDay = (createTestPicDir "d") { pdEvent = DayToDay "c.yaml" }
            dirs = Map.fromList
                     [ declaring "a" "Wedding", declaring "b" "Reunion"
                     , declaring "c" "Wedding"
                     , ("d", dayToDay), ("e", createTestPicDir "e") ]
            values = repoValueIndex (setRepoDirs dirs startupRepository)
        valuesWithCounts (viEvents values)
          `shouldBe` [("Reunion", 1), ("Wedding", 2)]
        -- And no longer those of the folders that it had.
        let other = Map.fromList [declaring "a" "Graduation"]
            replaced = repoValueIndex . setRepoDirs other $
                         setRepoDirs dirs startupRepository
        viEvents replaced `shouldBe` countedValues [("Graduation", 1)]
      it "leaves the index of the statistics' values" $ \_ -> do
        let exif = def { gExifCities = Map.singleton (Just (mkSym "Oslo")) 1 }
            repo = setRepoDirs (Map.singleton "a" (createTestPicDir "a")) $
                     setRepoExif exif startupRepository
        repoValueIndex repo `shouldBe`
          indexFolderNames [("a", 0)] (indexStatistics exif def)

    describe "setRepoExif" $ do
      let exif = def { gExifCities = Map.singleton (Just (mkSym "Oslo")) 1
                     , gExifPeople = Map.singleton (Just (mkSym "Jane")) 2 }
      it "sets the statistics, which are read back" $ \_ ->
        show (repoExif (setRepoExif exif startupRepository))
          `shouldBe` show exif
      it "indexes their values, and no longer those that it had" $ \_ -> do
        let had = def { gExifCities = Map.singleton (Just (mkSym "Rome")) 1
                      , gExifTitles = Map.singleton (Just (mkSym "Dusk")) 1 }
            repo = setRepoExif exif (setRepoExif had startupRepository)
        repoValueIndex repo `shouldBe` indexStatistics exif def
        viCities (repoValueIndex repo) `shouldBe` countedValues [("Oslo", 1)]
      it "leaves the index of the folders' names and events" $ \_ -> do
        let dir = (createTestPicDir "a") { pdEvent = declared "Wedding" }
            repo = setRepoExif exif $
                     setRepoDirs (Map.singleton "a" dir) startupRepository
        repoValueIndex repo `shouldBe`
          indexEventNames [("Wedding", 1)]
            (indexFolderNames [("a", 0)] (indexStatistics exif def))

    describe "imageNeighbours" $ do
      -- The folders of the images, all of one day unless given one.
      let dirOf f = picDirWith f []
          dated day f = (dirOf f) { pdDate = fromGregorian 2020 1 day }
          -- Results from the images and their folders.
          resultsIn dirs imgs =
            ( Map.fromList [ (resultKey (dirs (imgParent i)) i, i) | i <- imgs ]
            , Map.fromListWith earliest
                [ (folderDayKey (dirs (imgParent i)), i) | i <- imgs ] )
          earliest a b = if imageTimeKey a < imageTimeKey b then a else b
          results config =
            let mk (f, n) = simpleUntrackedImage config f n
            in resultsIn dirOf $
                 map mk [("a", "1"), ("b", "1"), ("b", "2"), ("b", "3"), ("c", "1")]
          neighbours res img = imageNeighbours res (dirOf (imgParent img)) img
          names = fmap (\i -> (imgParent i, imgName i))
          namesOf n = ( names (Just (nbFirst n)), names (nbPrevFolder n)
                      , names (nbPrev n), names (nbNext n)
                      , names (nbNextFolder n), names (Just (nbLast n)))
      it "finds all neighbours of an image in the middle" $ \ctx -> do
        let config = ctxConfig ctx
            img = simpleUntrackedImage config "b" "2"
        namesOf (neighbours (results config) img) `shouldBe`
          ( Just ("a", "1"), Just ("a", "1"), Just ("b", "1"), Just ("b", "3")
          , Just ("c", "1"), Just ("c", "1"))
      it "crosses folder boundaries for the previous and next images" $ \ctx -> do
        let config = ctxConfig ctx
            n = neighbours (results config) (simpleUntrackedImage config "b" "1")
            n' = neighbours (results config) (simpleUntrackedImage config "b" "3")
        names (nbPrev n) `shouldBe` Just ("a", "1")
        names (nbNext n') `shouldBe` Just ("c", "1")
      it "has no previous items for the first image" $ \ctx -> do
        let config = ctxConfig ctx
            img = simpleUntrackedImage config "a" "1"
        namesOf (neighbours (results config) img) `shouldBe`
          ( Just ("a", "1"), Nothing, Nothing, Just ("b", "1")
          , Just ("b", "1"), Just ("c", "1"))
      it "has no next items for the last image" $ \ctx -> do
        let config = ctxConfig ctx
            img = simpleUntrackedImage config "c" "1"
        namesOf (neighbours (results config) img) `shouldBe`
          ( Just ("a", "1"), Just ("b", "1"), Just ("b", "3"), Nothing
          , Nothing, Just ("c", "1"))
      it "orders the images of a folder by date, then by name" $ \ctx -> do
        let config = ctxConfig ctx
            datedImg name y = exifImage config "d" name (\e -> e { exifCreateDate = fmap (\y' -> exifDate y' 1 1) y })
            -- Names in the opposite order of the dates; undated first.
            imgs = [datedImg "1" (Just 2021), datedImg "2" (Just 2020), datedImg "3" Nothing]
            res = resultsIn dirOf imgs
            n = neighbours res (datedImg "2" (Just 2020))
        names (nbPrev n) `shouldBe` Just ("d", "3")
        names (nbNext n) `shouldBe` Just ("d", "1")
        names (Just (nbFirst n)) `shouldBe` Just ("d", "3")
        names (Just (nbLast n)) `shouldBe` Just ("d", "1")
      it "finds the neighbours of an image missing from the results" $ \ctx -> do
        let config = ctxConfig ctx
            n = neighbours (results config) (simpleUntrackedImage config "b" "15")
        namesOf n `shouldBe`
          ( Just ("a", "1"), Just ("a", "1"), Just ("b", "1"), Just ("b", "2")
          , Just ("c", "1"), Just ("c", "1"))
      it "uses the image itself as first and last for a single result" $ \ctx -> do
        let img = simpleUntrackedImage (ctxConfig ctx) "a" "1"
            single = resultsIn dirOf [img]
        neighbours single img `shouldBe`
          ImageNeighbours img Nothing Nothing Nothing Nothing img
      it "uses the image itself as first and last for empty results" $ \ctx -> do
        let img = simpleUntrackedImage (ctxConfig ctx) "a" "1"
        neighbours (Map.empty, Map.empty) img `shouldBe`
          ImageNeighbours img Nothing Nothing Nothing Nothing img
      it "orders the folders by day, then by name" $ \ctx -> do
        let config = ctxConfig ctx
            -- Named so that their order by name is not that of their
            -- days: "b" and "c" on the 1st, "a" on the 2nd.
            dirs f = dated (if f == "a" then 2 else 1) f
            imgs = [ simpleUntrackedImage config f "1" | f <- ["a", "b", "c"] ]
            n = imageNeighbours (resultsIn dirs imgs) (dirs "c") (simpleUntrackedImage config "c" "1")
        namesOf n `shouldBe`
          ( Just ("b", "1"), Just ("b", "1"), Just ("b", "1"), Just ("a", "1")
          , Just ("a", "1"), Just ("a", "1"))
