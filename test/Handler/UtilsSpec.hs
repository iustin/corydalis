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
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

module Handler.UtilsSpec (spec) where

import           TestImport

import           Data.Aeson    (encode)
import           Data.Default  (def)
import qualified Data.ByteString.Lazy as BSL

import           Data.Char     (isAlphaNum)
import           Data.Either   (isLeft)
import qualified Data.List     as List
import qualified Data.Map      as Map
import qualified Data.Text     as Text
import qualified Data.Text.Short as TS
import           Data.Time     (CalendarDiffDays (..), LocalTime (..), TimeZone (..),
                                TimeOfDay (..), ZonedTime (..), midnight,
                                utc)
import           Text.Blaze.Html.Renderer.Text (renderHtml)

import           Exif
import           Handler.Utils
import           Test.QuickCheck (Gen, arbitrary, choose, elements, forAll,
                                  frequency, listOf, oneof, suchThat, (===))
import           System.Directory (listDirectory)
import           System.Exit (ExitCode (..))
import           System.Process.Typed (byteStringInput, proc, readProcess,
                                       setStdin, setWorkingDir)
import           Indexer       (Atom (..), NumOp (..), StrOp (..), Symbol (..),
                                buildAtom, buildImageMap)
import           SearchLanguage (readSearch)
import           Repository    (Image (..), MediaType (..),
                                PicDir (..), RepoDirs, Repository (..),
                                repoDirs, resultKey)
import           Repository.Build (finishFolder)
import           Stats         (CameraInfo (..), Occurrence (..))

-- | A library of a folder "f" of a composite image and its two hidden
-- components (d_01, d_01-02, d_02 in that order), and a folder "g" of
-- two plain pictures (x, y).
randomLibrary :: Config -> Repository
randomLibrary config =
  let composite = compositeFolder config [[("d_01.nef", 10), ("d_02.nef", 10)]]
                                         [[("d_01-02.jpg", 50)]]
      plain = finishFolder (createTestPicDir "g")
                { pdImages = Map.fromList [ (imgName i, i)
                                          | n <- ["x", "y"]
                                          , let i = exifImage config "g" n id ] }
  in mkRepository (Map.fromList [("f", composite), ("g", plain)])

-- | The folder and the name of an image.
imageAddress :: Image -> (ShortText, Text)
imageAddress img = (imgParent img, TS.toText (unImageName (imgName img)))

spec :: Spec
spec = do
  withConfig $ describe "randomShownImage" $ do
    it "picks every picture shown, and never a hidden component" $ \config -> do
      picks <- replicateM 300 (randomShownImage randomBelow (randomLibrary config))
      setFromList (map imageAddress (catMaybes picks)) `shouldBe`
        (setFromList [("f", "d_01-02"), ("g", "x"), ("g", "y")] :: Set (ShortText, Text))
    it "reaches each picture of the search of all pictures from one position" $ \config -> do
      let library = randomLibrary config
          total = sum (map (length . pdImages) (Map.elems (repoDirs library)))
      -- The pictures found by the first draw, from each position.
      firsts <- fmap catMaybes . forM [0 .. total - 1] $ \position -> do
        draws <- newIORef (0 :: Int)
        pick <- randomShownImage (\_ -> modifyIORef' draws (+ 1) >> return position) library
        n <- readIORef draws
        return $ if n == 1 then imageAddress <$> pick else Nothing
      sort firsts `shouldBe`
        sort (map imageAddress (Map.elems (fst (buildImageMap ConstTrue library))))
    it "draws among the pictures shown after drawing hidden components only" $ \config -> do
      draws <- newIORef (0 :: Int)
      -- Position 0 is d_01, a hidden component.
      let alwaysZero _ = modifyIORef' draws (+ 1) >> return 0
      pick <- randomShownImage alwaysZero (randomLibrary config)
      imageAddress <$> pick `shouldBe` Just ("f", "d_01-02")
      readIORef draws `shouldReturn` randomShownTries + 1
    it "finds nothing in an empty library, or in one of hidden components only (which a scan doesn't make)" $ \config -> do
      randomShownImage randomBelow (mkRepository mempty) `shouldReturn` Nothing
      let library = randomLibrary config
          hidden = Map.adjust (\d -> d { pdImages = Map.delete "d_01-02" (pdImages d) }) "f" .
                   Map.delete "g" $ repoDirs library
      randomShownImage randomBelow (mkRepository hidden) `shouldReturn` Nothing
  describe "asSentence" $ do
    it "starts with a capital letter and ends with a full stop" $
      asSentence "a comma needs a value" `shouldBe` "A comma needs a value."
    it "keeps the end of a question" $
      asSentence "did you mean \"country\"?" `shouldBe` "Did you mean \"country\"?"
    it "keeps the end of an exclamation" $
      asSentence "stop!" `shouldBe` "Stop!"
    it "keeps a start that is no letter" $
      asSentence "\"or\" needs a term" `shouldBe` "\"or\" needs a term."
    prop "starts with the capital of the first letter" $ \letters ->
      let phrase = pack letters
      in asSentence phrase `shouldSatisfy`
           (Text.toUpper (Text.take 1 phrase) `Text.isPrefixOf`)
    prop "ends as a sentence does" $ \letters ->
      Text.takeEnd 1 (asSentence (pack letters)) `shouldSatisfy`
        (`elem` [".", "?", "!"])
    prop "changes nothing after the first letter but the end" $ \letters ->
      let phrase = pack letters
          others = Text.drop 1 phrase
      in asSentence phrase `shouldSatisfy` \sentence ->
           any ((`Text.isSuffixOf` sentence) . (others <>)) ["", "."]
  describe "separatedList" $ do
    let written = concatMap (uncurry (<>)) . separatedList " and "
    it "has nothing before one item, or for none" $ do
      written [] `shouldBe` ("" :: Text)
      written ["a"] `shouldBe` "a"
    it "has the last separator between two items" $
      written ["a", "b"] `shouldBe` "a and b"
    it "has commas before the items between, and the last separator once" $ do
      written ["a", "b", "c"] `shouldBe` "a, b and c"
      written ["a", "b", "c", "d"] `shouldBe` "a, b, c and d"
      concatMap (uncurry (<>)) (separatedList ", " ["a", "b", "c"])
        `shouldBe` ("a, b, c" :: Text)
    prop "keeps the items, in their order" $ \items ->
      map snd (separatedList " or " items) `shouldBe` (items :: [Int])
  describe "hintDescription" $
    it "says the kind of event that a folder looks like, and why" $ do
      hintDescription SeveralDays `shouldBe`
        "It looks like a getaway, as its pictures span more than two days."
      hintDescription AWeekOrMore `shouldBe`
        "It looks like a vacation, as its pictures span a week or more."
      hintDescription ManyPictures `shouldBe`
        "It looks like an occasion, as it has at least 52 pictures."
  formatPeriodSpec
  plotTextSpec
  keeperRateSpec
  labelsSpec
  timeSpec
  lensSpec
  imageSpec
  valueLinksSpec
  statsSpec

keeperRateSpec :: Spec
keeperRateSpec = describe "formatKeeperRate" $ do
  it "formats the rate as a percentage" $
    formatKeeperRate 0.5 `shouldBe` "50.00%"
  it "keeps two decimals" $
    formatKeeperRate (1 / 3) `shouldBe` "33.33%"

plotTextSpec :: Spec
plotTextSpec = describe "chart text" $ do
  it "escapes the characters Plotly reads as markup" $ do
    escapePlotText "<a href=\"https://evil.example\">Canon</a>"
      `shouldBe` "&lt;a href=\"https://evil.example\"&gt;Canon&lt;/a&gt;"
    -- Ampersands first, so that entities show as written.
    escapePlotText "A&amp;B" `shouldBe` "A&amp;amp;B"
  it "keeps quotes, which Plotly wouldn't decode as entities" $
    escapePlotText "EF 70-200mm \"II\" 'L'" `shouldBe` "EF 70-200mm \"II\" 'L'"
  it "is escaped in the charts' data, but not the trusted parts" $ do
    let series = def { gdName = plotText "<b>Nikon</b>"
                     , gdX = Just [plotText "<i>Z</i>"]
                     , gdY = Just [1 :: Int]
                     , gdText = Just [PlotText "a&b"]
                     , gdExtra = [("hovertemplate", "%{label}<extra></extra>")]
                     } :: GraphData PlotText Int Int
        json = BSL.toStrict (encode series)
    json `shouldSatisfy` ("&lt;b&gt;Nikon&lt;/b&gt;" `isInfixOf`)
    json `shouldSatisfy` ("&lt;i&gt;Z&lt;/i&gt;" `isInfixOf`)
    json `shouldSatisfy` ("a&amp;b" `isInfixOf`)
    json `shouldSatisfy` ("%{label}<extra></extra>" `isInfixOf`)
    json `shouldNotSatisfy` ("<b>" `isInfixOf`)

formatPeriodSpec :: Spec
formatPeriodSpec = describe "formatPeriod" $ do
  it "counts both days" $
    formatPeriod (fromGregorian 2024 3 5) (fromGregorian 2024 3 5)
      `shouldBe` "1 day"
  it "uses weeks and days" $
    formatPeriod (fromGregorian 2024 3 1) (fromGregorian 2024 3 10)
      `shouldBe` "1 week and 3 days"
  it "uses calendar months" $ do
    -- February 2024 has 29 days, March 31; both are a month.
    formatPeriod (fromGregorian 2024 2 1) (fromGregorian 2024 2 29)
      `shouldBe` "1 month"
    formatPeriod (fromGregorian 2024 3 1) (fromGregorian 2024 3 31)
      `shouldBe` "1 month"
  it "uses calendar years, and keeps the two largest units" $ do
    formatPeriod (fromGregorian 2023 1 1) (fromGregorian 2023 12 31)
      `shouldBe` "1 year"
    formatPeriod (fromGregorian 2022 1 1) (fromGregorian 2024 3 20)
      `shouldBe` "2 years and 2 months"

labelsSpec :: Spec
labelsSpec = describe "labels" $ do
  let classes = [minBound .. maxBound] :: [FolderClass]
      distinct xs = length (ordNub xs) == length xs
  it "has distinct names for all folder classes" $ do
    map fcName classes `shouldSatisfy` distinct
    map fcShortName classes `shouldSatisfy` distinct
    map fcDescription classes `shouldSatisfy` distinct
    fcName FolderUnprocessed `shouldBe` "not fully processed"
    fcShortName FolderUnprocessed `shouldBe` "in progress"
  it "has icons for all folder classes" $ do
    forM_ classes $ \c -> fcIcon c `shouldNotBe` []
    fcIcon FolderProcessed `shouldBe` [iconRaw, iconProcessed, iconDone]
    fcIcon FolderUnprocessed `shouldBe` [iconRaw, iconProcessed, iconWIP]
    fcIcon FolderEmpty `shouldBe` [iconFolder]
  it "has icons for all image statuses" $ do
    isIcon ImageProcessed `shouldBe` [iconRaw, iconProcessed]
    isIcon ImageUnprocessed `shouldBe` [iconRaw]
    isIcon ImageStandalone `shouldBe` [iconProcessed]
    isIcon ImageOrphaned `shouldBe` [iconPlainFile]
  it "has a Font Awesome icon for all search symbols" $ do
    let icons = map atomIcon [minBound .. maxBound]
    forM_ icons (`shouldSatisfy` ("fa-" `isPrefixOf`))
    atomIcon TCamera `shouldBe` "fa-solid fa-camera"
  it "describes flash sources" $
    map formatFlashSource (Nothing : map Just [minBound .. maxBound])
      `shouldSatisfy` distinct
  it "formats unknown symbols" $ do
    formatMaybeSymbolUnknown Nothing `shouldBe` "unknown"
    formatMaybeSymbolUnknown (Just (mkSym "Nikon")) `shouldBe` "Nikon"
  it "quotes text for a shell" $ do
    shellQuote "a b" `shouldBe` "'a b'"
    shellQuote "" `shouldBe` "''"
    shellQuote "it's" `shouldBe` "'it'\\''s'"
    shellQuote "''" `shouldBe` "''\\'''\\'''"
  it "shows text quoted for a shell, in a span keeping its spaces" $
    unpack (renderHtml (quoteMarkup "it's  a<b")) `shouldBe` quotedPathHtml "it's  a<b"
  it "quotes text so that a shell reads it back as it is" $
    -- All the cases in one run of the shell, in a directory of its own
    -- (should the quoting break, a case could run a command): printf
    -- writes each argument followed by a NUL, which no case has.
    withSystemTempDirectory "corydalis-shell" $ \dir -> do
      let script = "printf '%s\\0'" <> concatMap ((" " <>) . shellQuote) shellCases
      (code, out, err) <- readProcess $
        setWorkingDir dir $
        setStdin (byteStringInput (BSL.fromStrict (encodeUtf8 script))) (proc "sh" [])
      (code, err) `shouldBe` (ExitSuccess, "")
      BSL.split 0 out `shouldBe` map (BSL.fromStrict . encodeUtf8) shellCases ++ [""]
      listDirectory dir `shouldReturn` []
  prop "quotes any text so that unquoting it gives it back" $
    forAll shellText $ \t ->
      unquoteWord (unpack (shellQuote t)) === Just (unpack t)
  it "unquotes only what the shell would read as quoted" $ do
    -- So that the property above can fail.
    unquoteWord "'it's'" `shouldBe` Nothing
    unquoteWord "'a" `shouldBe` Nothing
    unquoteWord "a" `shouldBe` Nothing
    unquoteWord "'a'\\''b'" `shouldBe` Just "a'b"
  it "writes a command that writes text to a file" $ do
    hereDocCommand "/a/b c" "kind: x\n" `shouldBe` "cat >| '/a/b c' <<'EOF'\nkind: x\nEOF\n"
    -- With a newline at the end of the text.
    hereDocCommand "f" "a\nb" `shouldBe` "cat >| 'f' <<'EOF'\na\nb\nEOF\n"
    hereDocCommand "f" "" `shouldBe` "cat >| 'f' <<'EOF'\nEOF\n"
  it "ends the text with a marker that no line of it is" $ do
    hereDocCommand "f" "EOF\n" `shouldBe` "cat >| 'f' <<'EOF1'\nEOF\nEOF1\n"
    hereDocCommand "f" "EOF1\nEOF" `shouldBe` "cat >| 'f' <<'EOF2'\nEOF1\nEOF\nEOF2\n"
    -- Only whole lines count.
    hereDocCommand "f" " EOF\nEOF \nEOFx\n" `shouldBe` "cat >| 'f' <<'EOF'\n EOF\nEOF \nEOFx\nEOF\n"
  it "writes commands that write the text to the file, in a shell" $
    -- All the cases in one run of the shell, in a directory of its own
    -- (should the command break, a line could run a command): each case
    -- writes its own file, named with what a shell treats specially. The
    -- shell doesn't overwrite files with @>@, and the first file is there
    -- already.
    withSystemTempDirectory "corydalis-heredoc" $ \dir -> do
      let names = [ tshow i <> suffix
                  | (i, suffix) <- zip [1 :: Int ..] (List.cycle hereDocNames) ]
          cases = zip names hereDocCases
          script = "set -C\n" <> concatMap (uncurry hereDocCommand) cases
      forM_ (take 1 cases) $ \(name, _) ->
        writeFile (dir </> unpack name) ("old\n" :: ByteString)
      (code, out, err) <- readProcess $
        setWorkingDir dir $
        setStdin (byteStringInput (BSL.fromStrict (encodeUtf8 script))) (proc "sh" [])
      (code, out, err) `shouldBe` (ExitSuccess, "", "")
      sort <$> listDirectory dir `shouldReturn` sort (map (unpack . fst) cases)
      forM_ cases $ \(name, text) -> do
        written <- readFile (dir </> unpack name)
        (name, decodeUtf8 written) `shouldBe` (name, withNewline text)
  prop "writes commands that write any text to any file" $
    forAll shellText $ \path -> forAll (oneof [shellText, markerText]) $ \text ->
      readHereDoc (hereDocCommand path text) === Just (unpack path, withNewline text)
  it "reads only what the shell would read as writing a file" $ do
    -- So that the property above can fail.
    readHereDoc "cat >| 'f' <<'EOF'\na\nEOF\n" `shouldBe` Just ("f", "a\n")
    readHereDoc "cat >| 'f' <<'EOF'\nEOF\nEOF\n" `shouldBe` Nothing
    readHereDoc "cat >| 'f' <<EOF\na\nEOF\n" `shouldBe` Nothing
    readHereDoc "cat >| 'f' <<'EOF'\na\nEOF" `shouldBe` Nothing
    readHereDoc "cat >> 'f' <<'EOF'\na\nEOF\n" `shouldBe` Nothing
    readHereDoc "cat > 'f' <<'EOF'\na\nEOF\n" `shouldBe` Nothing

timeSpec :: Spec
timeSpec = describe "time formatting" $ do
  let zoned = ZonedTime (LocalTime (fromGregorian 2024 3 5) midnight) utc
  it "formats local times" $
    showLocalTime zoned `shouldBe` "2024-03-05 00:00:00.0000 UTC"
  it "formats local times with whole seconds" $ do
    showLocalTimeSeconds zoned `shouldBe` "2024-03-05 00:00:00 UTC"
    let frac = zoned { zonedTimeToLocalTime =
                         LocalTime (fromGregorian 2024 3 5)
                                   (TimeOfDay 3 8 52.520_415_773_751) }
    showLocalTimeSeconds frac `shouldBe` "2024-03-05 03:08:52 UTC"
  it "formats exif times, with their zone if they have one" $ do
    showExifTime (zonedExifTime zoned) `shouldBe` "2024-03-05 00:00:00.0000 UTC"
    showExifTime (ExifTime (zonedTimeToLocalTime zoned) Nothing)
      `shouldBe` "2024-03-05 00:00:00.0000"
  let summer = ZonedTime (LocalTime (fromGregorian 2024 7 1) (TimeOfDay 14 0 0.250_123_456))
                         (TimeZone 120 True "CEST")
      winter = ZonedTime (LocalTime (fromGregorian 2024 1 15) (TimeOfDay 13 0 0))
                         (TimeZone 60 False "CET")
  it "shows a file's time to whole seconds, the full time on hover" $
    renderHtml (fileTimeHtml summer)
      `shouldBe` "<time datetime=\"2024-07-01T14:00:00.250+02:00\" \
                 \title=\"2024-07-01 14:00:00.2501 CEST\">2024-07-01 14:00:00</time>"
  it "names the zones of times once each, in their order" $ do
    zoneNames [summer, winter, summer] `shouldBe` Just "CEST/CET"
    zoneNames [winter] `shouldBe` Just "CET"
    zoneNames [] `shouldBe` Nothing
  it "shows an exif time to whole seconds, with its zone" $ do
    let frac = zoned { zonedTimeToLocalTime =
                         LocalTime (fromGregorian 2024 3 5)
                                   (TimeOfDay 3 8 52.5) }
    renderHtml (exifTimeHtml (zonedExifTime frac))
      `shouldBe` "<time datetime=\"2024-03-05T03:08:52.500+00:00\" \
                 \title=\"2024-03-05 03:08:52.5000 UTC\">2024-03-05 03:08:52 UTC</time>"
  it "shows an exif time without a zone as a local time, saying so on hover" $
    renderHtml (exifTimeHtml (ExifTime (LocalTime (fromGregorian 2012 3 5)
                                                  (TimeOfDay 15 13 51.4))
                                       Nothing))
      `shouldBe` "<time datetime=\"2012-03-05T15:13:51.400\" \
                 \title=\"2012-03-05 15:13:51.4000, no time zone in the file\">\
                 \2012-03-05 15:13:51</time>"
  it "formats dates" $ do
    showLocalDate (fromGregorian 2024 3 5) `shouldBe` "2024-03-05"
    showLocalDateWithFormat "%Y" (fromGregorian 2024 3 5) `shouldBe` "2024"
  it "formats durations in days" $ do
    showDaysDuration (CalendarDiffDays 0 5) `shouldBe` "5 days"
    showDaysDuration (CalendarDiffDays 2 5) `shouldBe` "2 months and 5 days"
  it "formats rates and percentages" $ do
    formatPicRate 10 5 7 `shouldBe` "3.50"
    formatPercent 12.5 `shouldBe` Just "12.50"
    formatPercent (0 / 0) `shouldBe` Nothing
  it "formats sizes in binary units" $ do
    showBinary (1024 :: Int) `shouldBe` "1KiB"
    showBinary (2048 :: Int) `shouldBe` "2KiB"
    showBinary (0 :: Int) `shouldBe` "0B"

lensSpec :: Spec
lensSpec = describe "lens formatting" $ do
  it "formats apertures" $ do
    let aperture = renderHtml . showLensAperture
    aperture Nothing `shouldBe` "?"
    aperture (Just (FixedAperture 2.8)) `shouldBe` "<i>f</i>/2.8 (2.800)"
    aperture (Just (VariableAperture 3.5 5.6))
      `shouldBe` "<i>f</i>/3.5-5.6 (3.500-5.600)"
  it "formats focal lengths" $ do
    showLensFL Nothing `shouldBe` "?"
    showLensFL (Just (Prime 50)) `shouldBe` "50mm (50.000)"
    showLensFL (Just (Zoom 24 70)) `shouldBe` "24-70mm (24.000-70.000)"
  it "names the others lens" $
    liName lensOthers `shouldBe` mkSym "others"
  it "links to the lens page" $
    lensInfoRoute (lensOthers { liName = mkSym "50mm" }) `shouldBe` LensInfoR "50mm"

imageSpec :: Spec
imageSpec = withConfig $ describe "images" $ do
  it "formats the exif date of an image" $ \config -> do
    let img = simpleUntrackedImage config "f" "a"
        dated = img { imgExif = (imgExif img) { exifCreateDate = Just (exifDate 2024 3 5) } }
    showExifDate img `shouldBe` "?"
    showExifDate dated `shouldBe` "2024-03-05 00:00:00.0000 UTC"
  it "marks orphaned images" $ \config -> do
    let img = simpleUntrackedImage config "f" "a"
    imgRowClass img { imgStatus = ImageOrphaned } `shouldBe` "danger"
    imgRowClass img { imgStatus = ImageProcessed } `shouldBe` ""
  it "looks up images in a repository" $ \config -> do
    let img = simpleUntrackedImage config "f" "a"
        dirs = Map.singleton "f" ((createTestPicDir "f") { pdImages = Map.singleton "a" img }) :: RepoDirs
        repo = mkRepository dirs
    imgName <$> lookupImage repo "f" "a" `shouldBe` Just "a"
    imgName <$> lookupImage repo "f" "b" `shouldBe` Nothing
    imgName <$> lookupImage repo "g" "a" `shouldBe` Nothing
  it "builds resolution parameters" $ \config -> do
    let img = simpleUntrackedImage config "f" "a"
    makeResParam 100 `shouldBe` [(resolutionParam, "100")]
    imageBytesAtRes img 100 `shouldBe` (ImageBytesR "f" "a", [(resolutionParam, "100")])
  it "picks nothing at random from no images" $
    const $ randomPick Map.empty `shouldReturn` Nothing
  it "picks the only image at random" $ \config -> do
    let img = simpleUntrackedImage config "f" "a"
    picked <- randomPick (Map.singleton (resultKey (createTestPicDir "f") img) img)
    imgName <$> picked `shouldBe` Just "a"
  it "builds the aperture and focal length chart" $ \config -> do
    let shot n fl aper = exifImage config "f" n $ \e ->
          e { exifFocalLength = fl, exifAperture = aper }
        imgs = [ shot "a" (Just 50) (Just 2.8), shot "b" (Just 50) (Just 2.8)
               , shot "c" (Just 35) (Just 4), shot "d" Nothing (Just 4) ]
    computeApFLStats imgs `shouldBe` Map.fromList [((35, 4), 1), ((50, 2.8), 2)]
    let json = toStrict (encode (buildLensApFL imgs))
    json `shouldSatisfy` ("50.0mm @ f/2.8: 2 images" `isInfixOf`)
    json `shouldSatisfy` ("\"ytickvals\":[2.8,4]" `isInfixOf`)

-- | A value as a link to a search may be given one: any text, or a
-- number, alone, with a comparison in front or as a range, as the
-- rows of the lists of numbers have them.
genLinkedValue :: Gen Text
genLinkedValue = oneof
  [ pack <$> arbitrary
  , number
  , (<>) <$> elements ["<", "<=", ">=", ">"] <*> number
  , (\low high -> low <> ".." <> high) <$> number <*> number
  ]
  where number = tshow <$> choose (0, 3000 :: Int)

valueLinksSpec :: Spec
valueLinksSpec = describe "valueSearchParams" $ do
  let linked symbol value = case valueSearchParams symbol value of
        [("q", written)] -> written
        params           -> error ("not one text: " <> show params)
  it "writes the search for a value as text" $ do
    linked TCamera (Just "Nikon D850") `shouldBe` "camera=\"Nikon D850\""
    linked TRating (Just "5") `shouldBe` "rating:5"
    linked TMonth (Just "June") `shouldBe` "month:June"
  it "writes the search for a comparison or a range, as some lists have them" $ do
    readSearch (linked TYear (Just "2010..2015"))
      `shouldBe` Right (Year (OpRange 2010 2015))
    linked TFStop (Just "<=0.95") `shouldBe` "f-stop<=0.95"
    linked TFocalLength (Just "24mm..34mm")
      `shouldBe` "focal-length:24mm..34mm"
  it "writes the search for what has no value" $
    linked TCamera Nothing `shouldBe` "no:camera"
  it "takes a text as the whole value, whatever it starts with" $
    readSearch (linked TCountry (Just "~ita"))
      `shouldBe` Right (Country (OpEqual "~ita"))
  it "says what was asked when the symbol has no such value" $ do
    linked TYear (Just "soon") `shouldBe` "year=soon"
    linked TFolder Nothing `shouldBe` "no:folder"
    readSearch (linked TYear (Just "soon")) `shouldSatisfy` isLeft
    readSearch (linked TFolder Nothing) `shouldSatisfy` isLeft
    -- No list has a type in this case, so it is no value here; the
    -- language reads a word in any case, and so reads what was asked.
    linked TType (Just "Movie") `shouldBe` "type=Movie"
    readSearch (linked TType (Just "Movie")) `shouldBe` Right (Type MediaMovie)
  -- Of a text symbol every text is a value. Of the others few of the
  -- generated ones are, beyond the numbers; the language's own tests
  -- have, for every field, that a search is read back as it is
  -- written.
  prop "means the value of the symbol, where the symbol has it" $
    forAll ((,) <$> elements [minBound .. maxBound] <*> genLinkedValue) $
    \(symbol, value) ->
      forM_ (buildAtom (Just . OpEqual . TS.fromText) symbol value) $ \whole ->
        (symbol, value, readSearch (linked symbol (Just value)))
          `shouldBe` (symbol, value, Right whole)

statsSpec :: Spec
statsSpec = describe "statistics" $ do
  let occ n = Occurrence { ocFiles = n, ocFileSize = fromIntegral n * 10
                         , ocFolders = 1, ocData = "d" <> tshow n
                         , ocTrends = Map.singleton (2024, 1) (fromIntegral n)
                         , ocDateRange = Nothing } :: Occurrence Text
      stats = Map.fromList [ ("a", occ 1), ("b", occ 5), ("c", occ 3), ("d", occ 2) ]
      names = map (\(_, _, k, _, _) -> k)
  it "keeps all items when under the limit" $
    names (buildTopNItems "others" stats 4) `shouldBe` ["b", "c", "d", "a"]
  it "groups the items over the limit as others" $ do
    let top = buildTopNItems "others" stats 3
    names top `shouldBe` ["Others", "c", "b"]
    case top of
      (cnt, sz, _, d, tr):_ -> do
        (cnt, sz, d) `shouldBe` (3, 30, "others")
        tr `shouldBe` Map.singleton (2024, 1) 3
      [] -> expectationFailure "No items"
  it "builds the camera and lens charts" $ do
    let json = toStrict . encode $
          buildCamLensStats "others" 2 2 TS.fromText TS.fromText
            stats
    json `shouldSatisfy` ("\"imagecount\"" `isInfixOf`)
    json `shouldSatisfy` ("\"trends\"" `isInfixOf`)
    json `shouldSatisfy` ("\"Others\"" `isInfixOf`)
    json `shouldSatisfy` ("2024-1" `isInfixOf`)
  it "counts items" $
    countItems ["a", "b", "a" :: Text] `shouldBe` [("a", 2), ("b", 1)]
  it "selects the top items, skipping unknown ones" $ do
    let ns = Map.fromList [(Nothing, 100), (Just "a", 1), (Just "b", 3), (Just "c", 2)]
               :: Map (Maybe Text) Integer
    topN 2 ns `shouldBe` (["b", "c"], ["a"])
  it "has the camera info default" $
    ciName (def :: CameraInfo) `shouldBe` mkSym "unknown"

-- | Texts that a shell treats specially (quotes, escapes, expansions,
-- globs, separators, redirections, white space), the empty one, and
-- other characters.
shellCases :: [Text]
shellCases =
  [ "", "a", "a b", "a  b", " a ", "'", "''", "it's", "'a'", "\\", "\\'"
  , "\"a\"", "$HOME", "$(touch made)", "`touch made`", "${a:-b}", "*", "?"
  , "[a]", "~", "a;touch made", "a&", "a|b", "> made", "< in", "# no"
  , "!a", "a\tb", "a\nb", "\n", "-n", "%s", "\233t\233", "\26085\26412"
  , "\128512"
  ]

-- | Texts for 'hereDocCommand': the 'shellCases', and texts with lines
-- that are (or almost are) end markers.
hereDocCases :: [Text]
hereDocCases =
  shellCases ++
  [ "EOF", "EOF\n", "a\nEOF\nb\n", "EOF\nEOF1\nEOF2", "'EOF'\n", "EOF \n EOF"
  , "kind: birthday\nname: \"Ann's $HOME\"\npeople:\n- Ann\n", "\n\n", "a\r\nEOF\r\n"
  ]

-- | What to end the names of the files of 'hereDocCases' with: nothing,
-- or what a shell treats specially.
hereDocNames :: [Text]
hereDocNames = ["", " it's", " a\nb", " $HOME", " a  b", " `touch made`", " -n", " \233t\233"]

-- | The text a file gets from 'hereDocCommand': ending with a newline,
-- unless empty.
withNewline :: Text -> Text
withNewline t
  | null t || "\n" `isSuffixOf` t = t
  | otherwise = t <> "\n"

-- | Reads a command writing a file as 'hereDocCommand' writes it, as a
-- POSIX shell does: the path (see 'unquoteWord') and the text, the lines
-- up to the first that is the end marker; Nothing for anything else
-- (another redirection, an unquoted marker, text after the marker).
readHereDoc :: Text -> Maybe (String, Text)
readHereDoc command = do
  afterCat <- stripPrefix "cat >| " (unpack command)
  (path, redirect) <- splitWord afterCat
  afterRedirect <- stripPrefix " <<'" redirect
  let (marker, afterMarker) = span isAlphaNum afterRedirect
  body <- stripPrefix "'\n" afterMarker
  guard (not (null marker))
  let (textLines, rest) = break (== pack marker) (Text.splitOn "\n" (pack body))
  -- The marker's line, ended by a newline, and nothing after it.
  guard (rest == [pack marker, ""])
  pure (path, Text.concat (map (<> "\n") textLines))

-- | Splits a string after the word it starts with, as 'unquoteWord'
-- reads it, giving the word unquoted and the rest.
splitWord :: String -> Maybe (String, String)
splitWord ('\'' : rest) = case break (== '\'') rest of
  (inside, '\'' : rest') -> first (inside ++) <$> splitMore rest'
  _                      -> Nothing
splitWord ('\\' : '\'' : rest) = first ('\'' :) <$> splitMore rest
splitWord _ = Nothing

-- | 'splitWord' after a part of the word: more of it, if it goes on.
splitMore :: String -> Maybe (String, String)
splitMore rest@(c : _) | c == '\'' || c == '\\' = splitWord rest
splitMore rest = Just ("", rest)

-- | Text whose lines are often end markers (see 'hereDocCommand'), or
-- almost.
markerText :: Gen Text
markerText = intercalate "\n" <$> listOf (elements
  (["EOF", "EOF10", "'EOF'", "EOF ", " EOF", "eof", "", "a"] ++
   [ "EOF" <> tshow i | i <- [1 .. 9 :: Int] ]))

-- | Reads a word made of single-quoted parts and backslash-escaped
-- single quotes, as a POSIX shell does; Nothing for anything else (which
-- 'shellQuote' never writes).
unquoteWord :: String -> Maybe String
unquoteWord [] = Just []
unquoteWord ('\'' : rest) = case break (== '\'') rest of
  (inside, '\'' : rest') -> (inside ++) <$> unquoteWord rest'
  _                      -> Nothing
unquoteWord ('\\' : '\'' : rest) = ('\'' :) <$> unquoteWord rest
unquoteWord _ = Nothing

-- | Text with what a shell treats specially (quotes, escapes, expansions,
-- separators, spaces), and any other character but NUL (which no path, and
-- no argument, can have).
shellText :: Gen Text
shellText = pack <$> listOf (frequency
  [ (3, elements "'\"\\$`!*?[]{}()<>|&;#~= \t\n")
  , (1, arbitrary `suchThat` (/= '\0'))
  ])
