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

{-# LANGUAGE NoImplicitPrelude  #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings  #-}

module Handler.ImageSpec (spec) where

import           TestImport

import           Data.Default    (def)
import qualified Data.Set        as Set
import           Exif            (Exif (..), LensInfo (..), unknownLens)
import           Handler.Image   (getImageMetadataR, getImageR,
                                  getImageRecordR)
import           Repository      (File (..), Image (..), PicDir (pdImages),
                                  mkImage)
import           Repository.Equipment (fillEquipment)
import           System.FilePath (takeDirectory)
import           Utils.Timestamp (Timestamp (..))

spec :: Spec
spec = parallel $ withApp $ do
  it "loads an image page and checks it looks right" $ do
    login
    checkNotFound $ ImageR "foo" "bar"
    checkNotFound $ ImageMetadataR "foo" "bar"
    checkNotFound $ ImageRecordR "foo" "bar"
  it "shows the files' times in the system's zone" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    -- The tests run in Central European time (see Main): noon UTC on
    -- 1 July 2024, in summer time, changed on 15 January, in winter
    -- time; a sidecar modified on 20 January.
    let img = exifImage config "trip" "h1" $ \e -> e { exifCreateDate = Just (exifDate 2024 6 30) }
        july = Timestamp 1_719_835_200_000_000_000
        january = Timestamp 1_705_320_000_000_000_000
        laterJanuary = Timestamp 1_705_752_000_000_000_000
        raw = (\f -> f { fileMTime = july, fileCTime = january }) <$> imgRawPath img
        sidecar = (\f -> f { fileName = "h1.xmp", fileMTime = laterJanuary }) <$> imgRawPath img
    injectImages [img { imgRawPath = raw, imgSidecarPath = sidecar }]
    login
    get $ ImageRecordR "trip" "h1"
    statusIs 200
    htmlAnyContain ".record td" "2024-07-01 14:00:00.0000 CEST"
    htmlAnyContain ".record td" "2024-01-15 13:00:00.0000 CET"
    -- The overview names the zones once, and shows whole seconds.
    get $ ImageR "trip" "h1"
    statusIs 200
    htmlAnyContain ".image-files th" "Modified (CEST/CET)"
    bodyContains "title=\"2024-07-01 14:00:00.0000 CEST\">2024-07-01 14:00:00</time>"
    bodyContains "title=\"2024-01-20 13:00:00.0000 CET\">2024-01-20 13:00:00</time>"
    -- The capture time keeps its own zone, in the summary line and in
    -- the main fields.
    htmlCount ".summary time" 1
    htmlCount ".key-fields time" 1
    bodyContains "title=\"2024-06-30 00:00:00.0000 UTC\">2024-06-30 00:00:00 UTC</time>"
  it "shows the files' names, and their full paths in the record to logged in users" $ do
    dir <- addScannedFolder "2020-01-01-trip" ["a.jpg"]
    login
    get $ ImageR "2020-01-01-trip" "a"
    statusIs 200
    htmlAnyContain ".image-files td" "a.jpg"
    bodyNotContains $ quotedPathHtml (dir </> "a.jpg")
    get $ ImageRecordR "2020-01-01-trip" "a"
    statusIs 200
    bodyContains $ quotedPathHtml (dir </> "a.jpg")
    -- The file's name in its folder.
    htmlAnyContain ".card-header" "a.jpg"
    htmlAnyContain ".record th" "Soft master"
  it "shows paths quoted for a shell, with their spaces as they are" $ do
    dir <- addScannedFolder "2020-01-02 it's  odd" ["a.jpg"]
    login
    get $ ImageRecordR "2020-01-02 it's  odd" "a"
    statusIs 200
    -- The parent of the folder's directory has no quote in it.
    bodyContains $ "<span class=\"shell-quoted\">&#39;" <> takeDirectory dir
      </> "2020-01-02 it&#39;\\&#39;&#39;s  odd/a.jpg&#39;</span>"
    get $ FolderDetailsR "2020-01-02 it's  odd"
    statusIs 200
    bodyContains $ quotedPathHtml dir
  it "shows the exif warnings to logged in users" $ do
    injectProblemImage
    login
    forM_ [ImageR "test" "a", ImageMetadataR "test" "a", ImageRecordR "test" "a"] $ \route -> do
      get route
      statusIs 200
      bodyContains problemWarning
  it "doesn't show the exif warnings to anonymous users" $ do
    injectProblemImage
    forM_ [ getImageR "test" "a", getImageMetadataR "test" "a"
          , getImageRecordR "test" "a" ] $ \handler -> do
      page <- anonymousPage [] handler
      liftIO $ do
        page `shouldNotSatisfy` (problemWarning `isInfixOf`)
        page `shouldNotSatisfy` ("Warnings" `isInfixOf`)
        page `shouldSatisfy` ("Orientation" `isInfixOf`)
  it "links a composite image and its components both ways" $ do
    _ <- addScannedFolder "2020-01-02-pano" ["d_01.jpg", "d_02.jpg", "d_01-03.jpg"]
    login
    get $ ImageR "2020-01-02-pano" "d_01-03"
    statusIs 200
    htmlAnyContain "#composite-of" "d_01 to d_03 (3 names)"
    htmlCount "#components a" 2
    htmlAnyContain "#components a" "images/d_01"
    htmlAnyContain "#components a" "images/d_02"
    -- d_03 doesn't exist: only in the range.
    htmlNoneContain "#components" "d_03"
    htmlCount "#component-of" 0
    get $ ImageR "2020-01-02-pano" "d_02"
    statusIs 200
    htmlCount "#component-of a" 1
    htmlAnyContain "#component-of a" "images/d_01-03"
    htmlCount "#composite-of" 0
    htmlCount "#components" 0
  it "shows a composite image without components" $ do
    _ <- addScannedFolder "2020-01-03-stack" ["s_01-15.jpg"]
    login
    get $ ImageR "2020-01-03-stack" "s_01-15"
    statusIs 200
    htmlAnyContain "#composite-of" "s_01 to s_15 (15 names)"
    htmlCount "#components a" 0
    htmlAnyContain "#components" "none"
  it "lists only the first components of a composite image" $ do
    let components = ["s_" <> pad (n :: Int) <> ".jpg" | n <- [1..15]]
        pad n = (if n < 10 then "0" else "") <> show n
    _ <- addScannedFolder "2020-01-05-stack" ("s_01-15.jpg" : components)
    login
    get $ ImageR "2020-01-05-stack" "s_01-15"
    statusIs 200
    htmlCount "#components a" 10
    htmlAnyContain "#components a" "images/s_10"
    htmlNoneContain "#components a" "s_11"
    htmlAnyContain "#components" "and 5 more"
  it "lists only the first composite images covering a component" $ do
    let composites = ["a_01-" <> show (n :: Int) <> ".jpg" | n <- [10..20]]
    _ <- addScannedFolder "2020-01-04-many" ("a_01.jpg" : composites)
    login
    get $ ImageR "2020-01-04-many" "a_01"
    statusIs 200
    htmlCount "#component-of a" 10
    htmlAnyContain "#component-of" "and 1 more"
  describe "an image page reached with a search" $ do
    it "keeps the search on its links, also for an image that the search doesn't find" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages
        [ exifImage config "trip" "h1" $ \e ->
            e { exifPeople = Set.singleton (mkSym "Rudolf") }
        , exifImage config "trip" "h2" id
        ]
      login
      checkRouteIsWithParams (ImageR "trip" "h1") [("q", "person=Rudolf")] 200
      -- The preview, the button and the key.
      htmlCount "a[href$=/view/trip/h1?q=person%3DRudolf]" 3
      htmlCount "a[href*=/view/trip/h1]" 3
      -- So do the other views.
      htmlCount "a[href$=/image-metadata/h1?q=person%3DRudolf]" 1
      -- The tab, and the note under the files.
      htmlCount "a[href$=/image-record/h1?q=person%3DRudolf]" 2
      checkRouteIsWithParams (ViewR "trip" "h1") [("q", "person=Rudolf")] 200
      checkRouteIsWithParams (ImageR "trip" "h2") [("q", "person=Rudolf")] 200
      -- The links keep the search: those to the viewer, the button to
      -- the previous picture (which the search finds), the link to the
      -- folder, and those to the other views.
      htmlCount "a[href$=/view/trip/h2?q=person%3DRudolf]" 3
      htmlCount "a[href*=/view/trip/h2]" 3
      htmlCount ".page-head .btn-group a[href$=/folder/trip/images/h1?q=person%3DRudolf]" 1
      htmlCount ".summary a[href$=/folder/trip?q=person%3DRudolf]" 1
      htmlCount "a[href$=/image-metadata/h2?q=person%3DRudolf]" 1
      htmlCount "a[href$=/image-record/h2?q=person%3DRudolf]" 2
      -- The viewer shows it too.
      checkRouteIsWithParams (ViewR "trip" "h2") [("q", "person=Rudolf")] 200
      -- The link has the search as it was read, not as the address
      -- had it: here, for Rudolf and for Rudolf again.
      checkRouteIsWithParams (ImageR "trip" "h1")
        [("q", "Person=Rudolf AND (person=Rudolf)")] 200
      htmlCount "a[href$=/view/trip/h1?q=person%3DRudolf]" 3
    it "keeps the search for a hidden component of a composite image" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      let dir = compositeFolder config
                  [[("d_01.nef", 10), ("d_02.nef", 10)]]
                  [[("d_01-02.jpg", 50)]]
      injectImages (toList (pdImages dir))
      login
      checkRouteIsWithParams (ImageR "f" "d_01") [("q", "folder=f")] 200
      htmlCount "a[href$=/view/f/d_01?q=folder%3Df]" 3
      checkRouteIsWithParams (ViewR "f" "d_01") [("q", "folder=f")] 200
    describe "the previous and next buttons" $ do
      -- Ann is in all the pictures but "a2" and "b0". The pictures of
      -- "a" were taken in the reverse order of their names. Those of
      -- "b" have no date, so that folder comes before "a" by day, as
      -- the folders' views and the viewer go, but after it by name.
      let addImages = do
            config <- ctxConfig . appContext <$> getTestYesod
            let ann e = e { exifPeople = Set.singleton (mkSym "Ann") }
                onDay day e = e { exifCreateDate = Just (exifDate 2024 7 day) }
            injectImages
              [ exifImage config "a" "a1" (ann . onDay 3)
              , exifImage config "a" "a2" (onDay 2)
              , exifImage config "a" "a3" (ann . onDay 1)
              , exifImage config "b" "b0" id
              , exifImage config "b" "b1" ann ]
          leadTo = prevNextLeadTo ".page-head .btn-group"
      it "step through the pictures of the folder by time, without a search" $ do
        addImages
        login
        checkRoute $ ImageR "a" "a2"
        leadTo (Just "/folder/a/images/a3") (Just "/folder/a/images/a1")
        checkRoute $ ImageR "a" "a3"
        leadTo Nothing (Just "/folder/a/images/a2")
        -- Not on into the next folder.
        checkRoute $ ImageR "a" "a1"
        leadTo (Just "/folder/a/images/a2") Nothing
      it "step through the pictures that the search finds, keeping it" $ do
        addImages
        login
        let withAnn route = checkRouteIsWithParams route [("q", "person=Ann")] 200
        -- On into the next folder, by day, as the viewer goes.
        withAnn (ImageR "b" "b1")
        leadTo Nothing (Just "/folder/a/images/a3?q=person%3DAnn")
        withAnn (ImageR "a" "a3")
        leadTo (Just "/folder/b/images/b1?q=person%3DAnn")
               (Just "/folder/a/images/a1?q=person%3DAnn")
        withAnn (ImageR "a" "a1")
        leadTo (Just "/folder/a/images/a3?q=person%3DAnn") Nothing
        -- From a picture that the search doesn't find, to its
        -- neighbours.
        withAnn (ImageR "a" "a2")
        leadTo (Just "/folder/a/images/a3?q=person%3DAnn")
               (Just "/folder/a/images/a1?q=person%3DAnn")
        -- Also from the first picture of its folder, which has none
        -- before it there.
        withAnn (ImageR "b" "b0")
        leadTo Nothing (Just "/folder/b/images/b1?q=person%3DAnn")
        -- The search for everything is a search too: on into the
        -- folder before.
        checkRouteIsWithParams (ImageR "a" "a3") [("q", "")] 200
        leadTo (Just "/folder/b/images/b1?q")
               (Just "/folder/a/images/a2?q")
        -- A search that finds no pictures at all, such as one for
        -- folders, steps as the search for everything does, which the
        -- page's links then have, as the viewer's do.
        forM_ ["kind:vacation", "person=Bob"] $ \search -> do
          checkRouteIsWithParams (ImageR "a" "a3") [("q", search)] 200
          leadTo (Just "/folder/b/images/b1?q")
                 (Just "/folder/a/images/a2?q")
          htmlCount "a[href$=/view/a/a3?q]" 3
          htmlCount ".summary a[href$=/folder/a?q]" 1
          htmlCount ".toolbar .nav-link[href$=/folder/a/image-metadata/a3?q]" 1
      it "step the same way in the other views, which the tabs lead to with the search" $ do
        addImages
        login
        -- Also for a picture that the search doesn't find.
        checkRouteIsWithParams (ImageR "a" "a2") [("q", "person=Ann")] 200
        htmlCount ".toolbar .nav-link[href$=/folder/a/image-metadata/a2?q=person%3DAnn]" 1
        htmlCount ".toolbar .nav-link[href$=/folder/a/image-record/a2?q=person%3DAnn]" 1
        checkRouteIsWithParams (ImageMetadataR "a" "a2") [("q", "person=Ann")] 200
        htmlCount ".toolbar .nav-link[href$=/folder/a/images/a2?q=person%3DAnn]" 1
        leadTo (Just "/folder/a/image-metadata/a3?q=person%3DAnn")
               (Just "/folder/a/image-metadata/a1?q=person%3DAnn")
        -- Without a search, the other views stay in the folder too.
        checkRoute $ ImageRecordR "a" "a1"
        leadTo (Just "/folder/a/image-record/a2") Nothing
      it "step past the hidden components of a composite image within a search, and through them without one" $ do
        config <- ctxConfig . appContext <$> getTestYesod
        let dir = compositeFolder config
                    [[("d_01.nef", 10), ("d_02.nef", 10)]]
                    [[("d_01-02.jpg", 50)]]
        injectImages (toList (pdImages dir))
        login
        checkRoute $ ImageR "f" "d_01-02"
        leadTo (Just "/folder/f/images/d_01") (Just "/folder/f/images/d_02")
        -- The search for everything shows only the composite image.
        checkRouteIsWithParams (ImageR "f" "d_01-02") [("q", "")] 200
        leadTo Nothing Nothing
        -- From a hidden component, to the shown pictures around it.
        checkRouteIsWithParams (ImageR "f" "d_01") [("q", "")] 200
        leadTo Nothing (Just "/folder/f/images/d_01-02?q")
        checkRouteIsWithParams (ImageR "f" "d_02") [("q", "")] 200
        leadTo (Just "/folder/f/images/d_01-02?q") Nothing
    it "refuses a search that is not valid, and problems for anonymous users" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [exifImage config "trip" "h1" id]
      login
      checkRouteIsWithParams (ImageR "trip" "h1") [("q", "no-such-field:x")] 400
      r <- runAnonymousHandler [("q", "problem=bad")] (getImageR "trip" "h1")
      liftIO $ void r `shouldSatisfy` isPermissionDenied "problem"
  describe "the views of an image" $ do
    it "mark their own tab" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [exifImage config "trip" "h1" id]
      login
      forM_ [ (ImageR "trip" "h1", "Overview")
            , (ImageMetadataR "trip" "h1", "Metadata by file")
            , (ImageRecordR "trip" "h1", "Record") ] $ \(route, tab) -> do
        get route
        statusIs 200
        htmlCount ".toolbar .nav-link.active" 1
        htmlAnyContain ".toolbar .nav-link.active" tab
    it "link the place and the people of a picture to their searches" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages
        [ exifImage config "trip" "h1" $ \e ->
            e { exifCity = Just (mkSym "Strelsau")
              , exifCountry = Just (mkSym "Ruritania")
              , exifPeople = Set.singleton (mkSym "Rudolf") } ]
      login
      get $ ImageR "trip" "h1"
      statusIs 200
      -- Under the name of the picture, and in the row of the place.
      htmlCount ".summary a[href$=/search?q=city%3DStrelsau]" 1
      htmlCount ".summary a[href$=/search?q=country%3DRuritania]" 1
      htmlCount "a[href$=/search?q=city%3DStrelsau]" 2
      htmlCount "a[href$=/search?q=country%3DRuritania]" 2
      htmlCount "a[href$=/search?q=person%3DRudolf]" 1
    it "name the files the overview's fields come from, if there are several" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages (toList (pdImages (mixedExifFolder config)))
      injectImages [exifImage config "trip" "h1" $ \e -> e { exifCity = Just (mkSym "C") }]
      login
      get $ ImageR "f" "a"
      statusIs 200
      htmlAnyContain ".source-tag" "Sidecar"
      htmlAnyContain ".source-tag[title=a.nef]" "Raw"
      get $ ImageR "trip" "h1"
      statusIs 200
      htmlCount ".source-tag" 0
    it "compare the metadata between the files, marking the values taken" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages (toList (pdImages (mixedExifFolder config)))
      login
      get $ ImageMetadataR "f" "a"
      statusIs 200
      -- A column per file, after the field and the image's value.
      htmlCount ".exif-compare thead th" 6
      htmlAnyContain ".compare-group" "Differ between files"
      htmlAnyContain "td.taken" "C1"
      htmlNoneContain "td.taken" "C2"
      htmlAnyContain "td.source-value" "C2"
      -- Both processed files' keywords are taken.
      htmlAnyContain "td.taken" "K1"
      htmlAnyContain "td.taken" "K2"
      htmlAnyContain ".in-no-file" "In no file: "
      htmlAnyContain ".in-no-file" "caption"
      -- The files all have the default orientation.
      htmlAnyContain "td.same" "same in all files"
      -- Only a component's values are left aside.
      htmlCount "td.aside" 0
    it "show a single file's values, not that they are the same" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [exifImage config "trip" "h1" id]
      login
      get $ ImageMetadataR "trip" "h1"
      statusIs 200
      htmlCount "td.same" 0
      htmlAnyContain "td.taken" "normal"
      htmlAnyContain ".compare-group" "In the file"
      htmlNoneContain ".compare-group" "Same in all files"
    it "compare a composite image with what its components give" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages (toList (pdImages (mixedExifFolder config)))
      login
      get $ ImageMetadataR "f" "d_01-02"
      statusIs 200
      htmlAnyContain ".exif-compare thead th" "Components"
      htmlAnyContain ".exif-compare thead .source-name" "d_01 to d_02"
      htmlAnyContain "td.taken" "Cam"
      -- What the composite doesn't take of them is set aside (here,
      -- a value they don't give).
      htmlAnyContain "td.aside" "—"
      htmlNoneContain "td.aside" "Cam"
      -- It has one file: its components' column doesn't make the
      -- file's values "the same in all files".
      htmlAnyContain ".compare-group" "In the file"
      htmlNoneContain ".compare-group" "Same in all files"
    it "say which of a movie's fields come from other pictures" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      let lens = unknownLens { liName = mkSym "Lens A", liSpec = mkSym zoomSpec }
      injectImages . toList . pdImages $
        scannedFolder config "f" [("a.nef", pictureExif "Model X" "1" lens), ("m.mov", movieExif)]
      changeFolders fillEquipment
      login
      get $ ImageR "f" "m"
      statusIs 200
      htmlAnyContain ".key-fields a" "Model X (#1)"
      htmlAnyContain ".key-fields a" "Lens A"
      -- On the camera and on the lens.
      htmlCount ".source-tag" 2
      htmlAllContain ".source-tag" "Inferred"
      get $ ImageMetadataR "f" "m"
      statusIs 200
      htmlAnyContain ".compare-group" "Inferred from other pictures (3)"
      htmlCount ".filled-in-note" 1
      htmlNoneContain ".in-no-file" "camera serial"
      -- A picture names its own.
      get $ ImageR "f" "a"
      statusIs 200
      htmlCount ".source-tag" 0
      get $ ImageMetadataR "f" "a"
      statusIs 200
      htmlCount ".filled-in-note" 0
    it "count each file's tags on the fields it gave" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages (toList (pdImages (mixedExifFolder config)))
      login
      get $ ImageR "f" "a"
      statusIs 200
      -- People.
      htmlCount ".source-tag[title=a.xmp]" 1
      -- Keywords.
      htmlCount ".source-tag[title=a.jpg]" 1
      htmlCount ".source-tag[title=a.jpeg]" 1
      -- Capture time, location, camera and orientation.
      htmlCount ".source-tag[title=a.nef]" 4
      get $ ImageR "f" "d_01-02"
      statusIs 200
      htmlAnyContain ".source-tag" "Components"
      -- The tag names the components when pointed at.
      bodyContains "title=\"d_01 to d_02\""
    it "list all the image's files, the untracked ones too" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      let img = exifImage config "trip" "h1" id
          -- A copy of its raw file, by another name.
          untracked = [ f { fileName = "h1.txt" } | f <- maybeToList (imgRawPath img) ]
      injectImages [img { imgUntracked = untracked }]
      injectImages (toList (pdImages (mixedExifFolder config)))
      login
      get $ ImageR "trip" "h1"
      statusIs 200
      htmlAnyContain ".image-files td" "h1.txt"
      htmlAnyContain ".image-files td" "Untracked"
      get $ ImageRecordR "trip" "h1"
      statusIs 200
      htmlAnyContain ".card-header" "h1.txt"
      get $ ImageR "f" "a"
      htmlCount ".image-files tbody tr" 4
      get $ ImageRecordR "f" "a"
      -- The image's, then each file's.
      htmlCount ".card-header" 5
    it "lead to the neighbouring images in the same view" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages (toList (pdImages (mixedExifFolder config)))
      login
      forM_ [ (ImageMetadataR "f" "a", "/image-metadata/")
            , (ImageRecordR "f" "a", "/image-record/")
            , (ImageR "f" "a", "/images/") ] $ \(route, path) -> do
        get route
        statusIs 200
        htmlCount (".page-head a[href*=" <> path <> "]") 2
        htmlCount ".page-head a" 2
    it "give a composite image's range and a component's composites in the record" $ do
      _ <- addScannedFolder "2020-01-06-pano" ["d_01.jpg", "d_02.jpg", "d_01-03.jpg"]
      login
      get $ ImageRecordR "2020-01-06-pano" "d_01-03"
      statusIs 200
      -- Only the range names d_03.
      htmlAnyContain ".record td" "d_03"
      get $ ImageRecordR "2020-01-06-pano" "d_02"
      statusIs 200
      htmlAnyContain ".record td" "d_01-03"
    it "show anonymous users the files' paths relative to the library" $ do
      dir <- addScannedFolder "2020-01-07-trip" ["a.jpg"]
      page <- anonymousPage [] (getImageRecordR "2020-01-07-trip" "a")
      liftIO $ do
        page `shouldNotSatisfy` (pack dir `isInfixOf`)
        page `shouldSatisfy` ("shell-quoted" `isInfixOf`)
    it "group only the fields some file has" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages (toList (pdImages (mixedExifFolder config)))
      login
      get $ ImageMetadataR "f" "a"
      statusIs 200
      htmlCount ".compare-group" 4
      htmlNoneContain ".in-no-file" "city"
      htmlCount ".composite-note" 0
      get $ ImageMetadataR "f" "d_01-02"
      htmlCount ".composite-note" 1
    it "give a lens's specification if it has no name" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      let specOnly = unknownLens { liSpec = mkSym "24-70mm f/2.8" }
      injectImages [exifImage config "trip" "h1" $ \e -> e { exifLens = specOnly }]
      login
      get $ ImageR "trip" "h1"
      statusIs 200
      htmlAnyContain ".key-fields td" "24-70mm f/2.8"
      -- Not a link to the lens "unknown".
      htmlCount ".key-fields a[href*=/stats/lens/]" 0
    it "name only the file of the lens's name, not of its specification" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      let named = unknownLens { liName = mkSym "Lens A" }
          raw = exifImage config "trip" "h1" $ \e -> e { exifLens = named }
          withSpec = def { exifLens = unknownLens { liSpec = mkSym "35mm F1.8" } }
          jpegs = [ f { fileName = "h1.jpg", fileExif = withSpec } | f <- maybeToList (imgRawPath raw) ]
      injectImages [ mkImage config (imgName raw) (imgParent raw) (imgRawPath raw) Nothing
                       jpegs Nothing [] [] Nothing (imgType raw) (imgFlags raw) ]
      login
      get $ ImageR "trip" "h1"
      statusIs 200
      htmlAnyContain ".key-fields a[href*=/stats/lens/]" "Lens A"
      htmlAnyContain ".source-tag[title=h1.nef]" "Raw"
      htmlCount ".source-tag[title=h1.jpg]" 0
    it "show a camera's make without its name" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [exifImage config "trip" "h1" $ \e -> e { exifMake = Just (mkSym "MakeOnly") }]
      login
      get $ ImageR "trip" "h1"
      statusIs 200
      htmlAnyContain ".key-fields td" "MakeOnly"
