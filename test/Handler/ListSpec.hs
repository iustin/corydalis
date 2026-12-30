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

module Handler.ListSpec (spec) where

import qualified Data.ByteString      as BS
import           Data.Default         (def)
import qualified Data.Set             as Set
import           System.Directory     (createDirectoryIfMissing)

import           Exif                 (Exif (..))
import           TestImport
import qualified Types

import           Handler.FolderGroups (foldMinFolders)
import           Handler.List         (getListItemsR)
import           Handler.Widgets      (CoverBox (..), coverSizes,
                                       defaultAspect, previewSrcSize,
                                       previewWidths)
import           Indexer
import           SearchLanguage       (writeSearch)
import           Repository
import           Repository.Scan      (launchScanFileSystem, waitForScan)
import           Utils.Timestamp      (Timestamp (..))

-- | A picture taken on the given day.
dated :: Config -> Text -> Text -> Integer -> Int -> Int -> Image
dated config folder name y m d =
  exifImage config folder name $ \e -> e { exifCreateDate = Just (exifDate y m d) }

-- | A dated picture (see 'dated') of 3.2:1, a panorama.
datedWide :: Config -> Text -> Text -> Integer -> Int -> Int -> Image
datedWide config folder name y m d =
  exifImage config folder name $ \e ->
    e { exifCreateDate = Just (exifDate y m d), exifWidth = Just 3200, exifHeight = Just 1000 }

spec :: Spec
spec = parallel $ withApp $ do
  describe "loads the list pages and checks it looks right" $
    forM_ [minBound..maxBound] $ \symbol ->
      it ("validates symbol " ++ show symbol) $ do
        login
        checkRoute $ ListItemsR symbol
        htmlAllContain "h1" "Listing"
  it "lists the kinds of the declared events, and no row for the other folders" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    injectImages
      [ exifImage config name "1" id | name <- ["Cake", "Plain"] ]
    changeFolder "Cake" $ \dir -> dir { pdEvent = declaredEvent BirthdayEvent }
    login
    checkRoute $ ListItemsR TEventKind
    htmlCount "#itemlist tbody tr" 1
    htmlCount "#itemlist tbody tr a[href$=?q=kind%3Abirthday]" 1
  it "lists the names of the declared events, and the folders without one" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    injectImages
      [ exifImage config name "1" id | name <- ["Cake", "Party", "Plain"] ]
    changeFolder "Cake" $ \dir -> dir { pdEvent = declaredEvent minBound }
    changeFolder "Party" $ \dir -> dir { pdEvent = named "A party" (declaredEvent minBound) }
    login
    checkRoute $ ListItemsR TEvent
    htmlCount "#itemlist tbody tr" 3
    -- The row of the folders without an event is not one of them.
    bodyContains "There are 2 events."
    htmlCount "#itemlist tbody tr a[href$=?q=event%3D%22An%20outing%22]" 1
    htmlCount "#itemlist tbody tr a[href$=?q=no%3Aevent]" 1
    htmlAnyContain "#itemlist tbody tr i" "declares no event"
  it "keeps number values in their order, which their text doesn't tell" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    injectImages $
      exifImage config "speeds" "none" id :
      [ exifImage config "speeds" name $ \e -> e { exifSSpeedVal = Just speed }
      | (name, speed) <- [("slow", 1/64), ("fast", 1/640), ("fastest", 1/6400)] ]
    login
    checkRoute $ ListItemsR TShutterSpeed
    -- Sorted by their text (the searches of their groups, such as
    -- "1/8000s..1/5000s"), the speeds would come out of order; the
    -- rows tell their place in the list, but the row of the pictures
    -- without one (the first) doesn't.
    htmlCount "#itemlist tbody tr" 4
    htmlCount "#itemlist td[data-sort]" 3
    forM_ (zip [1 :: Int ..] ["1/8000s", "1/1000s", "1/60s"]) $ \(pos, speed) ->
      htmlAllContain ("#itemlist td[data-sort=" ++ tshow pos ++ "]") speed
  it "lists the apertures by their classic markings, each with its search and note" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    injectImages
      [ exifImage config "lenses" name $ \e -> e { exifAperture = Just n }
      | (name, n) <- [ ("a", 2), ("b", 2.2), ("c", 2.5), ("d", 1.2), ("e", 0.95)
                     , ("f", 4) ] ]
    login
    checkRoute $ ListItemsR TFStop
    -- Each row searches for its apertures: from its marking to the
    -- next, or the open range below f/1.
    htmlCount "#itemlist tbody tr" 4
    forM_ (zip3 [0 :: Int ..] ["under f/1", "f/1.2", "f/2", "f/4"]
                ["%3C%3D0.95", "%3A1.2", "%3A2..2.5", "%3A4"]) $ \(pos, name, search) -> do
      htmlAllContain ("#itemlist td[data-sort=" ++ tshow pos ++ "]") name
      htmlCount ("#itemlist td[data-sort=" ++ tshow pos ++ "] a[href$=?q=f-stop" ++ search ++ "]") 2
    -- The rows' notes, muted after their names; f/4 has none.
    forM_ (zip [0 :: Int ..] [ "very shallow depth of field (larger sensors)"
                             , "very shallow depth of field (larger sensors)"
                             , "shallow depth of field (larger sensors)" ]) $ \(pos, note) ->
      htmlAllContain ("#itemlist td[data-sort=" ++ tshow pos ++ "] span.text-muted") note
    htmlNoneContain "#itemlist td[data-sort=2]" "very"
    htmlCount "#itemlist td[data-sort=3] span.text-muted" 0
  it "lists the megapixel counts by their groups, each with its search" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    injectImages
      [ exifImage config "sizes" name $ \e -> e { exifMegapixels = Just n }
      | (name, n) <- [("a", 0.3), ("b", 24.2), ("c", 27.96), ("d", 100)] ]
    login
    checkRoute $ ListItemsR TMegapixels
    -- Each row searches for its counts, in tenths: 27.96 MP counts as
    -- 28.0, in the next group.
    htmlCount "#itemlist tbody tr" 4
    forM_ (zip3 [0 :: Int ..] ["under 1 MP", "23 to 28 MP", "28 to 34 MP", "80 MP and more"]
                ["%3C%3D0.9", "%3A23.0..27.9", "%3A28.0..33.9", "%3E%3D80.0"]) $ \(pos, name, search) -> do
      htmlAllContain ("#itemlist td[data-sort=" ++ tshow pos ++ "]") name
      htmlCount ("#itemlist td[data-sort=" ++ tshow pos ++ "] a[href$=?q=megapixels" ++ search ++ "]") 2
  it "lists the focal lengths by their classes of lenses, each with its search" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    injectImages
      [ exifImage config "lenses" name $ \e -> e { exifFL35mm = Just n }
      | (name, n) <- [("a", 12), ("b", 23.6), ("c", 34), ("d", 49.5), ("e", 600)] ]
    login
    checkRoute $ ListItemsR TFocalLength
    -- Each row searches for its lengths, in whole millimetres: 23.6 mm
    -- counts as 24 mm and 49.5 mm as 50 mm, in the next class.
    htmlCount "#itemlist tbody tr" 4
    forM_ (zip3 [0 :: Int ..] ["under 14mm", "24 to 35mm", "50 to 85mm", "500mm and longer"]
                ["%3C%3D13mm", "%3A24mm..34mm", "%3A50mm..84mm", "%3E%3D500mm"]) $ \(pos, name, search) -> do
      htmlAllContain ("#itemlist td[data-sort=" ++ tshow pos ++ "]") name
      htmlCount ("#itemlist td[data-sort=" ++ tshow pos ++ "] a[href$=?q=focal-length" ++ search ++ "]") 2
  it "keeps months, and other values with an order, in their order" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    injectImages
      [ dated config "months" name 2020 month 1
      | (name, month) <- [("apr", 4), ("feb", 2), ("mar", 3)] ]
    login
    checkRoute $ ListItemsR TMonth
    -- By their names, April would come first.
    htmlCount "#itemlist td[data-sort]" 3
    forM_ (zip [0 :: Int ..] ["February", "March", "April"]) $ \(pos, month) ->
      htmlAllContain ("#itemlist td[data-sort=" ++ tshow pos ++ "]") month
  it "lists the dates by month, in their order, each with its search" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    injectImages
      [ dated config "dates" name year month monthDay
      | (name, year, month, monthDay) <-
          [("a", 2020, 4, 30), ("b", 2019, 12, 31), ("c", 2020, 4, 1)] ]
    login
    checkRoute $ ListItemsR TDate
    -- Two months for the three days; by their names, April would
    -- come first.
    htmlCount "#itemlist td[data-sort]" 2
    forM_ (zip [0 :: Int ..]
               [("December 2019", "2019-12"), ("April 2020", "2020-04")]) $
      \(pos, (month, search)) -> do
        let row = "#itemlist td[data-sort=" ++ tshow pos ++ "]"
        htmlAllContain row month
        htmlCount (row ++ " a[href$=?q=date%3A" ++ search ++ "]") 2
  it "lists the days of the year in their order, each with its search \
     \in every year" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    injectImages
      [ dated config "days" name year month monthDay
      | (name, year, month, monthDay) <-
          [("a", 2020, 4, 30), ("b", 2019, 2, 1), ("c", 2018, 4, 30)] ]
    login
    checkRoute $ ListItemsR TEveryYear
    -- Two days of the year for the three pictures; by their names,
    -- April would come first.
    htmlCount "#itemlist td[data-sort]" 2
    let rows = [("February 1", "february-1"), ("April 30", "april-30")]
    forM_ (zip [0 :: Int ..] rows) $
      \(pos, (name, search)) -> do
        let row = "#itemlist td[data-sort=" ++ tshow pos ++ "]"
        htmlAllContain row name
        htmlCount (row ++ " a[href$=?q=on%3A" ++ search ++ "]") 2
  it "lists the shapes that pictures have, each with its search" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    injectImages $
      -- A picture of an unknown size.
      exifImage config "shapes" "d" id :
      [ exifImage config "shapes" name $ \e ->
          e { exifWidth = Just width, exifHeight = Just height }
      | (name, width, height) <-
          [("a", 600, 400), ("b", 400, 600), ("c", 300, 200 :: Int)] ]
    login
    checkRoute $ ListItemsR TShape
    htmlCount "#itemlist a[href$=?q=shape%3Alandscape]" 2
    htmlCount "#itemlist a[href$=?q=shape%3Aportrait]" 2
    -- No picture is a square, so the list has no row for it.
    htmlCount "#itemlist a[href*=square]" 0
    -- The picture without a shape has a row, which leads to its search.
    htmlCount "#itemlist a[href$=?q=no%3Ashape]" 2
    htmlAnyContain "#itemlist td i" "of an unknown shape"
  it "lists the aspect ratios in their order, each with its search and note" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    injectImages $
      -- A picture of an unknown size.
      exifImage config "ratios" "e" id :
      [ exifImage config "ratios" name $ \e ->
          e { exifWidth = Just width, exifHeight = Just height }
      | (name, width, height) <-
          [ ("a", 600, 400), ("b", 400, 600), ("c", 900, 300)
          , ("d", 520, 500 :: Int) ] ]
    login
    checkRoute $ ListItemsR TAspect
    -- The first row is of the picture without an aspect ratio, and
    -- has no place in the order.
    htmlCount "#itemlist a[href$=?q=no%3Aaspect]" 2
    htmlCount "#itemlist td[data-sort] a[href$=?q=no%3Aaspect]" 0
    htmlAnyContain "#itemlist td i" "with an unknown aspect ratio"
    forM_ (zip [1 :: Int ..] ["1%3A1", "3%3A2", "ultra-wide"]) $ \(pos, search) ->
      htmlCount ("#itemlist td[data-sort=" ++ tshow pos ++ "] a[href$=?q=aspect%3A"
                 ++ search ++ "]") 2
    htmlAllContain "#itemlist td[data-sort=1] span.text-muted" "square or nearly"
    htmlAllContain "#itemlist td[data-sort=3] span.text-muted" "panorama"
    htmlAllContain "#itemlist td[data-sort=2] span.text-muted" "1.41 to 1.63"
  it "lists the roles in their order, each with its search and note" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    let dir = compositeFolder config
                [[("d_01.nef", 10), ("d_02.nef", 10), ("x.nef", 10)]]
                [[("d_01-02.jpg", 50)]]
    injectImages (toList (pdImages dir))
    login
    checkRoute $ ListItemsR TRole
    htmlCount "#itemlist tbody tr" 3
    forM_ (zip [0 :: Int ..] ["plain", "composite", "component"]) $ \(pos, role) -> do
      let row = "#itemlist td[data-sort=" ++ tshow pos ++ "]"
      htmlCount (row ++ " a[href$=?q=role%3A" ++ role ++ "]") 2
      htmlCount (row ++ " span.text-muted") 1
    htmlAllContain "#itemlist td[data-sort=0] span.text-muted" "a standard image"
    htmlAllContain "#itemlist td[data-sort=2] span.text-muted" "hidden"
  it "sorts names by the table's own order" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    injectImages
      [ exifImage config "places" name $ \e -> e { exifCountry = Just (mkSym name) }
      | name <- ["Ruritania", "Borduria"] ]
    login
    checkRoute $ ListItemsR TCountry
    htmlCount "#itemlist tbody tr" 2
    htmlCount "#itemlist td[data-sort]" 0
  it "refuses a search for the kind of the folders without an event" $ do
    login
    forM_ ["kind:noevent", "no:kind"] $ \typed ->
      checkRouteIsWithParams ListFoldersR [("q", typed)] 400
  it "refuses a search by a keyword that a kind had before" $ do
    login
    forM_ ["generic", "grand-vacation", "grand vacation"] $ \old ->
      checkRouteIsWithParams ListFoldersR [("q", "kind:\"" <> old <> "\"")] 400
  it "lists the kinds of events under their name" $ do
    login
    get ("/list/event-kinds" :: Text)
    statusIs 200
    htmlAllContain "h1" "Listing event kinds"
    forM_ ["/list/event-kind", "/list/kinds" :: Text] $ \former -> do
      get former
      statusIs 404
    checkRouteIsWithParams ListFoldersR [("q", "kind:birthday")] 200
    checkRouteIsWithParams ListFoldersR [("q", "event-kind:birthday")] 400
  it "has the page of the events under their plural" $ do
    login
    get ("/list/events" :: Text)
    statusIs 200
    htmlAllContain "h1" "Listing events"
    get ("/list/event" :: Text)
    statusIs 404
  it "loads empty folder list page" $ do
    login
    checkRoute ListFoldersR
    bodyContains "Nothing found"
  it "lists folders with their details" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    injectImages
      [ exifImage config "list-a" "1" $ \e ->
          e { exifCountry = Just (mkSym "Ruritania")
            , exifCity = Just (mkSym "Strelsau")
            , exifPeople = setFromList [mkSym "Rudolf"] }
      , exifImage config "list-a" "2" id
      , exifImage config "list-b" "1" id
      ]
    login
    checkRoute ListFoldersR
    bodyNotContains "Nothing found"
    bodyContains "list-a"
    bodyContains "list-b"
    bodyContains "Ruritania"
    bodyContains "Strelsau"
    bodyContains "Rudolf"
  describe "the covers view of the folders" $ do
    it "says so when no folder is found" $ do
      login
      checkRoute BrowseFoldersR
      bodyContains "Nothing found"
      htmlCount ".folder-tile" 0
    it "shows the folders by year and month, each with a cover" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages
        [ dated config "2024-03-02 Hike" "1" 2024 3 2
        , dated config "2024-03-02 Hike" "2" 2024 3 2
        , dated config "2024-03-09" "1" 2024 3 9
        , dated config "2023-12-24 Christmas" "1" 2023 12 24
          -- Dated by its name alone.
        , exifImage config "2023-12-30 Scans" "1" id
        ]
      login
      checkRoute BrowseFoldersR
      -- The summary and the tabs.
      htmlAnyContain ".summary" "4 folders"
      htmlAnyContain ".summary" "5 pictures"
      htmlAnyContain ".summary" "2023 – 2024"
      htmlAllContain ".toolbar .nav-link.active" "Covers"
      htmlCount ".toolbar .nav-link" 2
      -- The years, the oldest first.
      htmlCount ".year-group" 2
      htmlCount "#y2023" 1
      htmlCount "#y2024" 1
      htmlAnyContain "#y2024 .group-head" "2 folders · 3 pictures"
      -- The months, and their folders.
      htmlCount ".month-row" 2
      htmlAnyContain "#m2024-03 .month-label" "March"
      htmlAnyContain "#m2024-03 .month-label" "2 day-to-day"
      htmlCount "#m2024-03 .folder-tile" 2
      htmlCount "#m2023-12 .folder-tile" 2
      htmlCount ".folder-tile .cover img" 4
      -- A choice of previews, unlike the list's thumbnails: these
      -- pictures have no dimensions, so are taken to be square.
      let src = previewSrcSize config (previewWidths config Nothing)
      htmlCount (".folder-tile .cover img[srcset][src$=?res=" <> tshow src <> "]") 4
      bodyContains . unpack $ "sizes=\"" <> coverSizes CoverTile defaultAspect <> "\""
      -- The names are shown without their date, unless only a date;
      -- the filters go by the whole name.
      htmlAnyContain "#m2024-03 .tile-name" "Hike"
      htmlNoneContain "#m2024-03 .tile-name" "2024-03-02"
      htmlAnyContain "#m2024-03 .tile-name" "2024-03-09"
      htmlCount "#m2024-03 .folder-tile[data-name=2024-03-02 Hike] .tile-link[title=2024-03-02 Hike]" 1
      -- The date, and the number of pictures (said in full to the
      -- ones who can't see where it is); no days for a single one.
      htmlAnyContain "#m2024-03 .tile-info" "March 2"
      htmlAnyContain "#m2024-03 .tile-info .visually-hidden" "2 pictures"
      htmlAnyContain "#m2024-03 .tile-info .visually-hidden" "1 picture"
      htmlNoneContain ".tile-info" "days"
      -- Nothing is folded in a short year.
      htmlCount ".rest-tile" 0
      htmlCount ".folder-tile.folded" 0
    it "links a cover by its picture and name, and says what its number counts" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      let movie folder name d = (dated config folder name 2024 3 d) { imgType = MediaMovie }
      injectImages
        [ dated config "2024-03-02 Hike" "1" 2024 3 2
        , dated config "2024-03-02 Hike" "2" 2024 3 2
        , movie "2024-03-02 Hike" "3" 2
        , movie "2024-03-09" "1" 9
        , dated config "2024-03-10" "1" 2024 3 10
        ]
      login
      checkRoute BrowseFoldersR
      let tile name = ".folder-tile[data-name=" <> name <> "]"
          hike = tile "2024-03-02 Hike"
      -- The picture and the name are the link; the line below them
      -- isn't.
      htmlCount (hike <> " > a.tile-link[href*=/folder/][title=2024-03-02 Hike]") 1
      htmlCount (hike <> " > a.tile-link .cover img") 1
      htmlCount (hike <> " > a.tile-link .tile-name") 1
      htmlCount (hike <> " > .tile-info") 1
      htmlCount (hike <> " a .tile-info") 0
      -- The number, with its icon, tells pictures and movies apart on
      -- hover, and to the ones who can't see it.
      htmlAllContain (hike <> " .tile-count[title=2 pictures, 1 movie]") "3"
      htmlCount (hike <> " .tile-count .fa-images[aria-hidden=true]") 1
      htmlAllContain (hike <> " .tile-count .visually-hidden") "2 pictures, 1 movie"
      htmlCount (tile "2024-03-09" <> " .tile-count[title=1 movie]") 1
      htmlCount (tile "2024-03-10" <> " .tile-count[title=1 picture]") 1
    it "shows a folder dated by its name alone by its name without the date" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [ exifImage config "2024-03-20 Scans" "1" id ]
      login
      checkRoute BrowseFoldersR
      htmlAllContain "#m2024-03 .tile-name" "Scans"
      htmlNoneContain "#m2024-03 .tile-name" "2024-03-20"
      htmlAllContain "#m2024-03 .tile-info" "March 20"
      -- The year, which only a flat view of several years shows,
      -- right after the day.
      bodyContains "<span>March 20<span class=\"tile-year\">, 2024</span></span>"
      checkRoute ListFoldersR
      htmlCount "tr[data-month=2024-03] td[data-text=Scans]" 1
    it "keeps in a name the date that isn't of the folder's pictures" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [ dated config "2019-01-01 Scans" "1" 2024 3 20 ]
      login
      checkRoute BrowseFoldersR
      htmlAllContain "#m2024-03 .tile-name" "2019-01-01 Scans"
      htmlAllContain "#m2024-03 .tile-info" "March 20"
      checkRoute ListFoldersR
      htmlCount "tr[data-month=2024-03] td[data-text=2019-01-01 Scans]" 1
    it "lists the folders by day, then by name" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      -- Named so that their order by name is not that of their days.
      injectImages [ dated config "b" "1" 2024 3 1
                   , dated config "a" "1" 2024 3 2
                   , dated config "c" "1" 2024 3 1 ]
      login
      checkRoute ListFoldersR
      rows <- htmlQuery "#folderlist tbody tr"
      let names = ["a", "b", "c"]
          nameOf row = find (\n -> ("data-name=\"" <> n <> "\"") `isInfixOf` row) names
      liftIO $ map nameOf rows `shouldBe` map Just ["b", "c", "a"]
    it "shows the kind of the events" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages $
        -- A span of more than two days: a getaway.
        [ dated config "2024-05-01 Trip" (tshow d) 2024 5 d | d <- [1..4] ] ++
        [ dated config "2024-05-20" "1" 2024 5 20 ]
      login
      checkRoute BrowseFoldersR
      htmlAnyContain ".summary" "1 event"
      htmlAnyContain "#m2024-05 .month-label" "1 event"
      htmlAnyContain "#m2024-05 .month-label" "1 day-to-day"
      htmlCount ".folder-tile[data-kind=getaway]" 1
      htmlCount ".folder-tile[data-kind=day-to-day]" 1
      htmlCount ".folder-tile[data-kind=getaway] .kind-icon[role=img][aria-label=Getaway]" 1
      htmlCount ".folder-tile[data-kind=day-to-day] .kind-icon" 0
      htmlAnyContain ".folder-tile[data-kind=getaway] .tile-info" "4 days"
    it "goes by what a folder declares before what it looks like" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      let fourDays name = [ dated config name (tshow d) 2024 5 d | d <- [1..4] ]
      injectImages $
        fourDays "2024-05-01 Trip" ++ fourDays "2024-05-01 Party" ++
        fourDays "2024-05-01 Move" ++ [ dated config "2024-05-20 Cake" "1" 2024 5 20 ]
      -- An event of another kind than the folder looks like, a
      -- folder that looks like an event and says it is none, and an
      -- event that doesn't look like one.
      changeFolder "2024-05-01 Party" $ \dir -> dir { pdEvent = declaredEvent BirthdayEvent }
      changeFolder "2024-05-01 Move" $ \dir -> dir { pdEvent = declaredDayToDay }
      changeFolder "2024-05-20 Cake" $ \dir -> dir { pdEvent = declaredEvent WorkTripEvent }
      login
      checkRoute BrowseFoldersR
      htmlAnyContain ".summary" "3 events"
      -- Each kind under its own name and icon.
      htmlAnyContain ".kind-chips button" "Work trips"
      htmlCount ".folder-tile[data-name=2024-05-20 Cake] .kind-icon.fa-briefcase" 1
      htmlCount ".folder-tile[data-name=2024-05-01 Party] .kind-icon.fa-cake-candles" 1
      htmlCount ".folder-tile[data-name=2024-05-01 Trip][data-kind=getaway]" 1
      htmlCount ".folder-tile[data-name=2024-05-01 Party][data-kind=birthday]" 1
      htmlCount ".folder-tile[data-name=2024-05-01 Move][data-kind=day-to-day]" 1
      htmlCount ".folder-tile[data-name=2024-05-20 Cake][data-kind=work-trip]" 1
      -- And the list says the same.
      checkRoute ListFoldersR
      htmlAnyContain ".summary" "3 events"
      htmlCount "tr[data-name=2024-05-01 Trip][data-kind=getaway]" 1
      htmlCount "tr[data-name=2024-05-01 Party][data-kind=birthday]" 1
      htmlCount "tr[data-name=2024-05-01 Move][data-kind=day-to-day]" 1
      htmlCount "tr[data-name=2024-05-20 Cake][data-kind=work-trip]" 1
    it "has what its filters need: a box for the name and a button per kind" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages $
        [ dated config "2024-05-01 Trip" (tshow d) 2024 5 d | d <- [1..4] ] ++
        [ dated config "2024-05-20" "1" 2024 5 20
        , dated config "2024-05-21" "1" 2024 5 21 ]
      login
      checkRoute BrowseFoldersR
      htmlCount ".toolbar input#folder-filter[type=search]" 1
      -- The kinds that the folders have, each with the number of its
      -- folders.
      htmlCount ".kind-chips button[aria-pressed=false]" 2
      htmlAnyContain ".kind-chips button[data-kind=getaway]" "Getaways"
      htmlAnyContain ".kind-chips button[data-kind=getaway] .chip-count" "1"
      htmlAnyContain ".kind-chips button[data-kind=day-to-day]" "Day-to-day"
      htmlAnyContain ".kind-chips button[data-kind=day-to-day] .chip-count" "2"
      -- What the filters go by, and where they say what they found.
      htmlCount ".folder-tile[data-name=2024-05-20][data-kind=day-to-day][data-pics=1]" 1
      htmlCount "#folder-filter-status[hidden] .filter-count" 1
      htmlCount "#folder-filter-status .filter-clear" 1
    it "has no buttons for the kinds when the folders are of one kind" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [ dated config "2024-05-20" "1" 2024 5 20
                   , dated config "2024-05-21" "1" 2024 5 21 ]
      login
      checkRoute BrowseFoldersR
      htmlCount ".kind-chips" 0
      htmlCount "input#folder-filter" 1
    it "folds the day-to-day folders of a year of many folders" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      let numDays = foldMinFolders
      injectImages $
        [ datedWide config ("2024-01-01 day " <> tshow i) "1" 2024 1 1
        | i <- [1..numDays] ] ++
        [ dated config "2024-01-10 Trip" (tshow d) 2024 1 (10 + d) | d <- [1..4] ] ++
        [ dated config "2024-02-01 alone" "1" 2024 2 1 ]
      login
      checkRoute BrowseFoldersR
      -- January: the event, and one item for the others, which are
      -- there too, hidden.
      htmlCount "#m2024-01 .rest-tile" 1
      htmlAnyContain "#m2024-01 .rest-tile" (unpack (tshow numDays) ++ " day-to-day")
      htmlCount "#m2024-01 .folder-tile.folded[hidden]" numDays
      htmlCount "#m2024-01 .folder-tile" (numDays + 2)
      htmlCount "#m2024-01 .folder-tile[data-kind=getaway]" 1
      -- Its four covers, each a quarter of it, the panoramas shown
      -- wider than that; the folded folders' own covers are shown only
      -- in the filtered view.
      htmlCount "#m2024-01 .rest-tile .mosaic img[srcset]" 4
      bodyContains . unpack $ "sizes=\"" <> coverSizes MosaicCover 3.2 <> "\""
      htmlCount "#m2024-01 .folder-tile.folded[style=--ar: 3.2000] img[srcset]" numDays
      bodyContains . unpack $ "sizes=\"" <> coverSizes FoldedTile 3.2 <> "\""
      -- The item leads to the month in the list view, which is not
      -- to become the view shown next time.
      htmlCount "#m2024-01 a.rest-tile[href*=/search/folders/list]" 1
      bodyContains "keep-view=1#m2024-01\""
      htmlCount ".toolbar a[href*=keep-view]" 0
      htmlCount ".folder-tile[href*=keep-view]" 1
      -- February's only folder is shown as it is.
      htmlCount "#m2024-02 .rest-tile" 0
      htmlCount "#m2024-02 .folder-tile" 1
      htmlCount "#m2024-02 .folder-tile.folded" 0
    it "keeps the search in its links" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [ dated config "2024-03-02 Hike" "1" 2024 3 2 ]
      login
      checkRouteIsWithParams BrowseFoldersR [("q", "year:2024")] 200
      htmlAnyContain ".summary" "year:2024"
      htmlCount ".toolbar .nav-link[href$=/search/folders/list?q=year%3A2024]" 1
      htmlCount ".folder-tile a[href$=?q=year%3A2024]" 1
      htmlCount ".tools .dropdown-item" 3
      htmlCount ".tools .dropdown-item[href*=/search/images/grid/0?q=year%3A2024]" 1
      htmlCount ".tools .dropdown-item[href$=/search/images/view?q=year%3A2024]" 1
      htmlCount ".tools .dropdown-item[href$=/search/images/list?q=year%3A2024]" 1
    it "finds the folders that declare an event, and the ones that declare none" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages
        [ exifImage config name "1" id | name <- ["Outing", "Plain", "Usual"] ]
      changeFolder "Outing" $ \dir -> dir { pdEvent = declaredEvent GetawayEvent }
      changeFolder "Usual" $ \dir -> dir { pdEvent = declaredDayToDay }
      login
      let lists params names = do
            checkRouteIsWithParams ListFoldersR params 200
            forM_ ["Outing", "Plain", "Usual"] $ \name ->
              htmlCount ("tr[data-name=" <> name <> "]")
                        (if name `elem` names then 1 else 0)
      lists [("q", "event:\"\"")] ["Outing"]
      lists [("q", "event:outing")] ["Outing"]
      lists [("q", "no:event")] ["Plain", "Usual"]
    it "finds the folders whose event is of a kind, or of a category of kinds" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      let names = ["Outing", "Party", "Plain"]
      injectImages [ exifImage config name "1" id | name <- names ]
      changeFolder "Outing" $ \dir -> dir { pdEvent = declaredEvent GetawayEvent }
      changeFolder "Party" $ \dir -> dir { pdEvent = declaredEvent BirthdayEvent }
      login
      let lists params found = do
            checkRouteIsWithParams ListFoldersR params 200
            forM_ names $ \name ->
              htmlCount ("tr[data-name=" <> name <> "]")
                        (if name `elem` found then 1 else 0)
      lists [("q", "kind:getaway")] ["Outing"]
      lists [("q", "kind:trip")] ["Outing"]
      lists [("q", "kind:yearly")] ["Party"]
      lists [("q", "kind:vacation")] []
    it "doesn't lead to pictures from a search that can't find any" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages
        [ dated config "2024-05-01 Trip" (tshow d) 2024 5 d | d <- [1..4] ]
      -- Searches by events find only the declared ones.
      changeFolder "2024-05-01 Trip" $ \dir -> dir { pdEvent = declaredEvent GetawayEvent }
      login
      forM_ [BrowseFoldersR, ListFoldersR] $ \route -> do
        checkRouteIsWithParams route [("q", "kind:getaway")] 200
        htmlCount "tr[data-kind=getaway], .folder-tile[data-kind=getaway]" 1
        htmlCount ".tools button[disabled]" 1
        htmlAllContain ".tools button[disabled]" "Pictures"
        htmlCount ".tools .dropdown-item" 0
    it "leaves its own parameter out of the search and of its links" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [ dated config "2024-03-02 Hike" "1" 2024 3 2 ]
      login
      checkRouteIsWithParams ListFoldersR [("q", "year:2024"), ("keep-view", "1")] 200
      htmlAnyContain ".summary" "year:2024"
      htmlCount "tbody tr" 1
      htmlCount "a[href*=keep-view]" 0
      htmlCount ".toolbar .nav-link[href$=/search/folders/covers?q=year%3A2024]" 1
    it "warns about untracked files, but not about the file saying what the folder is" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [ dated config "2024-03-02 Hike" "1" 2024 3 2
                   , dated config "2024-03-03 Walk" "1" 2024 3 3
                   , dated config "2024-03-04 Stroll" "1" 2024 3 4
                   , dated config "2024-03-05 Climb" "1" 2024 3 5 ]
      let untrackedIn parent name = File
            { fileName = name, fileCTime = Timestamp 0, fileMTime = Timestamp 0
            , fileSize = 10, fileParent = mkSym parent, fileDirs = mkSym ""
            , fileExif = def }
          -- In the directory of the file that the folders declare
          -- with (see 'declaredEvent').
          untracked = untrackedIn "/pictures/a folder"
      changeFolder "2024-03-02 Hike" $ \dir ->
        dir { pdEvent = declaredEvent Types.GenericEvent
            , pdUntracked = [untracked "corydalis.yaml", untracked "notes.txt"] }
      changeFolder "2024-03-03 Walk" $ \dir ->
        dir { pdEvent = declaredDayToDay, pdUntracked = [untracked "corydalis.yaml"] }
      -- A file of that name in a folder that declares nothing (the
      -- file couldn't be read) is like any other file.
      changeFolder "2024-03-04 Stroll" $ \dir ->
        dir { pdUntracked = [untracked "corydalis.yaml"] }
      -- And so is one that is not the file the folder declares with:
      -- a second one, in another of the folder's directories.
      changeFolder "2024-03-05 Climb" $ \dir ->
        dir { pdEvent = declaredDayToDay
            , pdUntracked = [ untrackedIn "/copies/a folder" "corydalis.yaml"
                            , untracked "corydalis.yaml" ] }
      login
      checkRoute BrowseFoldersR
      htmlAnyContain ".summary .badge" "3 folders with untracked files"
      htmlCount ".folder-tile .fa-triangle-exclamation" 3
      htmlCount ".folder-tile[data-name=2024-03-02 Hike] .fa-triangle-exclamation[role=img][aria-label=1 untracked file]" 1
      htmlCount ".folder-tile[data-name=2024-03-03 Walk] .fa-triangle-exclamation" 0
      htmlCount ".folder-tile[data-name=2024-03-04 Stroll] .fa-triangle-exclamation" 1
      htmlCount ".folder-tile[data-name=2024-03-05 Climb] .fa-triangle-exclamation[aria-label=1 untracked file]" 1
    it "tells the file that a scanned folder declares with from another one" $ do
      ctx <- appContext <$> getTestYesod
      -- One folder with the file in its output directory only, and
      -- one with a second file in a source directory: the scan uses
      -- that one, and the other is a file like any other.
      once <- addScannedFolder "2020-06-01-once" ["a.jpg"]
      twice <- addScannedFolder "2020-06-02-twice" ["a.jpg"]
      let inSource = sourceDir ctx </> "2020" </> "2020-06-02-twice"
          yaml = "kind: birthday\n" :: ByteString
      liftIO $ do
        createDirectoryIfMissing True inSource
        forM_ [once, twice, inSource] $ \dir -> BS.writeFile (dir </> "corydalis.yaml") yaml
        launchScanFileSystem ctx
        void $ waitForScan ctx
      login
      checkRoute BrowseFoldersR
      htmlCount ".folder-tile[data-kind=birthday]" 2
      htmlCount ".folder-tile[data-name=2020-06-01-once] .fa-triangle-exclamation" 0
      htmlCount ".folder-tile[data-name=2020-06-02-twice] .fa-triangle-exclamation[aria-label=1 untracked file]" 1
  describe "the list view of the folders" $ do
    it "shows the same summary and tabs as the covers view" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [ dated config "2024-03-02 Hike" "1" 2024 3 2 ]
      login
      checkRoute ListFoldersR
      htmlAnyContain ".summary" "1 folder"
      htmlAllContain ".toolbar .nav-link.active" "List"
      htmlCount ".toolbar .nav-link[href*=/search/folders/covers]" 1
      htmlCount ".toolbar input#folder-filter[type=search]" 1
      htmlCount "#folder-filter-status[hidden] .filter-count" 1
      htmlCount "#folder-filter-status .filter-more[hidden] .filter-all" 1
    it "has a row per folder, with what the page's script goes by" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages $
        [ dated config "2024-05-01 Trip" (tshow d) 2024 5 d | d <- [1..4] ] ++
        [ dated config "2024-05-20" "1" 2024 5 20
          -- Of another year, by a guess from its files' times.
        , exifImage config "Scans" "1" id ]
      login
      let coversize = tshow (cfgThumbnailSize config)
      checkRouteIsWithParams ListFoldersR [("q", "year:2024")] 200
      htmlCount "table#folderlist.sortable tbody tr" 2
      -- An event: its name without the date, which has its own
      -- column, with the days; and its kind.
      let trip = "tr[data-kind=getaway][data-month=2024-05][data-pics=4]"
      htmlCount trip 1
      htmlCount (trip <> "[data-name=2024-05-01 Trip]") 1
      htmlCount (trip <> ".minor") 0
      htmlAllContain (trip <> " td[data-text=Trip] a") "Trip"
      htmlCount (trip <> " td[data-text=Trip] a[href$=?q=year%3A2024]") 1
      htmlAllContain (trip <> " td[data-text=2024-05-01]") "4 days"
      htmlAllContain (trip <> " td[data-text=Getaway]") "Getaway"
      htmlCount (trip <> " td[data-text=Getaway] .kind-icon") 1
      -- Its picture, the thumbnail of the cover of the other view.
      htmlCount (trip <> " td a img[loading=lazy][src$=?res=" <> coversize <> "]") 1
      -- A day-to-day folder: a lesser row, without an icon.
      let day = "tr.minor[data-kind=day-to-day][data-name=2024-05-20]"
      htmlCount day 1
      htmlAllContain (day <> " td[data-text=2024-05-20] a") "2024-05-20"
      htmlCount (day <> " td[data-text=Day-to-day] .kind-icon") 0
      htmlNoneContain (day <> " td") "days"
      -- The details that narrow screens show under the name.
      htmlAllContain (trip <> " .sub.d-sm-none") "2024-05-01"
      htmlAllContain (trip <> " .sub.d-sm-none") "4 days"
      htmlCount (trip <> " .sub.d-sm-none .kind-icon[role=img][aria-label=Getaway]") 1
    it "has the month of a folder dated by its name alone" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [ exifImage config "2024-05-04 Scans" "1" id ]
      login
      checkRoute ListFoldersR
      htmlCount "tr[data-name=2024-05-04 Scans][data-month=2024-05]" 1
    it "has no switch to the events when the folders are of one sort" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [ dated config "2024-05-20" "1" 2024 5 20
                   , dated config "2024-05-21" "1" 2024 5 21 ]
      login
      checkRoute ListFoldersR
      htmlCount ".events-switch" 0
      -- And when they are all events.
      injectImages
        [ dated config ("2023-06-0" <> tshow n <> " Trip") (tshow d) 2023 6 d
        | n <- [1, 2 :: Int], d <- [1..4] ]
      checkRouteIsWithParams ListFoldersR [("q", "year:2023")] 200
      htmlCount "tbody tr" 2
      htmlCount ".events-switch" 0
    it "lists all the folders at first when they are few" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages $
        [ dated config "2024-05-01 Trip" (tshow d) 2024 5 d | d <- [1..4] ] ++
        [ dated config "2024-05-20" "1" 2024 5 20 ]
      login
      checkRoute ListFoldersR
      htmlCount ".events-switch button" 2
      htmlAllContain ".events-switch button.active[aria-pressed=true]" "All"
      htmlAllContain ".events-switch button[aria-pressed=false]" "Events"
      htmlCount ".events-switch button[data-show=all].active" 1
    it "lists the events alone at first in a year of many folders" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages $
        [ dated config ("2024-01-01 day " <> tshow i) "1" 2024 1 1
        | i <- [1..foldMinFolders] ] ++
        [ dated config "2024-01-10 Trip" (tshow d) 2024 1 (10 + d) | d <- [1..4] ]
      login
      checkRoute ListFoldersR
      htmlAllContain ".events-switch button.active[aria-pressed=true]" "Events"
      htmlCount ".events-switch button[data-show=events].active" 1
      -- All the rows are there: the page's script shows the ones
      -- asked for.
      htmlCount "table#folderlist tbody tr" (foldMinFolders + 1)
    it "can jump to the months of a year, and to the years of several" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [ dated config "2024-03-02 Hike" "1" 2024 3 2
                   , dated config "2024-04-02 Walk" "1" 2024 4 2
                   , dated config "2023-04-02 Walk" "1" 2023 4 2 ]
      login
      checkRouteIsWithParams ListFoldersR [("q", "year:2024")] 200
      htmlCount ".jump-menu a" 2
      htmlAnyContain ".jump-menu a" "March"
      bodyContains "href=\"#m2024-04\""
      checkRoute ListFoldersR
      htmlCount ".jump-menu a" 2
      htmlAnyContain ".jump-menu a" "2023"
      bodyContains "href=\"#y2024\""
    it "has nowhere to jump to in a single group, and jumps to the year of a folder dated by its name" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [ dated config "2024-03-02 Hike" "1" 2024 3 2
                   , dated config "2024-03-09 Walk" "1" 2024 3 9 ]
      login
      forM_ [BrowseFoldersR, ListFoldersR] $ \route -> do
        checkRoute route
        htmlCount ".jump-toggle" 0
        htmlCount ".jump-menu" 0
      injectImages [ dated config "2024-03-02 Hike" "1" 2024 3 2
                   , exifImage config "2023-07-01 Scans" "1" id ]
      forM_ [BrowseFoldersR, ListFoldersR] $ \route -> do
        checkRoute route
        htmlCount ".jump-menu a" 2
        htmlAnyContain ".jump-menu a" "2024"
        htmlAnyContain ".jump-menu a" "2023"
        bodyContains "href=\"#y2023\""
    it "links a folder's cover to the folder when the cover picture doesn't match the search" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      -- A folder matched by two people on different pictures (no single
      -- picture matches), and a folder whose only matching picture is
      -- unviewable so the cover falls back to another viewable picture.
      let orphan = mkImage config "a" "2024-03-01 Mix" Nothing
                     (Just (simpleFile "a.xmp")) [] Nothing [] [] Nothing MediaImage def
      injectImages
        [ exifImage config "2024-02-01 Party" "p1" $ \e ->
            e { exifPeople = Set.singleton (mkSym "Ann") }
        , exifImage config "2024-02-01 Party" "p2" $ \e ->
            e { exifPeople = Set.singleton (mkSym "Bob") }
        , orphan
        , exifImage config "2024-03-01 Mix" "b" id
        ]
      login
      checkRouteIsWithParams ListFoldersR [("q", "person=Ann person=Bob")] 200
      htmlCount "table#folderlist tbody tr" 1
      htmlCount "table#folderlist a[href*=/view/]" 0
      htmlCount "table#folderlist a[href$=/folder/2024-02-01%20Party?q=person%3DAnn%20person%3DBob]" 2
      checkRouteIsWithParams (FolderR "2024-02-01 Party") [("q", "person=Ann person=Bob")] 200
      -- Its pictures keep the search, which the viewer then counts as
      -- the search for everything, as it finds no picture.
      htmlCount "a.grid-item[href$=?q=person%3DAnn%20person%3DBob]" 2
      htmlCount "a.slideshow[href$=?q=person%3DAnn%20person%3DBob]" 1
      checkRouteIsWithParams (ViewR "2024-02-01 Party" "p1") [("q", "person=Ann person=Bob")] 200
      bodyContains "/view/2024-02-01%20Party/p1?q"
      checkRouteIsWithParams ListFoldersR [("q", "status:orphaned")] 200
      htmlCount "table#folderlist tbody tr" 1
      htmlCount "table#folderlist a[href*=/view/]" 0
      htmlCount "table#folderlist a[href$=/folder/2024-03-01%20Mix?q=status%3Aorphaned]" 2
      checkRouteIsWithParams (FolderR "2024-03-01 Mix") [("q", "status:orphaned")] 200
  describe "the steps of a search by year" $ do
    let injectYears = do
          config <- ctxConfig . appContext <$> getTestYesod
          injectImages [ dated config "2022-05-01 Spring" "1" 2022 5 1
                       , dated config "2024-03-02 Hike" "1" 2024 3 2
                       , dated config "2025-07-01 Lake" "1" 2025 7 1
                         -- Of 1970, by a guess from its files' times.
                       , exifImage config "Scans" "1" id ]
    it "lead the folders to the nearest years with folders" $ do
      injectYears
      login
      checkRouteIsWithParams BrowseFoldersR [("q", "year:2024")] 200
      htmlCount ".page-head .search-steps a" 2
      htmlCount ".page-head .search-steps a[href$=/search/folders/covers?q=year%3A2022]" 1
      htmlCount ".page-head .search-steps a[href$=/search/folders/covers?q=year%3A2025]" 1
      bodyContains "title=\"Previous: 2022\""
      bodyContains "title=\"Next: 2025\""
      bodyContains "aria-label=\"Step through the years\""
      -- The list steps to the list, and the last year to none.
      checkRouteIsWithParams ListFoldersR [("q", "year:2025")] 200
      htmlCount ".page-head .search-steps a" 1
      htmlCount ".page-head .search-steps a[href$=/search/folders/list?q=year%3A2024]" 1
      htmlCount ".page-head .search-steps button[disabled]" 1
      -- Also from a year without folders.
      checkRouteIsWithParams BrowseFoldersR [("q", "year:2023")] 200
      bodyContains "Nothing found"
      htmlCount ".page-head .search-steps a[href$=/search/folders/covers?q=year%3A2022]" 1
      htmlCount ".page-head .search-steps a[href$=/search/folders/covers?q=year%3A2024]" 1
      checkRouteIsWithParams ListFoldersR [("q", "year:2023")] 200
      htmlCount ".page-head .search-steps a[href$=/search/folders/list?q=year%3A2024]" 1
    it "lead the pictures to the nearest years with pictures" $ do
      injectYears
      login
      checkRouteIsWithParams ListImagesR [("q", "year:2022")] 200
      htmlCount ".search-head .search-steps a" 1
      htmlCount ".search-head .search-steps a[href$=/search/images/list?q=year%3A2024]" 1
      -- Also from a year without pictures.
      checkRouteIsWithParams ListImagesR [("q", "year:2023")] 200
      htmlCount ".search-head .search-steps a" 2
    it "keep the rest of the search" $ do
      injectYears
      login
      -- The link keeps the order of the terms.
      checkRouteIsWithParams BrowseFoldersR [("q", "year:2024 type:image")] 200
      htmlCount ".page-head .search-steps a[href$=/search/folders/covers?q=year%3A2022%20type%3Aimage]" 1
    it "aren't there without one year to step" $ do
      injectYears
      login
      forM_ [ [], [("q", "year>2022")], [("q", "no:year")]
            , [("q", "year:2022 year:2024")] ] $ \params -> do
        checkRouteIsWithParams BrowseFoldersR params 200
        htmlCount ".search-steps" 0
        checkRouteIsWithParams ListImagesR params 200
        htmlCount ".search-steps" 0
  describe "the steps of a search by event" $
    it "lead the folders to the nearest events by when they start, and the pictures nowhere" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [ dated config "2024-03-02 Hike" "1" 2024 3 2
                   , dated config "2024-05-01 Party" "1" 2024 5 1
                   , dated config "2023-12-24 Dinner" "1" 2023 12 24 ]
      -- Named so that their order by name is the other way round.
      let declare folder name = changeFolder folder $ \dir ->
            dir { pdEvent = named name (declaredEvent GenericEvent) }
      declare "2024-03-02 Hike" "Hike"
      declare "2024-05-01 Party" "Apple & pear"
      declare "2023-12-24 Dinner" "Zoo"
      login
      checkRouteIsWithParams BrowseFoldersR [("q", "event=Hike")] 200
      htmlCount ".page-head .search-steps a" 2
      htmlCount ".page-head .search-steps a[href$=/search/folders/covers?q=event%3DZoo]" 1
      bodyContains "/search/folders/covers?q=event%3D%22Apple%20%26%20pear%22\""
      bodyContains "title=\"Previous: Zoo\""
      bodyContains "title=\"Next: Apple &amp; pear\""
      bodyContains "aria-label=\"Step through the events\""
      -- A name that an address has to encode leads back.
      checkRouteIsWithParams BrowseFoldersR [("q", "event=\"Apple & pear\"")] 200
      htmlCount ".page-head .search-steps a" 1
      htmlCount ".page-head .search-steps button[disabled]" 1
      bodyContains "title=\"Previous: Hike\""
      -- A part of a name, a name that no folder declares, and an event
      -- with a year don't step.
      forM_ [ [("q", "event:hik")], [("q", "event=Walk")]
            , [("q", "year:2024 event=Hike")] ] $ \params -> do
        checkRouteIsWithParams BrowseFoldersR params 200
        htmlCount ".search-steps" 0
      checkRouteIsWithParams ListImagesR [("q", "event=Hike")] 200
      htmlCount ".search-steps" 0
  it "links the pictures to their pages and to their folders within the search" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    injectImages [exifImage config "list-a" "img1" id]
    login
    checkRouteIsWithParams ListImagesR [("q", "folder=list-a")] 200
    htmlCount "#imagelist a[href$=/folder/list-a/images/img1?q=folder%3Dlist-a]" 1
    htmlCount "#imagelist a[href$=/folder/list-a?q=folder%3Dlist-a]" 1
  it "keeps the folders of the pictures in the order of the folders' views" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    -- Named so that their order by name is not that of their days.
    injectImages [dated config "b" "1" 2024 1 2, dated config "a" "1" 2024 1 3]
    login
    checkRouteIsWithParams ListImagesR [("q", "")] 200
    -- The table sorts its rows by the folders' places, not by name.
    htmlCount "#imagelist td[data-sort=00000000] a[href$=/folder/b?q]" 1
    htmlCount "#imagelist td[data-sort=00000001] a[href$=/folder/a?q]" 1
  it "lists images" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    injectImages [exifImage config "list-a" "img1" id]
    login
    checkRoute ListImagesR
    bodyContains "img1"
    -- The thumbnail, in the box of the style sheet, whatever its size.
    let thumb = "img.list-thumb[src$=?res=" <> tshow (cfgThumbnailSize config) <> "]"
    htmlCount thumb 1
    htmlCount "#imagelist img[width], #imagelist img[height], #imagelist col[style]" 0
  describe "checks that wrong filter image list shows search impossible" $
    forM_ [minBound..maxBound] $ \fclass ->
      it ("validates folder class " ++ show fclass) $ do
        login
        checkRouteIsWithParams ListImagesR [("q", writeSearch (FClass fclass))] 200
        bodyContains "not able to match files"
  describe "problems" $ do
    it "lists them to logged in users" $ do
      injectProblemImage
      login
      checkRoute $ ListItemsR TProblem
      bodyContains problemWarning
    it "refuses to list them to anonymous users" $ do
      injectProblemImage
      r <- runAnonymousHandler [] (getListItemsR TProblem)
      liftIO $ void r `shouldSatisfy` isPermissionDenied "problem"
      page <- anonymousPage [] (getListItemsR TCamera)
      liftIO $ page `shouldSatisfy` ("Listing" `isInfixOf`)

-- | The declaration of an event, with the event renamed.
named :: ShortText -> EventCuration -> EventCuration
named name (Tagged path event) = Tagged path event { eventName = name }
named _ curation = curation
