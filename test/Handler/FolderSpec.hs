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

module Handler.FolderSpec (spec) where

import           Data.Default                  (def)
import qualified Data.Map.Strict               as Map
import qualified Data.Text.Short               as TS
import           Data.Time                     (LocalTime (..),
                                                TimeOfDay (..),
                                                ZonedTime (..), utc)
import           Exif                          (Exif (..))
import           Repository
import           Repository.Build              (hintMinPics)
import           Test.QuickCheck               (Gen, Property, arbitrary,
                                                arbitraryBoundedEnum,
                                                conjoin, elements, forAll,
                                                listOf, oneof, (===))
import           Text.Blaze.Html.Renderer.Text (renderHtml)
import           Utils.Timestamp               (Timestamp (..))

import           AtomTypes                     (kindOps)
import           Handler.Cookies               (folderViewCookie)
import           Handler.Folder                (folderNeighbours,
                                                getFolderDetailsR)
import           Handler.FolderGroups          (groupFolders, yearFolders)
import           Handler.Utils                 (getStoragePathRenderer)
import           Indexer                       (Atom (ConstTrue, EventKind, Not),
                                                buildFolderMap)
import           TestImport
import           Web.Cookie                    (SetCookie (setCookieValue))

-- | A picture taken on the given day of July 2024, at the given
-- hour.
taken :: Config -> Text -> Text -> Int -> Int -> (Exif -> Exif) -> Image
taken config folder name day hour change =
  exifImage config folder name $ \e -> change e
    { exifCreateDate = Just . zonedExifTime $
        ZonedTime (LocalTime (fromGregorian 2024 7 day) (TimeOfDay hour 0 0)) utc }

inCity :: Text -> Exif -> Exif
inCity city e = e { exifCity = Just (mkSym city), exifCountry = Just (mkSym "Ruritania") }

withPerson :: Text -> Exif -> Exif
withPerson person e = e { exifPeople = setFromList [mkSym person] }

-- | Adds the folder @trip@: two pictures of its own, and two in each
-- of its sub-folders @coast@ and @hills@. The first picture is the
-- folder's own, then one of @hills@, then one of @coast@: not the
-- order of the names, which the page follows. Three pictures are from
-- Zenda and two from Strelsau: not the order of the names either.
addTrip :: YesodExample App ()
addTrip = do
  config <- ctxConfig . appContext <$> getTestYesod
  injectImages
    [ taken config "trip" "arrival" 11 8 (inCity "Zenda")
    , taken config "trip" "hills/h1" 11 15 (inCity "Strelsau" . withPerson "Rudolf")
    , taken config "trip" "hills/h2" 12 10 id
    , taken config "trip" "coast/c1" 12 9 (inCity "Zenda")
    , taken config "trip" "coast/c2" 13 9 (inCity "Strelsau")
    , taken config "trip" "late" 14 9 (inCity "Zenda")
    ]

-- | Adds the folder @plain@, of two pictures and no sub-folders.
addPlain :: YesodExample App ()
addPlain = do
  config <- ctxConfig . appContext <$> getTestYesod
  injectImages [ taken config "plain" "a" 11 8 id, taken config "plain" "b" 11 9 id ]

-- | An untracked file of a folder itself, in the directory of the
-- file that the folders of these tests declare with (see
-- 'declaredEvent').
untrackedFile :: ShortText -> File
untrackedFile name = File
  { fileName = name, fileCTime = Timestamp 0, fileMTime = Timestamp 0
  , fileSize = 10, fileParent = mkSym "/pictures/a folder", fileDirs = mkSym ""
  , fileExif = def }

-- | The views of a folder's page.
folderViews :: [(String, ShortText -> Route App)]
folderViews = [("grid", FolderR), ("list", FolderListR), ("details", FolderDetailsR)]

-- | A folder of the given day, which declares an event of the given
-- kind, if any.
plainFolder :: ShortText -> Day -> Maybe EventKind -> PicDir
plainFolder name day kind =
  (createTestPicDir name)
    { pdDate = day
    , pdYear = dayYear day
    , pdEndYear = dayYear day
    , pdEvent = maybe Unreviewed declaredEvent kind }

-- | Folders of few names, days and kinds of event: folders share a
-- day, and a search by kind finds several of them.
genNearFolders :: Gen [PicDir]
genNearFolders = listOf $
  plainFolder <$> elements ["a", "b", "c", "d", "e", "f", "g", "h"]
              <*> elements (map (fromGregorian 2024 7) [1 .. 4])
              <*> elements [Nothing, Just VacationEvent, Just BirthdayEvent]

-- | Folders of any name and any day, with any kind of event or none.
genAnyFolders :: Gen [PicDir]
genAnyFolders = listOf $
  plainFolder . TS.fromText
    <$> arbitrary
    <*> (ModifiedJulianDay <$> arbitrary)
    <*> oneof [pure Nothing, Just <$> arbitraryBoundedEnum]

-- | A search for the folders of a kind of event, or for the others.
genKindSearch :: Gen Atom
genKindSearch =
  oneof [EventKind <$> elements kindOps, Not . EventKind <$> elements kindOps]

-- | The library of the given folders; of two with one name, the last.
libraryOf :: [PicDir] -> Repository
libraryOf folders = mkRepository $ Map.fromList [ (pdName d, d) | d <- folders ]

-- | Each item of a list with the ones before and after it.
withNeighbours :: [a] -> [(a, (Maybe a, Maybe a))]
withNeighbours xs =
  zip xs $ zip (Nothing : map Just xs) (map Just (drop 1 xs) ++ [Nothing])

-- | The names of the given folders (by name) in the order in which
-- the views of the folders show them (see 'Handler.List.foldersPage').
listed :: RepoDirs -> [ShortText]
listed = map pdName . concatMap yearFolders .
         groupFolders pdDate (const False) . Map.elems

-- | Each folder of a library has for neighbours the ones next to it in
-- the list of the folders that its search finds, as the views of the
-- folders show it, with the folder itself in the list if the search
-- doesn't find it.
stepsAsListed :: Gen Atom -> Gen [PicDir] -> Property
stepsAsListed genSearch genFolders =
  forAll genFolders $ \folders -> forAll genSearch $ \search ->
    let repo = libraryOf folders
        listedWith dir = listed . Map.insert (pdName dir) dir $
                         buildFolderMap search repo
    in conjoin
         [ Just (folderNeighbours repo search dir) ===
             lookup (pdName dir) (withNeighbours (listedWith dir))
         | dir <- Map.elems (repoDirs repo) ]

spec :: Spec
spec = parallel $ do
  neighboursSpec
  -- Some tests of folder events scan folders of many pictures; none
  -- needs their previews.
  withAppWithoutPreviews eventSpec
  withApp pageSpec

neighboursSpec :: Spec
neighboursSpec =
  describe "the folders before and after a folder" $ do
    prop "are the ones next to it in the list of its search, for folders that share days" $
      stepsAsListed genKindSearch genNearFolders
    prop "are the ones next to it in the list of its search, for any folders" $
      stepsAsListed genKindSearch genAnyFolders
    -- What a page without a search steps by.
    prop "are the ones next to it in the list of all the folders, for the search for everything" $
      stepsAsListed (pure ConstTrue) (oneof [genNearFolders, genAnyFolders])

eventSpec :: SpecWith (TestApp App)
eventSpec =
  describe "folder events" $ do
    forM_ [ ("occasion" :: Text, "Occasion" :: Text)
          , ("anniversary", "Anniversary"), ("birthday", "Birthday")
          , ("work-trip", "Work trip"), ("getaway", "Getaway")
          , ("vacation", "Vacation") ] $
      \(kind, label) -> it ("shows " <> unpack kind <> " events") $ do
        dir <- addEventFolder "2020-02-02-event" $
               "name: The event\nkind: " <> encodeUtf8 kind <> "\npeople: [Zoe, Bob]\n"
        login
        get $ FolderDetailsR "2020-02-02-event"
        statusIs 200
        bodyContains (unpack label <> ":")
        bodyContains "<span>The event</span>"
        -- The people are plain names: no search is by them.
        bodyContains "Zoe, Bob"
        htmlCount "a[href*=Zoe]" 0
        bodyContains "This event is declared in"
        bodyContains (dir </> "corydalis.yaml")
        -- The kind and the event's name find the folder, but not
        -- another kind, nor the person as the event.
        let found params n = do
              checkRouteIsWithParams ListFoldersR params 200
              htmlCount "tr[data-name=2020-02-02-event]" n
            otherKind = if kind == "birthday" then "getaway" else "birthday"
        found [("q", "kind:" <> kind <> " event=\"The event\"")] 1
        found [("q", "kind:" <> otherKind <> " event=\"The event\"")] 0
        found [("q", "kind:" <> kind <> " event=Zoe")] 0
    it "names an unnamed event after the folder" $ do
      _ <- addEventFolder "2020-02-02-event" "kind: birthday\n"
      login
      get $ FolderDetailsR "2020-02-02-event"
      statusIs 200
      bodyContains "Birthday:"
      -- The whole span, as the folder name is in other spans too.
      bodyContains "<span>2020-02-02-event</span>"
    it "shows a day-to-day folder, and the file saying so, not what it looks like" $ do
      dir <- addEventFolderWith "2020-02-02-event" manyFiles "kind: day-to-day\n"
      shouldLookLikeEvent "2020-02-02-event"
      login
      get $ FolderDetailsR "2020-02-02-event"
      statusIs 200
      bodyContains "This folder is day-to-day, not an event."
      bodyContains "This is declared in"
      bodyContains (dir </> "corydalis.yaml")
      bodyNotContains "looks like"
    it "shows events without people" $ do
      _ <- addEventFolder "2020-02-02-event" "name: Alone\nkind: occasion\n"
      login
      get $ FolderDetailsR "2020-02-02-event"
      statusIs 200
      bodyContains "No people annotated for this event."
    it "says what an undeclared folder looks like, and why" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [ exifImage config "many-pictures" ("pic-" <> tshow i) id
                   | i <- [1 .. hintMinPics] ]
      login
      get $ FolderDetailsR "many-pictures"
      statusIs 200
      bodyContains "No event is declared for this folder."
      bodyContains "looks like an occasion"
      bodyContains (show hintMinPics <> " pictures")
    forM_ [ (5 :: Int, "looks like a getaway" :: String)
          , (10, "looks like a vacation") ] $ \(lastDay, text) ->
      it ("says when an undeclared folder " <> text) $ do
        config <- ctxConfig . appContext <$> getTestYesod
        let dated day e = e { exifCreateDate = Just (exifDate 2020 6 day) }
        injectImages [ exifImage config "dated" "first" (dated 1)
                     , exifImage config "dated" "last" (dated lastDay) ]
        login
        get $ FolderDetailsR "dated"
        statusIs 200
        bodyContains "No event is declared for this folder."
        bodyContains text
    it "shows the declared event, not what the folder looks like" $ do
      _ <- addEventFolderWith "2020-04-04-party" manyFiles "name: Party\nkind: birthday\n"
      shouldLookLikeEvent "2020-04-04-party"
      login
      get $ FolderDetailsR "2020-04-04-party"
      statusIs 200
      bodyContains "Birthday:"
      bodyNotContains "No event is declared"
      bodyNotContains "looks like"
    forM_ [ ("2020-09-09-hinted", Nothing, "Declare it")
          , ("2020-09-10-plain", Nothing, "Declare an event")
          , ("2020-09-11-party", Just "kind: birthday\n", "Change it")
          , ("2020-09-12-day", Just "kind: day-to-day\n", "Change it" :: Text) ] $
      \(name, yaml, text) -> it ("links to the event page: " <> unpack text) $ do
        -- Declared folders look like events too, so that the text
        -- depends on the file first.
        let files = if name == "2020-09-10-plain" then ["a.jpg"] else manyFiles
        _ <- maybe (addScannedFolder name files) (addEventFolderWith name files) yaml
        login
        get $ FolderDetailsR name
        statusIs 200
        bodyContains ("/curate/events/" <> unpack (TS.toText name) <> "\">" <> unpack text <> "</a>")
    it "says that an ordinary folder is no event" $ do
      _ <- addScannedFolder "2020-03-03-day" ["a.jpg"]
      login
      get $ FolderDetailsR "2020-03-03-day"
      statusIs 200
      bodyContains "This folder is not associated with an event."

pageSpec :: SpecWith (TestApp App)
pageSpec = do
  describe "the previous and next buttons" $ do
    -- Folders whose names aren't in the order of their dates, and one
    -- dated by its name alone; Ann is in all but "d".
    let addFolders = do
          config <- ctxConfig . appContext <$> getTestYesod
          injectImages
            [ taken config "c" "1" 10 9 (withPerson "Ann")
            , taken config "a" "1" 11 9 (withPerson "Ann")
            , taken config "d" "1" 12 9 id
            , taken config "b" "1" 13 9 (withPerson "Ann")
            , exifImage config "x-2024-07-12" "1" (withPerson "Ann")
              -- On one day, the earlier picture in the later name.
            , taken config "z" "1" 14 8 (withPerson "Ann")
            , taken config "y" "1" 14 10 (withPerson "Ann") ]
        buttons = ".page-head .btn-group"
        leadTo = prevNextLeadTo buttons
    it "step through all the folders by date, without a search" $ do
      addFolders
      login
      -- By name, "a" is the first folder, and "c" is after "b".
      checkRoute $ FolderR "c"
      leadTo Nothing (Just "/folder/a")
      -- Folders of the same day by name.
      checkRoute $ FolderR "y"
      leadTo (Just "/folder/b") (Just "/folder/z")
      checkRoute $ FolderR "z"
      leadTo (Just "/folder/y") Nothing
      -- The folder dated by its name comes at its day, after "d" of
      -- the same day.
      checkRoute $ FolderR "x-2024-07-12"
      leadTo (Just "/folder/d") (Just "/folder/b")
      -- The same view of the others.
      checkRoute $ FolderDetailsR "d"
      leadTo (Just "/folder/a/details") (Just "/folder/x-2024-07-12/details")
    it "step the same way from the views of the folders, keeping their search for everything" $ do
      addFolders
      login
      -- Without a search, the views link a folder with the search for
      -- everything, which its page's links keep.
      checkRoute BrowseFoldersR
      htmlCount "a.tile-link[href$=/folder/b?q]" 1
      checkRouteIsWithParams (FolderR "b") [("q", "")] 200
      leadTo (Just "/folder/x-2024-07-12?q") (Just "/folder/y?q")
    it "step through the folders that the search finds, by date, keeping the search" $ do
      addFolders
      login
      let withAnn route = checkRouteIsWithParams route [("q", "person=Ann")] 200
      withAnn (FolderR "c")
      leadTo Nothing (Just "/folder/a?q=person%3DAnn")
      -- Past "d", which the search doesn't find, to the folder of the
      -- same day that it finds.
      withAnn (FolderR "a")
      leadTo (Just "/folder/c?q=person%3DAnn") (Just "/folder/x-2024-07-12?q=person%3DAnn")
      -- The same view of the others.
      withAnn (FolderListR "b")
      leadTo (Just "/folder/x-2024-07-12/list?q=person%3DAnn")
             (Just "/folder/y/list?q=person%3DAnn")
      -- Folders of the same day by name, as in the views of the
      -- folders.
      withAnn (FolderR "y")
      leadTo (Just "/folder/b?q=person%3DAnn") (Just "/folder/z?q=person%3DAnn")
      withAnn (FolderR "z")
      leadTo (Just "/folder/y?q=person%3DAnn") Nothing
      -- The folder dated by its name comes at its day.
      withAnn (FolderR "x-2024-07-12")
      leadTo (Just "/folder/a?q=person%3DAnn") (Just "/folder/b?q=person%3DAnn")
      -- From a folder that the search doesn't find, to its neighbours.
      withAnn (FolderDetailsR "d")
      leadTo (Just "/folder/a/details?q=person%3DAnn")
             (Just "/folder/x-2024-07-12/details?q=person%3DAnn")
    it "step through the folders of a search that finds folders, not pictures" $ do
      addFolders
      forM_ ["c", "b"] $ \name ->
        changeFolder name $ \dir -> dir { pdEvent = declaredEvent VacationEvent }
      login
      checkRouteIsWithParams (FolderR "c") [("q", "kind:vacation")] 200
      leadTo Nothing (Just "/folder/b?q=kind%3Avacation")
      checkRouteIsWithParams (FolderR "b") [("q", "kind:vacation")] 200
      leadTo (Just "/folder/c?q=kind%3Avacation") Nothing
  forM_ folderViews $ \(view, route) ->
    it ("doesn't find the " <> view <> " of a folder that doesn't exist") $ do
      login
      checkNotFound $ route "foo"
  it "shows the full storage paths to logged in users" $ do
    dir <- addScannedFolder "2020-01-01-trip" ["a.jpg"]
    login
    get $ FolderDetailsR "2020-01-01-trip"
    statusIs 200
    bodyContains dir
  it "shows anonymous users only the relative path of a folder's file" $
    forM_ [ ("2020-05-05-party", "name: Party\n", "This event is declared in")
          , ("2020-05-06-day", "kind: day-to-day\n", "This is declared in" :: Text) ] $
      \(name, yaml, intro) -> do
        dir <- addEventFolder name yaml
        page <- runAnonymousHandler [] (getFolderDetailsR name)
        let body = either (const "") (toStrict . renderHtml) page
        liftIO $ do
          body `shouldSatisfy` isInfixOf intro
          body `shouldSatisfy` isInfixOf ("output: 2020/" <> TS.toText name <> "/corydalis.yaml")
          body `shouldNotSatisfy` isInfixOf (pack dir)
  it "shows relative storage paths to anonymous users" $ do
    dir <- addScannedFolder "2020-01-01-trip" ["a.jpg"]
    access <- runHandler hasAccessToStoragePaths
    liftIO $ access `shouldBe` False
    showPath <- runHandler getStoragePathRenderer
    liftIO $ showPath dir `shouldBe` "output: 2020/2020-01-01-trip"
  describe "the head of a folder's page" $ do
    forM_ folderViews $ \(view, route) ->
      it ("has the name, the summary and the tabs in the " <> view) $ do
        addTrip
        login
        checkRoute $ route "trip"
        htmlAllContain ".page-head h1" "trip"
        htmlAnyContain ".summary" "July 11–14, 2024"
        htmlAnyContain ".summary" "(4 days)"
        htmlAnyContain ".summary" "6 pictures"
        htmlAnyContain ".summary" "2 sub-folders"
        htmlCount ".toolbar .nav-link" 3
        htmlCount ".toolbar .nav-link.active[aria-current=page]" 1
        htmlCount ".toolbar .nav-link[href$=/folder/trip]" 1
        htmlCount ".toolbar .nav-link[href$=/folder/trip/list]" 1
        htmlCount ".toolbar .nav-link[href$=/folder/trip/details]" 1
        -- No warning without untracked files.
        htmlCount ".summary .badge" 0
        htmlCount ".toolbar .badge" 0
    it "shows the day of a folder dated by its name alone" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [ exifImage config "2024-07-11 Scans" "1" id ]
      login
      checkRoute $ FolderR "2024-07-11 Scans"
      htmlAnyContain ".summary" "Thursday, July 11, 2024"
      htmlNoneContain ".summary" "days"
    it "marks the tab of the view shown" $ do
      addTrip
      login
      checkRoute $ FolderR "trip"
      htmlAllContain ".toolbar .nav-link.active" "Grid"
      checkRoute $ FolderListR "trip"
      htmlAllContain ".toolbar .nav-link.active" "List"
      checkRoute $ FolderDetailsR "trip"
      htmlAllContain ".toolbar .nav-link.active" "Details"
    it "links the places and the people to their searches, the most frequent first" $ do
      addTrip
      login
      checkRoute $ FolderR "trip"
      htmlCount ".summary a[href$=/search?q=city%3DStrelsau]" 1
      htmlCount ".summary a[href$=/search?q=city%3DZenda]" 1
      htmlCount ".summary a[href$=/search?q=country%3DRuritania]" 1
      htmlCount ".summary a[href$=/search?q=person%3DRudolf]" 1
      -- Three pictures are from Zenda, two from Strelsau.
      bodyContains "Zenda</a>, <a"
      -- The details have the people as buttons.
      checkRoute $ FolderDetailsR "trip"
      htmlCount "a.btn[href$=/search?q=person%3DRudolf]" 1
      htmlCount ".summary .more-names" 0
    it "counts the places beyond the first few" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [ taken config "tour" (tshow n) 11 n (inCity ("City " <> tshow n))
                   | n <- [1 .. 7] ]
      login
      checkRoute $ FolderR "tour"
      htmlCount ".summary a[href*=/search?q=city%3D]" 5
      htmlAllContain ".summary .more-names" "and 2 more"
      htmlCount ".summary .more-names[title=City 6, City 7]" 1
      -- Also for who can't point at it.
      htmlAllContain ".summary .more-names .visually-hidden" "City 6, City 7"
    forM_ [(28, "3 others"), (26, "1 other" :: Text)] $ \(number, rest) ->
      it ("lists only the first few of many more places, and counts the others: "
          <> unpack rest) $ do
        config <- ctxConfig . appContext <$> getTestYesod
        -- Zero-padded, so that the order of the names is that of the
        -- numbers.
        let city n = "City " <> (if n < 10 then "0" else "") <> tshow (n :: Int)
        injectImages [ taken config "many" (tshow n) (11 + n `div` 24) (n `mod` 24)
                         (inCity (city n))
                     | n <- [1 .. number] ]
        login
        checkRoute $ FolderR "many"
        htmlCount ".summary a[href*=/search?q=city%3D]" 5
        htmlAllContain ".summary .more-names" ("and " <> show (number - 5) <> " more")
        -- Of the others, 20 are named.
        let others = intercalate ", " (map city [6 .. 25]) <> " and " <> rest
        htmlCount (".summary .more-names[title=" <> others <> "]") 1
        htmlAllContain ".summary .more-names .visually-hidden" (unpack others)
    it "says the kind of an event, and nothing for another folder" $ do
      addTrip
      addPlain
      login
      -- Its pictures span four days: it looks like a getaway.
      checkRoute $ FolderR "trip"
      htmlAnyContain ".summary" "Getaway"
      -- What it declares comes first.
      changeFolder "trip" $ \dir -> dir { pdEvent = declaredEvent BirthdayEvent }
      checkRoute $ FolderR "trip"
      htmlAnyContain ".summary" "Birthday"
      htmlNoneContain ".summary" "Getaway"
      changeFolder "trip" $ \dir -> dir { pdEvent = declaredDayToDay }
      checkRoute $ FolderR "trip"
      htmlNoneContain ".summary" "Getaway"
      htmlNoneContain ".summary" "Day-to-day"
      checkRoute $ FolderR "plain"
      htmlNoneContain ".summary" "Getaway"
      htmlNoneContain ".summary" "Occasion"
      htmlNoneContain ".summary" "sub-folder"
    it "names a declared event after its kind, unless named after the folder" $ do
      addTrip
      login
      changeFolder "trip" $ \dir -> dir { pdEvent = declaredEvent BirthdayEvent }
      checkRoute $ FolderR "trip"
      htmlAnyContain ".summary" "Birthday: An outing"
      -- A file that sets no name names the event after the folder.
      changeFolder "trip" $ \dir ->
        dir { pdEvent = Tagged "/pictures/trip/corydalis.yaml"
                          Event { eventKind = BirthdayEvent, eventName = "trip"
                                , eventPeople = [] } }
      checkRoute $ FolderR "trip"
      htmlAnyContain ".summary" "Birthday"
      htmlNoneContain ".summary" "Birthday:"
    it "has no places or people for a folder that knows none, but has its day" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [ exifImage config "bare" "a" id ]
      login
      checkRoute $ FolderR "bare"
      htmlAnyContain ".summary" "1 picture"
      -- A guess from its file's time, which is zero here.
      htmlAnyContain ".summary" "Thursday, January 1, 1970"
      htmlCount ".summary .fa-location-dot" 0
      htmlCount ".summary .fa-user-group" 0
    it "warns about untracked files, but not about the file saying what the folder is" $ do
      addTrip
      addPlain
      changeFolder "trip" $ \dir ->
        dir { pdEvent = declaredEvent GenericEvent
            , pdUntracked = map untrackedFile ["corydalis.yaml", "notes.txt", "route.gpx"] }
      changeFolder "plain" $ \dir ->
        dir { pdEvent = declaredDayToDay, pdUntracked = [untrackedFile "corydalis.yaml"] }
      login
      checkRoute $ FolderR "trip"
      -- The warning leads to the details, without making them the
      -- view remembered.
      htmlAllContain ".summary a.badge[href*=/folder/trip/details?][href$=keep-view=1#untracked]"
        "2 untracked files"
      htmlCount ".toolbar a[href*=keep-view]" 0
      htmlAllContain ".toolbar .nav-link .badge" "2"
      htmlCount ".toolbar .nav-link[href$=/folder/trip/details] .badge[title=2 untracked files]" 1
      checkRoute $ FolderDetailsR "trip"
      htmlCount "#untracked li" 2
      htmlAnyContain "#untracked li" "notes.txt"
      bodyContains (quotedPathHtml "notes.txt")
      htmlNoneContain "#untracked li" "corydalis.yaml"
      checkRoute $ FolderDetailsR "plain"
      htmlCount ".summary .badge" 0
      htmlCount "#untracked" 0
    it "leads to the neighbours in the same view" $ do
      addTrip
      addPlain
      login
      checkRoute $ FolderListR "plain"
      htmlCount ".page-head a[href$=/folder/trip/list]" 1
      checkRoute $ FolderDetailsR "trip"
      htmlCount ".page-head a[href$=/folder/plain/details]" 1
  describe "the grid of a folder" $ do
    it "shows the pictures sub-folder by sub-folder, the top level first, then by name" $ do
      addTrip
      login
      checkRoute $ FolderR "trip"
      htmlCount "#folder-grid section" 3
      htmlCount "#folder-grid .group-head" 3
      htmlAllContain "#sub-1 .group-name" "Top level"
      htmlAllContain "#sub-2 .group-name" "coast"
      htmlAllContain "#sub-3 .group-name" "hills"
      forM_ ["#sub-1", "#sub-2", "#sub-3"] $ \sub ->
        htmlCount (sub <> " a.grid-item") 2
      -- What a header says: the days, the places and the number.
      htmlAllContain "#sub-1 .group-meta" "July 11–14 · Zenda · 2 pictures"
      htmlAllContain "#sub-2 .group-meta" "July 12–13 · Strelsau, Zenda · 2 pictures"
      htmlAllContain "#sub-3 .group-meta" "July 11–12 · Strelsau · 2 pictures"
      -- The pictures lead to the viewer.
      htmlCount "#sub-3 a.grid-item[href$=/view/trip/hills/h1]" 1
      htmlCount "#sub-3 a.grid-item[href$=/view/trip/hills/h2]" 1
    it "has a menu of the sub-folders, and starts the slideshow at the first picture" $ do
      addTrip
      login
      checkRoute $ FolderR "trip"
      htmlCount ".jump-menu a" 3
      htmlAllContain ".jump-menu a[href=#sub-1]" "Top level"
      htmlAllContain ".jump-menu a[href=#sub-2]" "coast"
      htmlAllContain ".jump-menu a[href=#sub-3]" "hills"
      htmlCount "a.slideshow[href$=/view/trip/arrival]" 1
    it "says nothing about days for pictures without a date" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [ taken config "mixed" "dated" 11 8 id
                   , exifImage config "mixed" "scans/undated" id ]
      login
      checkRoute $ FolderR "mixed"
      htmlAllContain "#sub-1 .group-name" "Top level"
      htmlAllContain "#sub-2 .group-name" "scans"
      htmlAllContain "#sub-2 .group-meta" "1 picture"
      htmlNoneContain "#sub-2 .group-meta" "·"
      -- The slideshow goes in the viewer's order, by date: the
      -- picture without one first.
      htmlCount "a.slideshow[href$=/view/mixed/scans/undated]" 1
    it "shows a folder without sub-folders as one grid, without headers or a menu" $ do
      addPlain
      login
      checkRoute $ FolderR "plain"
      htmlCount "#folder-grid section" 1
      htmlCount "#folder-grid a.grid-item" 2
      htmlCount ".group-head" 0
      htmlCount ".jump-menu" 0
    it "names the only sub-folder of a folder whose pictures are all in it" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [ taken config "nested" "jpg/a" 11 8 id, taken config "nested" "jpg/b" 11 9 id ]
      login
      checkRoute $ FolderR "nested"
      htmlAllContain ".group-head .group-name" "jpg"
      htmlAnyContain ".summary" "1 sub-folder"
      htmlCount ".jump-menu" 0
    it "says so for a folder without pictures" $ do
      addPlain
      changeFolder "plain" $ \dir -> dir { pdImages = Map.empty }
      login
      forM_ [FolderR, FolderListR] $ \route -> do
        checkRoute $ route "plain"
        bodyContains "This folder has no pictures."
        htmlCount "button.slideshow[disabled]" 1
        htmlCount "#page-keys [data-shortcut=v][data-unavailable]" 1
        htmlCount "a.slideshow" 0
    it "shows composite images, not their hidden components" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      let dir = compositeFolder config
                  [[("d_01.nef", 10), ("d_02.nef", 10), ("d_03.nef", 10)]]
                  [[("d_01-03.jpg", 50)]]
      injectImages (toList (pdImages dir))
      login
      checkRoute $ FolderR "f"
      htmlCount "#folder-grid a.grid-item" 1
      htmlCount "#folder-grid a.grid-item[href$=/view/f/d_01-03]" 1
      htmlAnyContain ".summary" "4 pictures"
      -- The size the browser guesses for the grid counts the pictures
      -- shown.
      bodyContains "<section id=\"sub-1\" style=\"--pictures: 1\">"
      -- The list has them all.
      checkRoute $ FolderListR "f"
      htmlCount "table#imagelist tbody tr" 4
  describe "a folder reached with a search" $ do
    it "shows all the pictures, and keeps the search for all of them" $ do
      addTrip
      login
      checkRouteIsWithParams (FolderR "trip") [("q", "person=Rudolf")] 200
      htmlCount "#folder-grid a.grid-item" 6
      htmlCount "a.grid-item[href$=/view/trip/hills/h1?q=person%3DRudolf]" 1
      htmlCount "a.grid-item[href$=/view/trip/hills/h2?q=person%3DRudolf]" 1
      htmlCount "a.grid-item[href$=?q=person%3DRudolf]" 6
      -- The slideshow starts at a picture that the search doesn't find.
      htmlCount "a.slideshow[href$=/view/trip/arrival?q=person%3DRudolf]" 1
      -- The tabs keep it.
      htmlCount ".toolbar .nav-link[href$=/folder/trip/list?q=person%3DRudolf]" 1
      -- The viewer shows a picture that the search doesn't find too.
      checkRouteIsWithParams (ViewR "trip" "hills/h1") [("q", "person=Rudolf")] 200
      checkRouteIsWithParams (ViewR "trip" "hills/h2") [("q", "person=Rudolf")] 200
    it "writes its links from the search as it was read, not as the address had it" $ do
      addTrip
      login
      -- The search for Rudolf, and for Rudolf again.
      checkRouteIsWithParams (FolderR "trip")
        [("q", "Person=Rudolf AND (person=Rudolf)")] 200
      htmlCount "a.grid-item[href$=/view/trip/hills/h1?q=person%3DRudolf]" 1
      htmlCount ".toolbar .nav-link[href$=/folder/trip/list?q=person%3DRudolf]" 1
    it "does the same in the list" $ do
      addTrip
      login
      checkRouteIsWithParams (FolderListR "trip") [("q", "person=Rudolf")] 200
      htmlCount "table#imagelist tbody tr" 6
      htmlCount "table#imagelist a[href$=/view/trip/hills/h1?q=person%3DRudolf]" 1
      htmlCount "table#imagelist a[href$=/view/trip/hills/h2?q=person%3DRudolf]" 1
      -- The name of a picture leads to its page the same way.
      htmlCount "table#imagelist a[href$=/folder/trip/images/hills/h1?q=person%3DRudolf]" 1
      htmlCount "table#imagelist a[href$=/folder/trip/images/hills/h2?q=person%3DRudolf]" 1
      htmlCount "table#imagelist a[href$=?q=person%3DRudolf]" 12
    it "keeps the search for a hidden component of a composite image" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      let dir = compositeFolder config
                  [[("d_01.nef", 10), ("d_02.nef", 10)]]
                  [[("d_01-02.jpg", 50)]]
      injectImages (toList (pdImages dir))
      login
      checkRouteIsWithParams (FolderListR "f") [("q", "folder=f")] 200
      htmlCount "table#imagelist a[href$=/view/f/d_01?q=folder%3Df]" 1
      checkRouteIsWithParams (ViewR "f" "d_01") [("q", "folder=f")] 200
    it "refuses a search that is not valid" $ do
      addTrip
      login
      checkRouteIsWithParams (FolderR "trip") [("q", "no-such-field:x")] 400
  describe "the list of a folder" $ do
    it "has a row per picture, with its sub-folder" $ do
      addTrip
      login
      checkRoute $ FolderListR "trip"
      htmlCount "table#imagelist.sortable.dtable tbody tr" 6
      htmlAnyContain "table#imagelist th" "Sub-folder"
      htmlCount "tr[data-sub=sub-1]" 2
      htmlCount "tr[data-sub=sub-2]" 2
      htmlCount "tr[data-sub=sub-3]" 2
      -- The sub-folders sort in the grid's order, by their places in
      -- it, and are grouped by their names.
      htmlAllContain "tr[data-sub=sub-1] td[data-sort=1]" "Top level"
      htmlAllContain "tr[data-sub=sub-2] td[data-sort=2]" "coast"
      htmlAllContain "tr[data-sub=sub-3] td[data-sort=3]" "hills"
      htmlCount "td[data-sort]" 6
      -- The name without the sub-folder, leading to the image's page,
      -- and the picture leading to the viewer.
      htmlAllContain "td[data-text=h1] a[href$=/folder/trip/images/hills/h1][title=hills/h1]" "h1"
      htmlCount "tr[data-sub=sub-3] td a[href$=/view/trip/hills/h1] img[loading=lazy][alt=h1]" 1
      -- Each picture's thumbnail.
      config <- ctxConfig . appContext <$> getTestYesod
      htmlCount ("table#imagelist img[src$=?res=" <> tshow (cfgThumbnailSize config) <> "]") 6
      -- When it was taken, as the table sorts it.
      htmlCount "td[data-text=2024-07-12 09:00:00]" 1
      -- Sorted by sub-folder, then date, then name; the table's script
      -- groups by the first.
      bodyContains "data-sortlist=\"[[2,0],[3,0],[1,0]]\""
      htmlCount ".jump-menu a" 3
      htmlAllContain ".jump-menu a[href=#sub-2]" "coast"
    it "has no column of sub-folders for a folder without them" $ do
      addPlain
      login
      checkRoute $ FolderListR "plain"
      htmlCount "table#imagelist tbody tr" 2
      htmlNoneContain "table#imagelist th" "Sub-folder"
      bodyContains "data-sortlist=\"[[2,0],[1,0]]\""
      htmlCount ".jump-menu" 0
    it "shows how a picture was taken" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages
        [ taken config "shots" "a" 11 8 $ \e ->
            e { exifSSpeedDesc = Just (mkSym "1/250"), exifAperture = Just 2.8
              , exifISO = Just 400, exifFocalLength = Just 50
              , exifCamera = Just (mkSym "A camera") }
        , exifImage config "shots" "b" $ \e ->
            e { exifFocalLength = Just 35, exifISO = Just 100 }
        ]
      login
      checkRoute $ FolderListR "shots"
      -- The markup, as the needles of htmlAnyContain are escaped.
      bodyContains "<td class=\"wide text-nowrap\">1/250s · <i>f</i>/2.8 · ISO 400</td>"
      htmlAllContain "td[data-text=50]" "50 mm"
      htmlAnyContain "td a" "A camera"
      -- On a narrow screen, under the name.
      htmlAnyContain "td .sub" "July 11, 2024"
      htmlAnyContain "td .sub" "A camera"
      htmlAnyContain "td .sub" "1/250s"
      -- A picture without a date sorts last, whatever the direction,
      -- and its line under the name starts with what is known.
      htmlCount "td[data-text=]" 1
      htmlAllContain "td[data-text=b] .sub" "ISO 100"
      htmlNoneContain "td[data-text=b] .sub" "·"
      -- The status, also for who can't see its icon.
      htmlCount "td span[role=img][aria-label]" 2
    it "has a column of ratings only if a picture is rated" $ do
      addPlain
      login
      checkRoute $ FolderListR "plain"
      htmlNoneContain "table#imagelist th" "Rating"
      htmlCount ".stars" 0
      config <- ctxConfig . appContext <$> getTestYesod
      injectImages [ taken config "plain" "c" 11 10 $ \e -> e { exifRating = Just 3 } ]
      checkRoute $ FolderListR "plain"
      htmlAnyContain "table#imagelist th" "Rating"
      htmlCount ".stars" 1
      htmlAllContain "td[data-text=3] .stars[aria-label=3 stars]" "★★★"
      htmlCount "td[data-text=0]" 2
  describe "the view of a folder that links lead to" $ do
    let -- The page of a route has this many links to the given view
        -- of the folder @trip@ (the grid, for no view).
        leads :: Route App -> Text -> Int -> YesodExample App ()
        leads route view number = do
          checkRoute route
          htmlCount ("a[href*=/folder/trip" <> view <> "?q]") number
        linkingPages = [BrowseFoldersR, ListFoldersR]
    it "is the grid at first" $ do
      addTrip
      login
      forM_ linkingPages $ \route -> do
        leads route "" 1
        leads route "/list" 0
        leads route "/details" 0
    it "is the one shown last, for the links of the folders list" $ do
      addTrip
      login
      checkRoute $ FolderListR "trip"
      forM_ linkingPages $ \route -> do
        leads route "/list" 1
        leads route "" 0
      checkRoute $ FolderDetailsR "trip"
      forM_ linkingPages $ \route ->
        leads route "/details" 1
      checkRoute $ FolderR "trip"
      forM_ linkingPages $ \route -> do
        leads route "" 1
        leads route "/details" 0
    it "is the one shown last, for the other links to a folder" $ do
      addTrip
      login
      checkRoute $ FolderListR "trip"
      -- The list of the images of a search (here, the one for all
      -- the pictures, which its links keep), the page of an image (in
      -- its text, in the path at the top, and with the key that goes
      -- up; two other keys lead to one view each), and the viewer.
      checkRoute ListImagesR
      htmlCount "table#imagelist a[href$=/folder/trip/list?q]" 6
      checkRoute $ ImageR "trip" "hills/h1"
      htmlCount "a[href$=/folder/trip/list]" 4
      htmlCount "a[href$=/folder/trip]" 1
      checkRoute $ ImageInfoR "trip" "hills/h1"
      bodyContains "/folder/trip/list?"
      -- The folder's event page.
      checkRoute $ CurateFolderEventR "trip"
      htmlCount "a[href$=/folder/trip/list]" 1
      htmlCount "a[href$=/folder/trip]" 0
    it "is the view of another folder too" $ do
      addTrip
      addPlain
      login
      checkRoute $ FolderDetailsR "plain"
      leads BrowseFoldersR "/details" 1
    it "ignores a cookie it doesn't understand" $ do
      addTrip
      login
      -- A cookie set this way is one that the server gets.
      testSetCookie $ folderViewCookie False FolderList
      leads BrowseFoldersR "/list" 1
      testSetCookie $ (folderViewCookie False FolderList) { setCookieValue = "slides" }
      leads BrowseFoldersR "" 1
      leads BrowseFoldersR "/list" 0
    it "is not the details after following the warning for untracked files" $ do
      addTrip
      login
      checkRoute $ FolderListR "trip"
      checkRouteIsWithParams (FolderDetailsR "trip") [(keepViewParam, "1")] 200
      -- The page's own links don't keep the parameter.
      htmlCount "a[href*=keep-view]" 0
      leads BrowseFoldersR "/list" 1
      leads BrowseFoldersR "/details" 0

