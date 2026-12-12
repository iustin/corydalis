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

module Handler.EventsSpec (spec) where

import           Data.Aeson                    (Value (..), eitherDecode,
                                                withObject, (.:))
import qualified Data.Aeson.KeyMap             as KeyMap
import           Data.Aeson.Types              (parseEither)
import qualified Data.Map.Strict               as Map
import qualified Data.Set                      as Set
import qualified Data.Text                     as Text
import           Data.Text.Arbitrary           ()
import qualified Data.Text.Short               as TS
import qualified Data.YAML                     as HSY
import           Test.QuickCheck               (elements, forAll, property)
import           Network.Wai.Test               (simpleBody)
import           Data.Time                     (LocalTime (..), TimeOfDay (..),
                                                ZonedTime (..), midnight, utc)
import           Text.Blaze.Html.Renderer.Text (renderHtml)
import           Text.HTML.DOM                 (parseLBS)
import           Text.XML.Cursor               (attribute, fromDocument)

import           Exif                          (Exif (..), ExifTime (..))
import           Handler.Events
import           Repository
import           Repository.Build              (hintMinPics)
import           Repository.Scan               (launchScanFileSystem, waitForScan)
import           System.Directory               (createDirectoryIfMissing)
import           TestImport

-- | A folder with the given number of pictures, without dates.
manyPics :: Config -> ShortText -> Int -> PicDir
manyPics config name n =
  picDirWith name [ exifImage config (TS.toText name) ("pic-" <> tshow i) id | i <- [1 .. n] ]

-- | A folder with two pictures, on the given days of June 2020: the
-- first at midnight, the last in the evening (so that the two differ
-- even on the same day).
datedPics :: Config -> ShortText -> Int -> Int -> PicDir
datedPics config name firstDay lastDay =
  picDirWith name [ exifImage config (TS.toText name) "first" (dated firstDay midnight)
                  , exifImage config (TS.toText name) "last" (dated lastDay evening) ]
  where
    evening = TimeOfDay 18 0 0
    dated day time e = e { exifCreateDate = Just (ExifTime (ZonedTime
                             (LocalTime (fromGregorian 2020 6 day) time) utc)) }

-- | A folder of the given year, with the given timestamp (day of
-- January).
yearDir :: ShortText -> Maybe Integer -> Maybe Int -> PicDir
yearDir name year day =
  (createTestPicDir name)
    { pdYear = year
    , pdTimestamp = (\d -> LocalTime (fromGregorian (fromMaybe 2000 year) 1 d) midnight) <$> day
    }

-- | Reads a @corydalis.yaml@ as the scan does.
readYaml :: Text -> Either String EventDecl
readYaml = first show . HSY.decode1Strict . encodeUtf8

-- | What the scan should read from a draft's file, for the folder
-- @folder@: the name and people without the spaces around them, the
-- name left out if empty or the folder's, and no empty people or
-- repeats.
expectedDecl :: EventDraft -> EventDecl
expectedDecl (EventDraft Nothing _ _) = DeclDayToDay
expectedDecl (EventDraft (Just kind) name people) =
  DeclEvent kind expectedName expectedPeople
  where
    stripped = Text.strip name
    expectedName = if Text.null stripped || stripped == "folder"
                     then Nothing else Just (TS.fromText stripped)
    expectedPeople = map TS.fromText . ordNub . filter (not . Text.null) $
                       map Text.strip people

-- | What the scan reads from a draft's file, for the folder @folder@.
readDraft :: EventDraft -> Either String EventDecl
readDraft = readYaml . draftYaml "folder"

-- | A folder with pictures of the given people (each name as many
-- times as given).
peoplePics :: Config -> ShortText -> [Text] -> PicDir
peoplePics config name people =
  picDirWith name [ exifImage config (TS.toText name) ("pic-" <> tshow i)
                      (\e -> e { exifPeople = Set.singleton (mkSym person) })
                  | (i, person) <- zip [1 :: Int ..] people ]

-- | Texts YAML could read as something else than themselves, as names
-- and people.
trickyTexts :: [Text]
trickyTexts =
  [ "Ann's 40th", "St. Moritz (2)", "Jean-Luc", "Z\252rich", "day-to-day", "birthday"
  , "yes", "No", "NULL", "y", "True", "false", "on", "~", "2020", "1e3", ".inf"
  , "a: b", "a, b", "[a]", "{a}", "a #b", "-a", "- a", "? a", "!a", "&a", "*a"
  , "|", ">", "%a", "@a", "`a", "'a'", "\"a\"", "a ", " a"
  , "e\x301", "a\"b\\c\nd\r\ne", "\x7f\x85\xFEFF\xFFFE\xFFFF\xFFFD", "a\x1f\x9f\xa0b"
  , "\x1F600 party", "\x1D49Cnn", "\xa0Trip\t", "\x2003Ann", "\x2028a\x2029"
  ]

party :: Event
party = Event { eventKind = BirthdayEvent, eventName = "Party", eventPeople = [] }

spec :: Spec
spec = parallel $ do
  withConfig $ do
    describe "suggestedFolders" $ do
      it "lists the folders that look like an event and declare nothing" $ \config -> do
        let hinted = manyPics config "hinted" hintMinPics
            plain = manyPics config "plain" 1
            tagged = (manyPics config "tagged" hintMinPics) { pdEvent = Tagged "/t/corydalis.yaml" party }
            daily = (manyPics config "daily" hintMinPics) { pdEvent = DayToDay "/d/corydalis.yaml" }
            repo = mkRepository (Map.fromList [ (pdName d, d) | d <- [hinted, plain, tagged, daily] ])
        map (first pdName) (suggestedFolders repo) `shouldBe` [("hinted", ManyPictures)]
      it "gives the hint of each folder" $ \config -> do
        let getaway = datedPics config "getaway" 1 5
            grand = datedPics config "grand" 1 10
            repo = mkRepository (Map.fromList [ (pdName d, d) | d <- [getaway, grand] ])
        map (first pdName) (suggestedFolders repo) `shouldMatchList`
          [("getaway", SeveralDays), ("grand", AWeekOrMore)]
    describe "declaredFolders" $
      it "lists the folders with a file, with its path" $ \config -> do
        let hinted = manyPics config "hinted" hintMinPics
            tagged = (createTestPicDir "tagged") { pdEvent = Tagged "/t/corydalis.yaml" party }
            daily = (createTestPicDir "daily") { pdEvent = DayToDay "/d/corydalis.yaml" }
            repo = mkRepository (Map.fromList [ (pdName d, d) | d <- [hinted, tagged, daily] ])
        map (first pdName) (declaredFolders repo) `shouldMatchList`
          [("tagged", "/t/corydalis.yaml"), ("daily", "/d/corydalis.yaml")]
    describe "peopleByCount" $
      it "lists the people of the pictures, the most frequent first" $ \config ->
        peopleByCount (peoplePics config "f" ["Bob", "Ann", "Cid", "Ann", "Cid", "Ann"])
          `shouldBe` ["Ann", "Cid", "Bob"]
    describe "folderDraft" $ do
      it "starts from what a folder looks like, named after it" $ \config -> do
        let dir = datedPics config "2020-06-01-lake-trip" 1 5
        folderDraft dir `shouldBe` EventDraft (Just GetawayEvent) "lake trip" []
        folderDraft (manyPics config "picnic" hintMinPics)
          `shouldBe` EventDraft (Just GenericEvent) "picnic" []
      it "makes a folder that looks like nothing an occasion" $ \config ->
        folderDraft (manyPics config "f" 1) `shouldBe` EventDraft (Just GenericEvent) "f" []
      it "prefills the people of the pictures" $ \config ->
        draftPeople (folderDraft (peoplePics config "f" ["Bob", "Ann", "Ann"]))
          `shouldBe` ["Ann", "Bob"]
      it "starts from what a folder's file declares" $ \config -> do
        let ev = Event { eventKind = WorkTripEvent, eventName = "Fair", eventPeople = ["Cid"] }
            dir = (peoplePics config "2020-01-01-fair" ["Ann"]) { pdEvent = Tagged "/f/corydalis.yaml" ev }
        folderDraft dir `shouldBe` EventDraft (Just WorkTripEvent) "Fair" ["Cid"]
      it "keeps the name and people to suggest for a day-to-day folder" $ \config -> do
        let dir = (peoplePics config "2020-01-01-home" ["Ann"]) { pdEvent = DayToDay "/f/corydalis.yaml" }
        folderDraft dir `shouldBe` EventDraft Nothing "home" ["Ann"]
    describe "yamlTarget" $ do
      let config c = c { cfgSourceDirs = ["/src"], cfgOutputDirs = ["/out"] }
      let dir = (createTestPicDir "f") { pdMainPath = "/out/f", pdSecPaths = ["/src/2020/f"] }
      it "keeps the file a folder has" $ \c ->
        yamlTarget (config c) ["/src/2020/f/corydalis.yaml"]
                   dir { pdEvent = DayToDay "/out/f/corydalis.yaml" }
          `shouldBe` "/out/f/corydalis.yaml"
      it "replaces a file the scan ignored, one in a source directory first" $ \c -> do
        yamlTarget (config c) ["/out/f/corydalis.yaml"] dir `shouldBe` "/out/f/corydalis.yaml"
        yamlTarget (config c) ["/out/f/corydalis.yaml", "/src/2020/f/corydalis.yaml"] dir
          `shouldBe` "/src/2020/f/corydalis.yaml"
      it "prefers a source directory for a new file" $ \c ->
        yamlTarget (config c) [] dir `shouldBe` "/src/2020/f/corydalis.yaml"
      it "uses the main directory if none is a source one" $ \c ->
        yamlTarget (config c) [] dir { pdSecPaths = ["/other/f"] }
          `shouldBe` "/out/f/corydalis.yaml"

    describe "yamlTrouble" $ do
      let dir ev errs = (createTestPicDir "f") { pdEvent = ev, pdEventErrors = errs }
          used = DayToDay "/out/f/corydalis.yaml"
          ignored = EventFileIgnored "/src/f/corydalis.yaml" "bad"
          unused = EventFileUnused "/src2/f/corydalis.yaml"
      it "finds nothing wrong with at most one file" $ \_ -> do
        yamlTrouble (dir Unreviewed []) `shouldBe` YamlTrouble [] [] False
        yamlTrouble (dir used []) `shouldBe` YamlTrouble [] [] False
        yamlTrouble (dir Unreviewed [ignored])
          `shouldBe` YamlTrouble [("/src/f/corydalis.yaml", "bad")] [] False
      it "finds more than one file, used, unused or ignored" $ \_ -> do
        ytConflict (yamlTrouble (dir used [ignored])) `shouldBe` True
        ytConflict (yamlTrouble (dir Unreviewed [ignored, ignored])) `shouldBe` True
        yamlTrouble (dir used [unused])
          `shouldBe` YamlTrouble [] ["/src2/f/corydalis.yaml"] True

    describe "folderDays" $
      it "counts the days of the pictures, the first and last included" $ \config -> do
        folderDays (createTestPicDir "none") `shouldBe` Nothing
        folderDays (datedPics config "one" 3 3) `shouldBe` Just 1
        folderDays (datedPics config "four" 1 4) `shouldBe` Just 4
    describe "folderDates" $
      it "gives the first and the last day of the pictures" $ \config -> do
        folderDates (createTestPicDir "none") `shouldBe` "unknown"
        folderDates (datedPics config "one" 3 3) `shouldBe` "2020-06-03"
        folderDates (datedPics config "two" 3 4) `shouldBe` "2020-06-03 to 2020-06-04"
        folderDates (datedPics config "four" 1 4) `shouldBe` "2020-06-01 to 2020-06-04"
    describe "personChoices" $
      it "lists the draft's people, checked, then the pictures' others" $ \config ->
        personChoices (EventDraft Nothing "" ["Cid", "Ann"])
                      (peoplePics config "f" ["Ann", "Bob", "Bob"])
          `shouldBe` [(1, "Cid", True), (2, "Ann", True), (3, "Bob", False)]

  describe "byYear" $ do
    it "groups by year, oldest first, unknown last, by date within a year" $ \_ -> do
      let dirs = [ yearDir "late-2020" (Just 2020) (Just 20)
                 , yearDir "nodate" Nothing Nothing
                 , yearDir "2021" (Just 2021) (Just 1)
                 , yearDir "early-2020" (Just 2020) (Just 2)
                 , yearDir "undated-2020" (Just 2020) Nothing ]
          grouped = byYear [ (d, ()) | d <- dirs ]
      map (second (map (pdName . fst))) grouped `shouldBe`
        [ (Just 2020, ["early-2020", "late-2020", "undated-2020"])
        , (Just 2021, ["2021"])
        , (Nothing, ["nodate"]) ]
    it "orders folders of the same date by name" $ \_ -> do
      let dirs = [ yearDir "b" (Just 2020) (Just 1), yearDir "a" (Just 2020) (Just 1) ]
      map (second (map (pdName . fst))) (byYear [ (d, ()) | d <- dirs ])
        `shouldBe` [(Just 2020, ["a", "b"])]
    it "gives nothing for no folders" $ \_ ->
      null (byYear ([] :: [(PicDir, ())])) `shouldBe` True

  describe "draftYaml" $ do
    it "writes the kind, then the name and people, if any" $ \_ -> do
      draftYaml "folder" (EventDraft (Just BirthdayEvent) " Ann's 40th " ["Ann", "Bob", "Ann"])
        `shouldBe` "kind: birthday\nname: \"Ann's 40th\"\npeople:\n- Ann\n- Bob\n"
      draftYaml "folder" (EventDraft (Just WorkTripEvent) "folder" [" "])
        `shouldBe` "kind: work-trip\n"
      draftYaml "folder" (EventDraft Nothing "Party" ["Ann"]) `shouldBe` "kind: day-to-day\n"
      -- People as tagged (last name first) stay plain.
      draftYaml "folder" (EventDraft (Just GenericEvent) "" ["Doe/John"])
        `shouldBe` "kind: occasion\npeople:\n- Doe/John\n"
    it "writes the kinds' words as text elsewhere" $ \_ ->
      readDraft (EventDraft (Just GenericEvent) "day-to-day" ["birthday", "work-trip"])
        `shouldBe` Right (DeclEvent GenericEvent (Just "day-to-day") ["birthday", "work-trip"])
    it "writes what the scan reads back" $ \_ ->
      forAll (elements [minBound .. maxBound]) $ \kind -> property $ \name people ->
        let draft = EventDraft (Just kind) name people
        in readDraft draft `shouldBe` Right (expectedDecl draft)
    it "writes names and people that YAML could misread so that the scan reads them back" $ \_ ->
      forM_ trickyTexts $ \t ->
        let draft = EventDraft (Just GenericEvent) t [t, "Ann"]
        in (t, readDraft draft) `shouldBe` (t, Right (expectedDecl draft))
    it "writes a day-to-day file the scan reads back" $ \_ ->
      readDraft (EventDraft Nothing "x" []) `shouldBe` Right DeclDayToDay

  describe "draftFromFields" $ do
    it "reads the kind, name and people of the page's fields" $ \_ -> do
      draftFromFields "work-trip" "Trip" ["Ann", "Bob"] "Cid, Dan"
        `shouldBe` Just (EventDraft (Just WorkTripEvent) "Trip" ["Ann", "Bob", "Cid", " Dan"])
      draftFromFields "day-to-day" "x" [] "" `shouldBe` Just (EventDraft Nothing "x" [""])
    it "knows each kind's keyword" $ \_ ->
      forM_ [minBound .. maxBound] $ \kind ->
        draftKind <$> draftFromFields (eventKindKeyword kind) "" [] "" `shouldBe` Just (Just kind)
    it "doesn't know other kinds" $ \_ -> do
      draftFromFields "worktrip" "" [] "" `shouldBe` Nothing
      draftFromFields "" "" [] "" `shouldBe` Nothing

  describe "nameFromFolder" $ do
    it "drops a leading date, and makes dashes and underscores spaces" $ \_ -> do
      nameFromFolder "2020-05-17-lake-trip" `shouldBe` "lake trip"
      nameFromFolder "2020-05-17 Lake trip" `shouldBe` "Lake trip"
      nameFromFolder "2020-05_lake_trip" `shouldBe` "lake trip"
      nameFromFolder "2020 lake" `shouldBe` "lake"
      nameFromFolder "2020-5-7-lake" `shouldBe` "lake"
    it "keeps names not starting with a date" $ \_ -> do
      nameFromFolder "lake-trip" `shouldBe` "lake trip"
      nameFromFolder "20200517-lake" `shouldBe` "20200517 lake"
      nameFromFolder "2020lake" `shouldBe` "2020lake"
      nameFromFolder "Lake 2020" `shouldBe` "Lake 2020"
      nameFromFolder "12-days" `shouldBe` "12 days"
      nameFromFolder "007 Bond" `shouldBe` "007 Bond"
      nameFromFolder "2020-123-lake" `shouldBe` "123 lake"
    it "gives the folder's name if nothing else is left" $ \_ -> do
      nameFromFolder "2020-05-17" `shouldBe` "2020-05-17"
      nameFromFolder "2020-05-17--" `shouldBe` "2020-05-17--"

  describe "yearLabel" $
    it "names the year, or says it is unknown" $ \_ -> do
      yearLabel (Just 2020) `shouldBe` "2020"
      yearLabel Nothing `shouldBe` "Unknown year"

  describe "hintReason" $
    it "says why for each hint" $ \_ -> do
      hintReason SeveralDays `shouldBe` "Its pictures span more than two days."
      hintReason AWeekOrMore `shouldBe` "Its pictures span a week or more."
      hintReason ManyPictures `shouldBe` "It has at least 52 pictures."

  -- The tests of both pages scan folders, some of many pictures, and
  -- don't need their previews.
  withAppWithoutPreviews $ describe "the events page" $ do
    it "lists the suggested folders, with why" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      ctx <- appContext <$> getTestYesod
      _ <- liftIO $ waitForScan ctx
      injectImages $
        [ exifImage config "2020-07-07-picnic" ("pic-" <> tshow i) id
        | i <- [1 .. hintMinPics] ] ++
        [ exifImage config "2020-06-01-trip" name
            (\e -> e { exifCreateDate = Just (exifDate 2020 6 day) })
        | (name, day) <- [("first", 1), ("last", 5)] ]
      login
      get CurateEventsR
      statusIs 200
      htmlAllContain "#suggested-tab .badge" "2"
      htmlAllContain "#declared-tab .badge" "0"
      bodyContains "<h2 class=\"h4\">2020</h2>"
      bodyContains "/curate/events/2020-06-01-trip\">2020-06-01-trip</a>\n</td>\n\
                   \<td>2020-06-01 to 2020-06-05</td>\n<td class=\"number\">5</td>\n\
                   \<td class=\"number\">2</td>\n<td>Getaway</td>\n\
                   \<td>Its pictures span more than two days.</td>"
      -- Its pictures have no date, but its name has one, of the same
      -- year.
      bodyNotContains "Unknown year"
      bodyContains "/curate/events/2020-07-07-picnic\">2020-07-07-picnic</a>\n</td>\n\
                   \<td>unknown</td>\n<td class=\"number\"></td>\n\
                   \<td class=\"number\">52</td>\n<td>Occasion</td>\n\
                   \<td>It has at least 52 pictures.</td>"
      htmlNoneContain "#declared a" "2020-07-07-picnic"
    it "lists the declared folders, with their file" $ do
      -- Looking like events, so that what declares them can hide it.
      dir <- addEventFolderWith "2020-08-08-party" manyFiles "name: The party\nkind: birthday\n"
      day <- addEventFolderWith "2020-08-09-day" manyFiles "kind: day-to-day\n"
      shouldLookLikeEvent "2020-08-08-party"
      shouldLookLikeEvent "2020-08-09-day"
      login
      get CurateEventsR
      statusIs 200
      htmlAnyContain "#declared a" "2020-08-08-party"
      htmlAnyContain "#declared td" "Birthday"
      htmlAnyContain "#declared td" "The party"
      htmlAnyContain "#declared td" (dir </> "corydalis.yaml")
      bodyContains (quotedPathHtml (dir </> "corydalis.yaml"))
      htmlAnyContain "#declared a" "2020-08-09-day"
      htmlAnyContain "#declared td" "Day-to-day"
      htmlAnyContain "#declared td" (day </> "corydalis.yaml")
      htmlNoneContain "#suggested a" "2020-08-08-party"
      htmlAllContain "#suggested-tab .badge" "0"
      htmlAllContain "#declared-tab .badge" "2"
    it "says when there is nothing to list" $ do
      login
      get CurateEventsR
      statusIs 200
      bodyContains "No folder looks like an event without declaring what it is."
      bodyContains "No folder has a"
    it "shows anonymous users only the relative path of the files" $ do
      dir <- addEventFolder "2020-08-08-party" "kind: birthday\n"
      page <- runAnonymousHandler [] getCurateEventsR
      let body = either (const "") (toStrict . renderHtml) page
      liftIO $ do
        body `shouldSatisfy` isInfixOf "output: 2020/2020-08-08-party/corydalis.yaml"
        body `shouldNotSatisfy` isInfixOf (pack dir)

  -- Without previews, as the events page above.
  withAppWithoutPreviews $ describe "the event page of a folder" $ do
    it "offers the kinds from the smallest to the biggest, then day-to-day" $ do
      _ <- addEventFolder "2020-08-08-any" "kind: birthday\n"
      login
      get $ CurateFolderEventR "2020-08-08-any"
      statusIs 200
      options <- htmlQuery "option"
      liftIO $ concatMap (attribute "value" . fromDocument . parseLBS) options
        `shouldBe` [ "occasion", "anniversary", "birthday", "work-trip", "getaway"
                   , "vacation", "day-to-day" ]
    it "suggests the file of a folder that looks like an event" $ do
      config <- ctxConfig . appContext <$> getTestYesod
      ctx <- appContext <$> getTestYesod
      _ <- liftIO $ waitForScan ctx
      injectImages [ exifImage config "2020-07-07-picnic" ("pic-" <> tshow i)
                       (\e -> e { exifPeople = Set.singleton (mkSym "Ann") })
                   | i <- [1 .. hintMinPics] ]
      login
      get $ CurateFolderEventR "2020-07-07-picnic"
      statusIs 200
      bodyContains "It looks like an occasion, as it has at least 52 pictures."
      htmlAnyContain "#event-yaml" "kind: occasion\nname: picnic\npeople:\n- Ann\n"
      htmlAnyContain "option[selected]" "Occasion"
      htmlCount "option[selected]" 1
      -- Every kind is offered, and day-to-day.
      htmlCount "option" 7
      htmlAnyContain "option[value=anniversary]" "Anniversary"
      htmlCount ".event-person[checked]" 1
      -- Only the path is selectable, for a triple click to select just it.
      htmlAnyContain "p.d-flex.user-select-none" "Save as"
      htmlCount "p.d-flex.user-select-none > #event-target.user-select-text" 1
      htmlCount "#event-copy-target" 1
      bodyContains "It has no <span class=\"monolight\">corydalis.yaml</span>"
      bodyContains "/curate/events/2020-07-07-picnic/yaml\" autocomplete=\"off\""
      bodyContains "/folder/2020-07-07-picnic>folder</a>"
    it "starts from the file of a folder declaring an event" $ do
      dir <- addEventFolder "2020-08-08-party" "name: The party\nkind: birthday\npeople: [Bob]\n"
      login
      get $ CurateFolderEventR "2020-08-08-party"
      statusIs 200
      htmlAnyContain "#event-yaml" "kind: birthday\nname: The party\npeople:\n- Bob\n"
      htmlAnyContain "option[selected]" "Birthday"
      bodyContains "value=\"The party\""
      htmlCount ".event-person[checked][value=Bob]" 1
      bodyContains "Replace"
      htmlAnyContain "#event-target" ("'" <> dir </> "corydalis.yaml'")
      htmlAnyContain "#event-status" "declares an event; change it below."
      -- The command writes the file shown where it shows.
      htmlAnyContain "#event-command"
        ("cat >| '" <> dir </> "corydalis.yaml' <<'EOF'\n\
         \kind: birthday\nname: The party\npeople:\n- Bob\nEOF\n")
      htmlCount "#event-copy-command" 1
    it "leaves out the name of an event named after its folder" $ do
      -- A file with the keyword that an occasion had before: the page
      -- shows it with the keyword of now.
      _ <- addEventFolder "2020-08-10-fair" "kind: generic\n"
      login
      get $ CurateFolderEventR "2020-08-10-fair"
      statusIs 200
      htmlAnyContain "#event-yaml" "kind: occasion\n"
      htmlAnyContain "option[selected]" "Occasion"
      htmlNoneContain "#event-yaml" "name:"
    it "shows a file with a keyword of before with the keyword of now" $ do
      -- A vacation is not what a page without a file starts from, so
      -- this shows that the file was read.
      _ <- addEventFolder "2020-07-01-coast" "kind: grand vacation\nname: Coast\n"
      login
      get $ CurateFolderEventR "2020-07-01-coast"
      statusIs 200
      htmlAnyContain "#event-yaml" "kind: vacation\nname: Coast\n"
      htmlAnyContain "option[selected]" "Vacation"
      htmlAnyContain "#event-status" "declares an event; change it below."
    it "starts from the file of a day-to-day folder" $ do
      _ <- addEventFolder "2020-08-09-day" "kind: day-to-day\n"
      login
      get $ CurateFolderEventR "2020-08-09-day"
      statusIs 200
      htmlAnyContain "#event-yaml" "kind: day-to-day\n"
      htmlAnyContain "option[selected]" "Day-to-day"
      htmlCount "option[selected][value=day-to-day]" 1
      htmlAnyContain "#event-status" "says it is day-to-day"
      htmlCount "#event-name[disabled]" 1
      htmlCount "#event-people[disabled]" 1
    it "replaces a file the scan ignored, saying why" $ do
      ctx <- appContext <$> getTestYesod
      dir <- addEventFolder "2020-09-02-bad" "kind: nope\n"
      let file = dir </> "corydalis.yaml"
          -- Not where a new file would go: there.
          src = sourceDir ctx </> "2020" </> "2020-09-02-bad"
      liftIO $ do
        createDirectoryIfMissing True src
        writeFile (src </> "a.nef") ("" :: ByteString)
        _ <- launchScanFileSystem ctx
        void $ waitForScan ctx
      login
      get $ CurateFolderEventR "2020-09-02-bad"
      statusIs 200
      htmlAnyContain "#event-status" "was ignored by the last scan"
      htmlCount "#event-ignored li" 1
      -- The file, quoted for a shell (as the target is).
      bodyContains ("<li><span class=\"monolight\">" <> quotedPathHtml file <> "</span>")
      htmlAnyContain "#event-ignored li" "nope"
      htmlNoneContain "#event-ignored li" "ignored:"
      htmlAnyContain "#event-ignored p" "Ignored by the last scan"
      htmlCount "#event-unused" 0
      bodyContains "Replace"
      htmlAnyContain "#event-target" ("'" <> file <> "'")
      -- The command writes over it too.
      htmlAnyContain "#event-command" ("cat >| '" <> file <> "' <<'EOF'\n")
      htmlCount "#event-conflict" 0
    it "says what a folder that also looks like an event is, with its ignored file" $ do
      _ <- addEventFolderWith "2020-09-05-bad" manyFiles "kind: nope\n"
      login
      get $ CurateFolderEventR "2020-09-05-bad"
      statusIs 200
      htmlAnyContain "#event-status" "It looks like an occasion, as it has at least 52 pictures."
      htmlAnyContain "#event-status" "was ignored by the last scan"
      htmlCount "#event-ignored li" 1
      -- The file is still drafted from the hint.
      htmlAnyContain "#event-yaml" "kind: occasion\n"
    it "lists an ignored file next to the one used, and warns of both" $ do
      ctx <- appContext <$> getTestYesod
      dir <- addEventFolder "2020-09-06-mixed" "kind: birthday\n"
      let src = sourceDir ctx </> "2020" </> "2020-09-06-mixed"
      liftIO $ do
        createDirectoryIfMissing True src
        writeFile (src </> "corydalis.yaml") ("kind: nope\n" :: ByteString)
        _ <- launchScanFileSystem ctx
        void $ waitForScan ctx
      login
      get $ CurateFolderEventR "2020-09-06-mixed"
      statusIs 200
      htmlAnyContain "#event-status" "declares an event"
      htmlAnyContain "#event-ignored p" "Ignored by the last scan"
      bodyContains ("<li><span class=\"monolight\">" <> quotedPathHtml (src </> "corydalis.yaml") <> "</span>")
      htmlCount "#event-unused" 0
      htmlCount "#event-conflict" 1
      htmlAnyContain "#event-target" ("'" <> dir </> "corydalis.yaml'")
    it "warns of a folder whose files were all ignored, if more than one" $ do
      ctx <- appContext <$> getTestYesod
      _ <- addEventFolder "2020-09-07-bad" "kind: nope\n"
      let src = sourceDir ctx </> "2020" </> "2020-09-07-bad"
      liftIO $ do
        createDirectoryIfMissing True src
        writeFile (src </> "corydalis.yaml") ("kind: nope\n" :: ByteString)
        _ <- launchScanFileSystem ctx
        void $ waitForScan ctx
      login
      get $ CurateFolderEventR "2020-09-07-bad"
      statusIs 200
      htmlAnyContain "#event-status" "was ignored by the last scan"
      htmlCount "#event-ignored li" 2
      htmlCount "#event-conflict" 1
      -- The source directory's file, which would win once fixed.
      htmlAnyContain "#event-target" ("'" <> src </> "corydalis.yaml'")
    it "saves a new file in the folder's source directory" $ do
      ctx <- appContext <$> getTestYesod
      _ <- addScannedFolder "2020-09-03-both" ["a.jpg"]
      let src = sourceDir ctx </> "2020" </> "2020-09-03-both"
      liftIO $ do
        createDirectoryIfMissing True src
        writeFile (src </> "a.nef") ("" :: ByteString)
        _ <- launchScanFileSystem ctx
        void $ waitForScan ctx
      login
      get $ CurateFolderEventR "2020-09-03-both"
      statusIs 200
      bodyContains "Save as"
      htmlAnyContain "#event-target" ("'" <> src </> "corydalis.yaml'")
      htmlCount "#event-conflict" 0
    it "warns of a folder with more than one file" $ do
      ctx <- appContext <$> getTestYesod
      dir <- addEventFolder "2020-09-04-twice" "kind: birthday\n"
      let src = sourceDir ctx </> "2020" </> "2020-09-04-twice"
      liftIO $ do
        createDirectoryIfMissing True src
        writeFile (src </> "corydalis.yaml") ("kind: getaway\n" :: ByteString)
        _ <- launchScanFileSystem ctx
        void $ waitForScan ctx
      login
      get $ CurateFolderEventR "2020-09-04-twice"
      statusIs 200
      htmlCount "#event-conflict" 1
      htmlAnyContain "#event-conflict" "more than one"
      htmlAnyContain "#event-unused p" "Not used"
      htmlCount "#event-unused li" 1
      bodyContains ("<li><span class=\"monolight\">" <> quotedPathHtml (dir </> "corydalis.yaml") <> "</span>")
      htmlCount "#event-ignored" 0
      htmlAnyContain "#event-target" ("'" <> src </> "corydalis.yaml'")
    it "gives the file of the page's fields, and the command writing it" $ do
      dir <- addEventFolder "2020-08-08-party" "kind: birthday\n"
      login
      -- As the browser sends it: the people in the page's order.
      request $ do
        setUrl ("/curate/events/2020-08-08-party/yaml?kind=getaway&name=+Lake%3A+trip+\
                \&people=Ann&people=Bob&more=Cid%2C+Ann%2C" :: Text)
        addRequestHeader ("Accept", "application/json")
      statusIs 200
      reply <- maybe "" simpleBody <$> getResponse
      let yaml = "kind: getaway\nname: \"Lake: trip\"\npeople:\n- Ann\n- Bob\n- Cid\n" :: Text
      liftIO $ do
        (eitherDecode reply >>= parseEither (withObject "reply" (.: "yaml")))
          `shouldBe` Right yaml
        (eitherDecode reply >>= parseEither (withObject "reply" (.: "command")))
          `shouldBe` Right ("cat >| '" <> pack (dir </> "corydalis.yaml") <> "' <<'EOF'\n" <> yaml <> "EOF\n")
    it "leaves out the name of the folder in the file of the fields" $ do
      _ <- addEventFolder "2020-08-08-party" "kind: birthday\n"
      login
      request $ do
        setUrl $ CurateFolderEventYamlR "2020-08-08-party"
        addGetParam "kind" "occasion"
        addGetParam "name" "2020-08-08-party"
        addRequestHeader ("Accept", "application/json")
      statusIs 200
      bodyContains "\"kind: occasion\\n\""
    it "rejects an unknown kind" $ do
      _ <- addEventFolder "2020-08-08-party" "kind: birthday\n"
      login
      request $ do
        setUrl $ CurateFolderEventYamlR "2020-08-08-party"
        addGetParam "kind" "party"
        addRequestHeader ("Accept", "application/json")
      statusIs 400
    it "doesn't give the file of a folder that doesn't exist" $ do
      login
      request $ do
        setUrl $ CurateFolderEventYamlR "no-such-folder"
        addGetParam "kind" "occasion"
        addRequestHeader ("Accept", "application/json")
      statusIs 404
    it "doesn't find a folder that doesn't exist" $ do
      login
      get $ CurateFolderEventR "no-such-folder"
      statusIs 404
    it "shows anonymous users only the relative path of the file" $ do
      dir <- addEventFolder "2020-08-08-party" "kind: birthday\n"
      page <- runAnonymousHandler [] (getCurateFolderEventR "2020-08-08-party")
      let body = either (const "") (toStrict . renderHtml) page
      liftIO $ do
        body `shouldSatisfy` isInfixOf "output: 2020/2020-08-08-party/corydalis.yaml"
        body `shouldNotSatisfy` isInfixOf (pack dir)
        -- Nor a command, which would write elsewhere.
        body `shouldSatisfy` isInfixOf "event-yaml"
        body `shouldNotSatisfy` isInfixOf "event-command"
    it "gives anonymous users the file of the fields, without a command" $ do
      _ <- addEventFolder "2020-08-08-party" "kind: birthday\n"
      reply <- runAnonymousHandler [("kind", "getaway")]
                 (getCurateFolderEventYamlR "2020-08-08-party")
      liftIO $ case reply of
        Right (Object o) -> do
          KeyMap.lookup "yaml" o `shouldBe` Just (String "kind: getaway\n")
          KeyMap.lookup "command" o `shouldBe` Just Null
        _ -> expectationFailure "The reply is not a JSON object"
