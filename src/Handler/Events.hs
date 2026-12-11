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

{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NoCPP                 #-}
{-# LANGUAGE NoImplicitPrelude     #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE QuasiQuotes           #-}
{-# LANGUAGE TemplateHaskell       #-}
{-# LANGUAGE TypeFamilies          #-}

-- | The Curate pages for folder events: the list of the folders that
-- look like an event but declare nothing, and of the ones with a
-- @corydalis.yaml@; and each folder's page, writing its
-- @corydalis.yaml@.
module Handler.Events
  ( getCurateEventsR
  , getCurateFolderEventR
  , getCurateFolderEventYamlR
  , draftFromFields
  , EventDraft (..)
  , draftDecl
  , draftYaml
  , nameFromFolder
  , peopleByCount
  , folderDraft
  , yamlTarget
  , suggestedFolders
  , declaredFolders
  , byYear
  , hintReason
  , folderDays
  , folderDates
  , yearLabel
  , personChoices
  , YamlTrouble (..)
  , yamlTrouble
  ) where

import           Data.Char            (isDigit)
import qualified Data.Map.Strict      as Map
import qualified Data.Text            as Text
import qualified Data.Text.Short      as TS
import           Data.Time            (LocalTime (..), diffDays)

import           Exif                 (GroupExif (gExifPeople))
import           Handler.FolderGroups (FolderKind (..), folderKindName)
import           Handler.Utils
import           Import
import           Repository
import           Repository.Build     (folderHint, hintMinPics,
                                       isUnderSourceDir)
import           Repository.Scan      (folderYamlName)

-- | The folders that declare nothing, but look like an event, with
-- why.
suggestedFolders :: Repository -> [(PicDir, EventHint)]
suggestedFolders pics =
  [ (dir, hint)
  | dir <- Map.elems (repoDirs pics)
  , Unreviewed <- [pdEvent dir]
  , Just hint <- [folderHint dir]
  ]

-- | The folders with a @corydalis.yaml@ (declaring an event, or that
-- the folder is day-to-day), with the file's path.
declaredFolders :: Repository -> [(PicDir, ShortText)]
declaredFolders pics =
  [ (dir, file)
  | dir <- Map.elems (repoDirs pics)
  , Just file <- [curationFile (pdEvent dir)]
  ]

-- | Groups folders by year, oldest first, and the folders of a year
-- by date (then name); folders without a year come last, as do the
-- folders without a date in their year.
byYear :: [(PicDir, a)] -> [(Maybe Integer, [(PicDir, a)])]
byYear rows =
  map (\(_, (year, folders)) -> (year, sortOn (folderOrder . fst) folders)) .
  Map.toAscList $
  Map.fromListWith (\new old -> (fst old, snd old ++ snd new))
    [ (yearOrder (pdYear dir), (pdYear dir, [row])) | row@(dir, _) <- rows ]
  where
    yearOrder y = (isNothing y, y)
    folderOrder dir = (isNothing (pdTimestamp dir), pdTimestamp dir, pdName dir)

-- | Why a folder looks like an event, as a short sentence.
hintReason :: EventHint -> Text
hintReason SeveralDays  = "Its pictures span more than two days."
hintReason AWeekOrMore  = "Its pictures span a week or more."
hintReason ManyPictures = "It has at least " <> tshow hintMinPics <> " pictures."

-- | The number of days a folder's pictures span, counting the first
-- and the last one.
folderDays :: PicDir -> Maybe Integer
folderDays dir = do
  (start, end) <- sDateRange (pdStats dir)
  pure $ diffDays (localDay end) (localDay start) + 1

-- | The dates of a folder's pictures, as text.
folderDates :: PicDir -> Text
folderDates dir =
  case sDateRange (pdStats dir) of
    Nothing -> "unknown"
    Just (start, end)
      | localDay start == localDay end -> day start
      | otherwise -> day start <> " to " <> day end
  where day = pack . formatTime defaultTimeLocale "%Y-%m-%d"

-- | The heading of a year's folders.
yearLabel :: Maybe Integer -> Text
yearLabel = maybe "Unknown year" tshow

-- | The label of what a folder's file declares.
declaredLabel :: EventCuration -> Text
declaredLabel (Tagged _ ev) = folderKindName (EventFolder (eventKind ev))
declaredLabel DayToDay {}   = folderKindName DayToDayFolder
declaredLabel Unreviewed    = ""

-- | The name of the event a folder's file declares, if any.
declaredName :: EventCuration -> Maybe Text
declaredName = fmap (TS.toText . eventName) . taggedEvent

-- | What a folder's @corydalis.yaml@ is to say, as edited on its
-- page: the event's kind ('Nothing' for a day-to-day folder), name
-- and people.
data EventDraft = EventDraft
  { draftKind   :: !(Maybe EventKind)
  , draftName   :: !Text
  , draftPeople :: ![Text]
  } deriving (Show, Eq)

-- | What a draft declares, for the folder of the given name: for a
-- day-to-day folder, only that; for an event, its kind, its name
-- unless empty or the folder's (the default), and its people; the name
-- and people without the spaces around them, and the people without
-- empty ones and repeats.
draftDecl :: Text -> EventDraft -> EventDecl
draftDecl _ (EventDraft Nothing _ _) = DeclDayToDay
draftDecl folder (EventDraft (Just kind) name people) =
  DeclEvent kind name' people'
  where
    stripped = Text.strip name
    name' = if Text.null stripped || stripped == folder
              then Nothing
              else Just (TS.fromText stripped)
    people' = map TS.fromText . ordNub . filter (not . Text.null) $
                map Text.strip people

-- | The @corydalis.yaml@ of a draft, for the folder of the given name
-- (see 'draftDecl'): the page shows it, and gets it again from
-- 'getCurateFolderEventYamlR' as the fields change.
draftYaml :: Text -> EventDraft -> Text
draftYaml folder = eventDeclYaml . draftDecl folder

-- | The event name a folder's name suggests: without the date it
-- starts with (as in @2020-05-17-lake-trip@, @2020-5-7 lake trip@ or
-- @2020_lake_trip@),
-- and with dashes and underscores as spaces; the folder's name itself
-- if that leaves nothing.
nameFromFolder :: Text -> Text
nameFromFolder folder =
  case Text.words (Text.map toSpace (dropDate folder)) of
    []    -> folder
    ws -> Text.unwords ws
  where
    toSpace c = if c == '-' || c == '_' then ' ' else c
    dropDate t =
      let (year, rest) = Text.span isDigit t
      in if Text.length year /= 4
           then t
           else case Text.uncons (datePart (datePart rest)) of
                  Nothing -> ""
                  Just (c, rest')
                    | c `elem` ("-_ " :: String) -> rest'
                    | otherwise -> t
    datePart r = case Text.stripPrefix "-" r of
      Just r' | (digits, rest) <- Text.span isDigit r'
              , Text.length digits `elem` [1, 2] -> rest
      _ -> r

-- | The people in a folder's pictures, the most frequent first.
peopleByCount :: PicDir -> [Text]
peopleByCount dir =
  map snd . sortOn fst $
    [ (Down n, deSymbolizeItem person)
    | (Just person, n) <- Map.toList (gExifPeople (pdExif dir)) ]

-- | The draft a folder's page starts from: what its file says, if it
-- has one; otherwise, what it looks like (a generic event if
-- nothing), named after the folder, with the people of its pictures.
folderDraft :: PicDir -> EventDraft
folderDraft dir =
  case pdEvent dir of
    Tagged _ ev ->
      EventDraft (Just (eventKind ev)) (TS.toText (eventName ev))
                 (map TS.toText (eventPeople ev))
    DayToDay _ -> EventDraft Nothing suggestedName people
    Unreviewed ->
      EventDraft (Just (maybe GenericEvent hintKind (folderHint dir)))
                 suggestedName people
  where
    suggestedName = nameFromFolder (TS.toText (pdName dir))
    people = peopleByCount dir

-- | Where to save a folder's @corydalis.yaml@, given the files of the
-- folder the scan ignored: where its file is, if it has one; otherwise
-- over an ignored file (one in a source directory first); otherwise in
-- its directory under a source directory (whose file wins over the
-- others, see 'Repository.Build.pickCuration'), or its main directory
-- if it has none there.
yamlTarget :: Config -> [FilePath] -> PicDir -> FilePath
yamlTarget config ignored dir =
  case curationFile (pdEvent dir) of
    Just file -> TS.toString file
    Nothing ->
      fromMaybe (TS.toString (pdMainPath dir) </> folderYamlName) $
        find inSource ignored <|> headMay ignored <|> find inSource candidates
  where
    -- As in 'Repository.Build.pickCuration', which also checks files
    -- (a directory that is a source directory itself is under it).
    inSource = isUnderSourceDir config
    candidates = folderYamlFiles dir

-- | Where to save a folder's @corydalis.yaml@: 'yamlTarget', with the
-- folder's files that the last scan ignored.
folderYamlTarget :: Config -> PicDir -> FilePath
folderYamlTarget config dir =
  yamlTarget config (map fst (ytIgnored (yamlTrouble dir))) dir

-- | The paths a folder's @corydalis.yaml@ can have: one in each of its
-- directories.
folderYamlFiles :: PicDir -> [FilePath]
folderYamlFiles dir =
  map ((</> folderYamlName) . TS.toString) (pdMainPath dir : pdSecPaths dir)

-- | What is wrong with a folder's @corydalis.yaml@ files (see
-- 'pdEventErrors').
data YamlTrouble = YamlTrouble
  { ytIgnored  :: ![(FilePath, Text)]
    -- ^ The files the scan ignored, with why.
  , ytUnused   :: ![FilePath]
    -- ^ The files not used, as another one is.
  , ytConflict :: !Bool
    -- ^ Whether the folder has more than one file, used or not.
  } deriving (Show, Eq)

-- | What is wrong with a folder's @corydalis.yaml@ files.
yamlTrouble :: PicDir -> YamlTrouble
yamlTrouble dir = YamlTrouble
  { ytIgnored = ignored
  , ytUnused = unused
  , ytConflict = length used + length ignored + length unused > 1
  }
  where
    errors = pdEventErrors dir
    ignored = [ (TS.toString file, reason) | EventFileIgnored file reason <- errors ]
    unused = [ TS.toString file | EventFileUnused file <- errors ]
    used = maybeToList (curationFile (pdEvent dir))

-- | The people to choose from on a folder's page, numbered (for the
-- fields' ids), and whether the draft has them: the draft's, then the
-- others tagged in the folder's pictures.
personChoices :: EventDraft -> PicDir -> [(Int, Text, Bool)]
personChoices draft dir =
  [ (i, person, person `elem` draftPeople draft)
  | (i, person) <- zip [1 ..] (ordNub (draftPeople draft ++ peopleByCount dir)) ]

-- | The draft of a folder's page fields, as its script sends them (see
-- js/event-draft.ts): the kind's keyword (see 'choiceKeyword'), the
-- name, the checked people, and the other people, comma separated;
-- 'Nothing' for an unknown kind.
draftFromFields :: Text -> Text -> [Text] -> Text -> Maybe EventDraft
draftFromFields kind name people more = do
  choice <- lookup kind [ (choiceKeyword c, c) | (c, _) <- kindChoices ]
  pure $ EventDraft choice name (people ++ Text.splitOn "," more)

-- | The choices for a folder's kind: the event kinds, and day-to-day.
kindChoices :: [(Maybe EventKind, Text)]
kindChoices =
  [ (Just kind, folderKindName (EventFolder kind)) | kind <- [minBound .. maxBound] ] ++
  [ (Nothing, "Day-to-day (not an event)") ]

-- | The keyword of a kind choice.
choiceKeyword :: Maybe EventKind -> Text
choiceKeyword = maybe dayToDayKeyword eventKindKeyword

getCurateEventsR :: Handler Html
getCurateEventsR = do
  pics <- getPics
  showPath <- getStoragePathRenderer
  let suggested = suggestedFolders pics
      declared = declaredFolders pics
  defaultLayout $ do
    setHtmlTitle "folder events"
    $(widgetFile "curate-events")

-- | The shell command that writes a folder's @corydalis.yaml@ where to
-- save it (see 'folderYamlTarget' and 'hereDocCommand'), for users who
-- can see the full paths (see 'hasAccessToStoragePaths'), as a command
-- with another path would write elsewhere.
getYamlCommand :: PicDir -> Handler (Text -> Maybe Text)
getYamlCommand dir = do
  access <- hasAccessToStoragePaths
  config <- getConfig
  let target = pack (folderYamlTarget config dir)
  return $ \yaml -> if access then Just (hereDocCommand target yaml) else Nothing

getCurateFolderEventR :: ShortText -> Handler Html
getCurateFolderEventR name = do
  (_, dir) <- getPicsAndFolder name
  config <- getConfig
  showPath <- getStoragePathRenderer
  folderR <- getFolderRoute
  yamlCommand <- getYamlCommand dir
  let folder = TS.toText name
      draft = folderDraft dir
      yaml = draftYaml folder draft
      command = yamlCommand yaml
      trouble = yamlTrouble dir
      ignored = [ (showPath file, reason) | (file, reason) <- ytIgnored trouble ]
      unused = map showPath (ytUnused trouble)
      target = showPath (folderYamlTarget config dir)
      replacing = isJust (curationFile (pdEvent dir)) || not (null ignored)
      hint = folderHint dir
      kinds = [ (choiceKeyword choice, label, choice == draftKind draft)
              | (choice, label) <- kindChoices ]
      people = personChoices draft dir
      isDayToDay = isNothing (draftKind draft)
  defaultLayout $ do
    setHtmlTitle $ "event of folder " <> folder
    $(widgetFile "curate-event")

-- | A folder's @corydalis.yaml@ for the fields of its page (see
-- 'draftFromFields'), and the command writing it (null if the page has
-- none, see 'getYamlCommand'), for the page's script to show as they
-- change.
getCurateFolderEventYamlR :: ShortText -> Handler Value
getCurateFolderEventYamlR name = do
  (_, dir) <- getPicsAndFolder name
  yamlCommand <- getYamlCommand dir
  kind <- fromMaybe "" <$> lookupGetParam "kind"
  named <- fromMaybe "" <$> lookupGetParam "name"
  people <- lookupGetParams "people"
  more <- fromMaybe "" <$> lookupGetParam "more"
  case draftFromFields kind named people more of
    Nothing    -> invalidArgs ["Unknown kind: " <> kind]
    Just draft ->
      let yaml = draftYaml (TS.toText name) draft
      in returnJson $ object ["yaml" .= yaml, "command" .= yamlCommand yaml]
