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
{-# LANGUAGE RecordWildCards       #-}
{-# LANGUAGE TemplateHaskell       #-}
{-# LANGUAGE TupleSections         #-}
{-# LANGUAGE TypeFamilies          #-}

module Handler.List
  ( getListItemsR
  , getListFoldersR
  , getBrowseFoldersR
  , getListImagesR
  , FolderInfo(..)
  , folderInfo
  , fiIsEvent
  , fiUntracked
  , folderOwnUntracked
  , counted
  , countedPictures
  ) where

import qualified Data.Map.Strict      as Map
import qualified Data.Text.Short      as TS

import           Exif                 (GroupExif (gExifCities, gExifCountries, gExifPeople))
import           Handler.FolderGroups
import           Handler.PageKeys
import           Handler.Utils
import           Handler.Widgets
import           Import
import           Indexer
import           Repository
import           Repository.Build     (folderHint)

getListItemsR :: Symbol -> Handler Html
getListItemsR atom = do
  requireSymbolsAccess [atom]
  let description = atomTypeDescriptions atom
  pics <- getPics
  foldersR <- getFoldersRoute
  let items = getAtoms atom pics
      -- The values, without the row of the items missing one.
      valueCount = length [ () | (Just _, _, _, _) <- items ]
      -- The rows, each with what the table sorts it by: for values
      -- with an order of their own, their place in that order, which
      -- is the order of the items; for the others, the name, as the
      -- table does without this. The row of the items missing a value
      -- has no name to sort by, and the table keeps it last.
      rows = zipWith (\pos item@(key, _, _, _) -> (rowSort pos key, item))
                     [0 :: Int ..] items
      rowSort :: Int -> Maybe Text -> [(Text, Text)]
      rowSort pos (Just _) | symbolOrdered atom = [("data-sort", tshow pos)]
      rowSort _ _ = []
  defaultLayout $ do
    setHtmlTitle $ "listing " <> description
    $(widgetFile "listitems")


-- | What the folders list shows of a folder, and the folder's own
-- page in its summary.
data FolderInfo = FolderInfo
  { fiFolder    :: !PicDir
  , fiName      :: !Text
    -- ^ The folder's name, as it is: what links name the folder by
    -- and what the page's filters look at.
  , fiTitle     :: !Text
    -- ^ The name to show next to the folder's date (see
    -- 'folderDisplayName').
  , fiKind      :: !FolderKind
    -- ^ The kind the folder is shown as, see 'folderKind'.
  , fiDay       :: !Day
    -- ^ The folder's day (see 'pdDate').
  , fiDays      :: !Integer
    -- ^ The days of the folder, both ends counted (see
    -- 'folderDaySpan'): from the first picture to the last, or one.
  , fiPics      :: !Int
    -- ^ All the images, movies included.
  , fiMovies    :: !Int
  , fiCountries :: ![Text]
  , fiCities    :: ![Text]
  , fiPeople    :: ![Text]
  , fiCover     :: !(Maybe Image)
    -- ^ The picture standing for the folder, see 'folderCoverImage'.
  }

folderInfo :: Atom -> PicDir -> FolderInfo
folderInfo atom dir =
  let name = TS.toText (pdName dir)
      extractor key = map deSymbolizeItem . mapMaybe fst . sortBy (compare `on` snd) .
                      Map.toList . key $ pdExif dir
      range = folderDaySpan dir
  in FolderInfo
       { fiFolder    = dir
       , fiName      = name
       , fiTitle     = folderDisplayName range name
       , fiKind      = folderKind dir
       , fiDay       = pdDate dir
       , fiDays      = folderDayCount dir
       , fiPics      = Map.size (pdImages dir)
       , fiMovies    = Map.size $ Map.filter ((== MediaMovie) . imgType) (pdImages dir)
       , fiCountries = extractor gExifCountries
       , fiCities    = extractor gExifCities
       , fiPeople    = extractor gExifPeople
       , fiCover     = folderCoverImage atom dir
       }

-- | The kind that the views of the folders show a folder as: the
-- kind of the event it declares; for a folder that declares nothing,
-- the kind of event it looks like, if any ('folderHint'); and a
-- day-to-day folder for the others, a folder declared day-to-day
-- among them. So the folders shown as events are the highlighted
-- ones ('Repository.Build.folderHighlighted').
folderKind :: PicDir -> FolderKind
folderKind dir =
  case pdEvent dir of
    Tagged _ event -> EventFolder (eventKind event)
    DayToDay {}    -> DayToDayFolder
    Unreviewed     -> maybe DayToDayFolder (EventFolder . hintKind) (folderHint dir)

-- | Whether the views show the folder as an event (see 'folderKind').
fiIsEvent :: FolderInfo -> Bool
fiIsEvent = (/= DayToDayFolder) . fiKind

-- | The number of untracked files of a folder to warn about: all but
-- the file that says what the folder is (an event, or day-to-day),
-- which is there on purpose. Any other file of that name is counted
-- like any other file: one that the scan couldn't use, or a second
-- one, in another of the folder's directories.
fiUntracked :: FolderInfo -> Int
fiUntracked FolderInfo{fiFolder = dir} =
  sUntracked (pdStats dir) -
  (length (pdUntracked dir) - length (folderOwnUntracked dir))

-- | The untracked files of a folder that belong to none of its
-- images, without the file that says what the folder is (an event,
-- or day-to-day).
folderOwnUntracked :: PicDir -> [Repository.File]
folderOwnUntracked dir =
  filter (not . declaresEvent) (pdUntracked dir)
  where declaring = curationFile (pdEvent dir)
        declaresEvent file =
          declaring == Just (TS.fromString (fileFullPath file))

-- | A count (with its thousands separated) and its noun, which is
-- the first one given for a count of one, and the second otherwise.
counted :: Int -> Text -> Text -> Text
counted n one several =
  sformat (commas % " " % stext) n (if n == 1 then one else several)

countedFolders, countedEvents, countedPictures :: Int -> Text
countedFolders n = counted n "folder" "folders"
countedEvents n = counted n "event" "events"
countedPictures n = counted n "picture" "pictures"

-- | What a folder's images are: how many pictures and how many
-- movies, leaving out a kind it has none of.
folderContents :: FolderInfo -> Text
folderContents FolderInfo{..} =
  case parts of
    [] -> countedPictures 0
    _  -> intercalate ", " parts
  where
    pictures = fiPics - fiMovies
    parts = [ countedPictures pictures | pictures > 0 ] ++
            [ counted fiMovies "movie" "movies" | fiMovies > 0 ]

-- | The results of a search for folders, as both views of the folders
-- list need them.
data FoldersPage = FoldersPage
  { fpConfig  :: !Config
  , fpFolderR :: !(ShortText -> Route App)
    -- ^ Where the links to a folder lead (see 'getFolderRoute').
  , fpParams  :: !UrlParams
  , fpAtom    :: !Atom
  , fpSearch  :: !Text
  , fpFolders :: ![FolderInfo]
    -- ^ By day, then by name (see 'foldersFoundByDay').
  , fpStats   :: !Stats
  , fpSteps   :: !(Maybe SearchSteps)
    -- ^ Where the search steps to (see 'folderSearchSteps').
  }

foldersPage :: Handler FoldersPage
foldersPage = do
  (_, config, params, atom, search_string, pics) <- searchContext
  folderR <- getFolderRoute
  let folders = foldersFoundByDay atom pics
  return FoldersPage
    { fpConfig  = config
    , fpFolderR = folderR
    , fpParams  = params
    , fpAtom    = atom
    , fpSearch  = search_string
    , fpFolders = map (folderInfo atom) folders
    , fpStats   = foldl' sumStats zeroStats $ map pdStats folders
    , fpSteps   = folderSearchSteps pics atom
    }

-- | The top of both views of the folders list: the title, the summary
-- of the folders found, and the bar with the tabs of the views and
-- the given tools.
foldersHead :: FoldersView -> FoldersPage -> Widget -> Widget
foldersHead view FoldersPage{..} tools = do
  let stats = fpStats
      params = fpParams
      search_string = fpSearch
      numFolders = length fpFolders
      numEvents = length $ filter fiIsEvent fpFolders
      pictures = sum $ map fiPics fpFolders
      years = map (pdYear . fiFolder) fpFolders
      yearSpan = case (minimumMay years, maximumMay years) of
        (Just a, Just b) | a == b    -> Just (tshow a)
                         | otherwise -> Just (tshow a <> " – " <> tshow b)
        _                            -> Nothing
      (totalSize, sizeDetails) = statsSizes stats
      withUntracked = length $ filter ((> 0) . fiUntracked) fpFolders
      tab v icon label =
        ViewTab (v == view) (foldersViewRoute v, params) icon label Nothing
      tabs = [ tab FoldersCovers "fa-solid fa-grip" "Covers"
             , tab FoldersList "fa-solid fa-list" "List"
             ]
  $(widgetFile "foldershead")

-- | The keys of both views of the folders list, also when the search
-- finds no folders.
foldersPageKeys :: FoldersPage -> Widget
foldersPageKeys FoldersPage{..} = pageKeys $ do
  viewerKey findsPictures fpParams
  gridKey findsPictures fpParams
  listKey findsPictures fpParams
  where findsPictures = atomFindsFiles fpAtom

-- | The menu leading to the pictures that the page's search finds, in
-- each of their views. These aren't always the pictures of the
-- folders shown (a search by a person finds the folders with pictures
-- of that person, and only those pictures), and a search that can
-- only find folders (by their events) has no pictures to lead to.
picturesMenu :: UrlParams -> Atom -> Widget
picturesMenu params atom =
  [whamlet|
    <div .btn-group>
      $if atomFindsFiles atom
        <button type="button" .btn .btn-sm .btn-outline-secondary .dropdown-toggle
                data-bs-toggle="dropdown" aria-expanded="false" title="The pictures that this search finds">
          <span .fa-regular .fa-images aria-hidden="true">
          <span .d-none .d-sm-inline>Pictures
        <ul .dropdown-menu .dropdown-menu-end>
          <li>
            <a .dropdown-item href="@?{(BrowseImagesR 0, params)}">
              <span .fa-solid .fa-grip .fa-fw aria-hidden="true">
              As a grid
          <li>
            <a .dropdown-item href="@?{(SearchViewR, params)}">
              <span .fa-regular .fa-image .fa-fw aria-hidden="true">
              One by one
          <li>
            <a .dropdown-item href="@?{(ListImagesR, params)}">
              <span .fa-solid .fa-list .fa-fw aria-hidden="true">
              As a list
      $else
        <button type="button" .btn .btn-sm .btn-outline-secondary disabled
                title=#{foldersOnlyMessage}>
          <span .fa-regular .fa-images aria-hidden="true">
          <span .d-none .d-sm-inline>Pictures
  |]

-- | What the header of a group of folders says about them: how many
-- they are, how many of them are events, and their pictures.
groupSummary :: [FolderInfo] -> Text
groupSummary folders =
  let events = length $ filter fiIsEvent folders
  in intercalate " · " $
       [ countedFolders (length folders) ] ++
       [ countedEvents events | events > 0 ] ++
       [ countedPictures . sum $ map fiPics folders ]

-- | The id of a group of the folders list, a year or a month of one,
-- to jump to it by.
--
-- The list's script finds the rows of a group by the same names (see
-- @groupOfFragment@ in @js/folders-logic.ts@, and the @data-month@ of
-- the rows in 'getListFoldersR').
groupId :: Integer -> Maybe Int -> Text
groupId year Nothing = sformat ("y" % int) year
groupId year (Just month) =
  sformat ("m" % int % "-" % left 2 '0') year month

monthName :: Int -> Text
monthName month =
  pack . formatTime defaultTimeLocale "%B" $ fromGregorian 2000 month 1

-- | The cover of a folder in the covers view. The folders folded into
-- their month's item are there too, hidden, for the page's filters
-- to show. The picture and the name are the link; the line below
-- them isn't, so that its parts can say more when pointed at.
folderTile :: FoldersPage -> Bool -> FolderInfo -> Widget
folderTile FoldersPage{..} folded info@FolderInfo{..} = do
  renderer <- getUrlRenderParams
  let name = pdName fiFolder
      aspect = do
        (width, height) <- fiCover >>= displaySizeForImage
        Just (fromIntegral width / fromIntegral height :: Double)
      year :: Text
      year = pack $ formatTime defaultTimeLocale ", %Y" fiDay
      style :: Text
      style = maybe "" (sformat ("--ar: " % fixed 4)) aspect
      coverAttrs img =
        let ar = fromMaybe defaultAspect aspect
            box = if folded then FoldedTile else CoverTile
        in previewAttrs fpConfig renderer img (coverSizes box ar)
      untracked = fiUntracked info
      untrackedFiles = counted untracked "untracked file" "untracked files"
      contents = folderContents info
  [whamlet|
    <div .folder-tile :folded:.folded :folded:hidden style="#{style}"
         data-name="#{fiName}" data-kind="#{folderKindData fiKind}" data-pics="#{fiPics}">
      <a .tile-link href="@?{(fpFolderR name, fpParams)}" title="#{fiName}">
        <div .cover>
          $maybe img <- fiCover
            <img *{coverAttrs img} loading="lazy" alt="">
          $nothing
            <span .no-cover .fa-regular .fa-folder aria-hidden="true">
        <div .tile-name>#{fiTitle}
      <div .tile-info>
        $if fiIsEvent info
          <span .kind-icon class="#{folderKindIcon fiKind}" role="img" title="#{folderKindName fiKind}" aria-label="#{folderKindName fiKind}">
        $# The year right after the day, with no space between them.
        <span>#{showDay False fiDay}<span class="tile-year">#{year}</span>
        $if fiDays > 1
          \ · #{fiDays} days
        \ · #
        <span .tile-count title="#{contents}">
          <span .fa-regular .fa-images aria-hidden="true">
          <span aria-hidden="true">#{sformat commas fiPics}
          <span .visually-hidden>#{contents}
        $if untracked > 0
          \ #
          <span .fa-solid .fa-triangle-exclamation .text-warning role="img" title="#{untrackedFiles}" aria-label="#{untrackedFiles}">
  |]

-- | The box for filtering the page's folders by name, which the
-- page's script does (see @js/folders.ts@).
nameFilter :: Widget
nameFilter = [whamlet|
  <input #folder-filter .form-control .form-control-sm .name-filter type="search"
         placeholder="Filter folders" aria-label="Filter folders by name">
  |]

-- | The item standing for the folded folders of a month: a few of
-- their covers, and how many they are. It leads to them in the list
-- view, which is then not remembered as the view to show next time
-- (see 'keepViewParam'): the list is where these folders are, not the
-- view that was chosen.
foldedTile :: FoldersPage -> Text -> [FolderInfo] -> Widget
foldedTile FoldersPage{..} anchor folded = do
  renderer <- getUrlRenderParams
  let covers = take 4 $ mapMaybe fiCover folded
      pictures = sum $ map fiPics folded
      coverAttrs img =
        let ar = maybe defaultAspect (\(width, height) -> fromIntegral width / fromIntegral height)
                   (displaySizeForImage img)
        in previewAttrs fpConfig renderer img (coverSizes MosaicCover ar)
  [whamlet|
    <a .folder-tile .rest-tile href="@?{(ListFoldersR, fpParams ++ [(keepViewParam, "1")])}##{anchor}"
       title="Show these folders in the list">
      <div .cover .mosaic>
        $forall img <- covers
          <img *{coverAttrs img} loading="lazy" alt="">
      <div .tile-name>#{sformat commas (length folded)} day-to-day
      <div .tile-info>#{countedPictures pictures}
  |]

-- | The tools of the folders list's bar: the box filtering by name,
-- the switch between the events and all the folders if asked for (set
-- to the events or not), the menu jumping to a group of the folders,
-- and the menu of their pictures.
foldersTools :: FoldersPage -> [YearGroup FolderInfo] -> Maybe Bool -> Widget
foldersTools FoldersPage{..} groups eventsSwitch = do
  let -- Where the page can jump to: the years or, for a single one,
      -- its months.
      jumps :: [(Text, Text)]
      jumps = case groups of
        [YearGroup year monthGroups] ->
          [ (monthName month, groupId year (Just month))
          | MonthGroup month _ <- monthGroups ]
        _ -> [ (tshow year, groupId year Nothing)
             | YearGroup year _ <- groups ]
      pressed :: Bool -> Text
      pressed active = if active then "true" else "false"
  $(widgetFile "folderstools")

-- | Where the page's script says what the filters found, with the
-- ways back: hidden until a filter is set.
filterStatus :: Widget
filterStatus = [whamlet|
  <div #folder-filter-status .filter-status role="status" hidden>
    <span .filter-count>
    <button type="button" .btn .btn-sm .btn-link .filter-clear>Clear
    <span .filter-more hidden>
      <span .filter-more-count>
      <button type="button" .btn .btn-sm .btn-link .filter-all>Show all
  |]

getBrowseFoldersR :: Handler Html
getBrowseFoldersR = do
  page@FoldersPage{..} <- foldersPage
  let groups = groupFolders fiDay fiIsEvent fpFolders
      multiYear = length groups > 1
      -- The kinds that the page's folders have, each with the number
      -- of its folders: what the page can be filtered by.
      kinds :: [(FolderKind, Int)]
      kinds = [ (kind, number)
              | kind <- folderKinds
              , let number = length $ filter ((== kind) . fiKind) fpFolders
              , number > 0 ]
      tools = foldersTools page groups Nothing
  defaultLayout $ do
    setHtmlTitle "Folders"
    $(widgetFile "browsefolders")

getListFoldersR :: Handler Html
getListFoldersR = do
  page@FoldersPage{..} <- foldersPage
  let groups = groupFolders fiDay fiIsEvent fpFolders
      -- The list is of the events alone, at first, where the covers
      -- view folds the other folders: these are too many to look for
      -- the events among them. The switch is of use only with both.
      folding = not $ all (all (null . mgFolded) . ygMonths) groups
      eventsSwitch
        | all fiIsEvent fpFolders || not (any fiIsEvent fpFolders) = Nothing
        | otherwise = Just folding
      tools = foldersTools page groups eventsSwitch
      firstpic = formatTime defaultTimeLocale "%Y-%m-%d" . fiDay
      -- The pictures of the rows are the thumbnails of the covers of
      -- the other view, cropped by the style sheet.
      coversize = cfgThumbnailSize fpConfig
      -- What the page's script filters and finds the rows by. The
      -- kind is named as 'folderKindData' names it (the script knows the
      -- name of the day-to-day folders, @DAY_TO_DAY@), and the month
      -- as in the ids of the groups (see 'groupId').
      rowAttrs :: FolderInfo -> [(Text, Text)]
      rowAttrs f =
        [ ("data-name", fiName f)
        , ("data-kind", folderKindData (fiKind f))
        , ("data-pics", tshow (fiPics f))
        , ("data-month", pack (formatTime defaultTimeLocale "%Y-%m" (fiDay f)))
        ]
  defaultLayout $ do
    setHtmlTitle "Folders"
    $(widgetFile "listfolders")

getListImagesR :: Handler Html
getListImagesR = do
  (ctx, config, params, atom, search_string, _) <- searchContext
  (results, steps) <- liftIO $ searchImagesAndSteps ctx atom
  let images = Map.elems (fst results)
  foldersR <- getFoldersRoute
  let thumbsize = cfgThumbnailSize config
      findsPictures = atomFindsFiles atom
      shortcuts = do
        viewerKey findsPictures params
        gridKey findsPictures params
        foldersKey params
  defaultLayout $ do
    setHtmlTitle "Listing images"
    $(widgetFile "listimages")
