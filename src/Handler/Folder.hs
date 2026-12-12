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

module Handler.Folder
  ( getFolderR
  , getFolderListR
  , getFolderDetailsR
  , folderNeighbours
  ) where

import           Control.Monad        (mfilter)
import           Exif
import           Handler.FolderGroups
import           Handler.List         (FolderInfo (..), counted,
                                       countedPictures, fiIsEvent,
                                       fiUntracked, folderInfo,
                                       folderOwnUntracked)
import           Handler.Utils
import           Handler.Widgets
import           Import
import           Indexer              (Atom, Symbol (..),
                                       folderSearchFunction,
                                       searchShowsImage, symbolName)
import           Repository
import           Repository.Build     (folderHint)

import           Data.Aeson.Text      (encodeToLazyText)
import qualified Data.Map.Strict      as Map
import qualified Data.Set             as Set
import qualified Data.Text            as Text
import qualified Data.Text.Short      as TS
import           Data.Time.LocalTime  (LocalTime (localDay))

-- | Shows what a folder's @corydalis.yaml@ says about its event, or,
-- without one, whether the folder looks like an event.
showFolderEvent :: (FilePath -> Text) -> EventCuration -> Maybe EventHint -> Widget
showFolderEvent _ Unreviewed Nothing =
  [whamlet|This folder is not associated with an event.|]
showFolderEvent _ Unreviewed (Just hint) =
  [whamlet|
    <div .mb-2>No event is declared for this folder.
    <div .text-muted>#{hintDescription hint}
  |]
showFolderEvent showPath (DayToDay path) _ =
  [whamlet|
    <div .mb-2>This folder is day-to-day, not an event.
    <div .text-muted>This is declared in #
      <span .monolight>#{quoteMarkup $ showPath $ TS.toString path}
      .
  |]
showFolderEvent showPath (Tagged path ev) _ = do
  let kind = EventFolder (eventKind ev)
      kindLabel = folderKindName kind
      kindClasses = folderKindIcon kind
      eventNameText = TS.toText (eventName ev)
      -- Plain names: no search finds an event by its people.
      people = Text.intercalate ", " . map (formatPerson True) $ eventPeople ev
  [whamlet|
    <div .mb-2>
      <span>
        <span>
          <span class="#{kindClasses}" aria-hidden=true>
        #{kindLabel}:
      <span>#{eventNameText}

    $if null people
      <div .text-muted>No people annotated for this event.
    $else
      <div .mb-2>People: #{people}

    <div .text-muted>This event is declared in #
      <span .monolight>#{quoteMarkup $ showPath $ TS.toString path}
      .
  |]

-- | The text of the link to a folder's event page (to get its
-- @corydalis.yaml@).
eventLinkText :: EventCuration -> Maybe EventHint -> Text
eventLinkText Unreviewed (Just _) = "Declare it"
eventLinkText Unreviewed Nothing  = "Declare an event"
eventLinkText _ _                 = "Change it"

-- | What the views of a folder's page share.
data FolderPage = FolderPage
  { pgName      :: !ShortText
  , pgDir       :: !PicDir
  , pgPrev      :: !(Maybe ShortText)
    -- ^ The folder before this one (see 'folderNeighbours').
  , pgNext      :: !(Maybe ShortText)
    -- ^ The folder after this one.
  , pgConfig    :: !Config
  , pgParams    :: !UrlParams
    -- ^ The search that the request came with, which the page's tabs
    -- and its previous and next buttons keep.
  , pgPicParams :: !(Image -> UrlParams)
    -- ^ The parameters of an image's links, to the viewer and to its
    -- page: the search, if it shows the image (see
    -- 'searchShowsImage'). The folder's page has all the pictures of
    -- the folder, whatever the search, and the viewer refuses an
    -- image that is not part of its search.
  , pgInfo      :: !FolderInfo
  , pgImages    :: ![Image]
    -- ^ All the images of the folder, in the viewer's order.
  , pgSubs      :: ![SubFolder]
    -- ^ The same images by sub-folder: the folder's own first, then
    -- the sub-folders by name (see 'groupBySubFolder').
  }

-- | A sub-folder of the page's folder that has images, or the folder
-- itself for the images directly in it.
data SubFolder = SubFolder
  { sfPath     :: !Text
    -- ^ See 'imageSubFolder'.
  , sfPosition :: !Int
    -- ^ Its place among the sub-folders of the page, from 1: what the
    -- list sorts them by, so that it has them in the grid's order.
  , sfImages   :: ![Image]
    -- ^ All its images, in the viewer's order.
  }

-- | The id that the page's menu finds a sub-folder's images by.
sfAnchor :: SubFolder -> Text
sfAnchor = sformat ("sub-" % int) . sfPosition

-- | The name to show for a sub-folder.
sfLabel :: SubFolder -> Text
sfLabel = subFolderLabel . sfPath

-- | Whether a view of these sub-folders tells them apart: not for the
-- folder's own images alone, as for a folder without sub-folders.
withSubFolders :: [SubFolder] -> Bool
withSubFolders = not . all (Text.null . sfPath)

folderPage :: ShortText -> Handler FolderPage
folderPage name = do
  config <- getConfig
  (pics, dir) <- getPicsAndFolder name
  (params, atom) <- getAtomParams
  let images = sortOn imageTimeKey . Map.elems $ pdImages dir
      inSearch = searchShowsImage atom dir
      (before, after) =
        folderNeighbours pics (if null params then Nothing else Just atom) dir
  return FolderPage
    { pgName      = name
    , pgDir       = dir
    , pgPrev      = before
    , pgNext      = after
    , pgConfig    = config
    , pgParams    = params
    , pgPicParams = if null params
                      -- Without a search, nothing to check.
                      then const []
                      else \img -> if inSearch img then params else []
    , pgInfo      = folderInfo atom dir
    , pgImages    = images
    , pgSubs      = [ SubFolder sub position subImages
                    | (position, (sub, subImages)) <-
                        zip [1 ..] (groupBySubFolder imgName images) ]
    }

-- | The folders before and after a folder. Without a search: among
-- all the folders, by name. Within a search: the nearest folders that
-- the search finds, whether or not it finds the folder itself, in the
-- order of the views of the folders: by date, those without one last,
-- and by name within a day (the views get the folders by name, and
-- 'groupFolders' puts them in the order of their days).
--
-- The search is not run over all the folders: in one pass over them,
-- it is only asked about a folder that is nearer than the nearest
-- found so far on its side. The pass goes outward from the folder by
-- name, as names often follow the dates: the nearest folders by date
-- are then met first, and the search is asked about no folder beyond
-- the first that it finds on each side.
folderNeighbours :: Repository -> Maybe Atom -> PicDir
                 -> (Maybe ShortText, Maybe ShortText)
folderNeighbours pics Nothing dir =
  ( fst <$> Map.lookupLT (pdName dir) (repoDirs pics)
  , fst <$> Map.lookupGT (pdName dir) (repoDirs pics) )
folderNeighbours pics (Just atom) dir =
  bimap (fmap pdName) (fmap pdName) $ foldl' nearer (Nothing, Nothing) outward
  where
    place d = let day = localDay <$> pdTimestamp d
              in (isNothing day, day, pdName d)
    here = place dir
    found = folderSearchFunction atom
    (lower, upper) = Map.split (pdName dir) (repoDirs pics)
    outward = map snd (Map.toDescList lower) ++ Map.elems upper
    -- The nearest folders so far, before and after, with one more
    -- folder taken into account.
    nearer (before, after) d
      | p < here, all ((< p) . place) before, found d = (Just d, after)
      | p > here, all ((> p) . place) after, found d = (before, Just d)
      | otherwise = (before, after)
      where p = place d

-- | The images that browsing shows (see 'isHiddenComponent').
shownImages :: [Image] -> [Image]
shownImages = filter (not . isHiddenComponent)

-- | The images of the folder that browsing shows, in the viewer's
-- order.
pgShown :: FolderPage -> [Image]
pgShown = shownImages . pgImages

-- | The sub-folders with images that browsing shows, with only those.
pgShownSubs :: FolderPage -> [SubFolder]
pgShownSubs page =
  [ sub { sfImages = visible }
  | sub <- pgSubs page
  , let visible = shownImages (sfImages sub), not (null visible) ]

-- | The name to show for a sub-folder (see 'imageSubFolder').
subFolderLabel :: Text -> Text
subFolderLabel ""  = "Top level"
subFolderLabel sub = sub

-- | The names counted by a folder's statistics, the most frequent
-- first.
frequentNames :: NameStats SymbolizedItem -> [Text]
frequentNames names =
  map fst . sortOn (\(name, number) -> (Down number, name)) $
  [ (deSymbolizeItem name, number) | (Just name, number) <- Map.toList names ]

-- | How many of the names beyond those linked 'linkedNames' still
-- lists by name; the others it only counts. A folder can have
-- hundreds of names, too many to point at or to listen to.
moreNamesListed :: Int
moreNamesListed = 20

-- | Names as links to their searches, up to a number of them; the
-- rest are counted, and the first 'moreNamesListed' of them listed
-- where pointing at the count shows them (and for screen readers).
linkedNames :: Symbol -> (Text -> Text) -> Int -> [Text] -> Widget
linkedNames symbol showName limit names = do
  let (listed, rest) = splitAt limit names
      numbered = zip [0 :: Int ..] listed
      (named, unnamed) = splitAt moreNamesListed rest
      others = intercalate ", " (map showName named) <>
               (if null unnamed then ""
                else " and " <> counted (length unnamed) "other" "others")
  -- Without the line breaks that templates put after a tag by
  -- default: one would be a space before each comma.
  [whamlet|
    $newline never
    $forall (position, name) <- numbered
      $if position > 0
        , #
      <a href="@?{(SearchR, [(symbolName symbol, name)])}">#{showName name}
    $if not (null rest)
      \ #
      <span .more-names title="#{others}">
        and #{length rest} more
        <span .visually-hidden>: #{others}
  |]

-- | The top of a folder's page: the folder's name between the links
-- to its neighbours, a line summing the folder up, and the bar with
-- the tabs of the page's views and its tools (as for the folders
-- list, see @foldersHead@ in "Handler.List").
folderHead :: FolderView -> FolderPage -> Widget
folderHead view page@FolderPage{..} = do
  let stats = pdStats pgDir
      range = bimap localDay localDay <$> sDateRange stats
      dates = uncurry (showDayRange True) <$> range
      groupExif = pdExif pgDir
      cities = frequentNames (gExifCities groupExif)
      countries = frequentNames (gExifCountries groupExif)
      people = frequentNames (gExifPeople groupExif)
      -- The name of the event, if declared and not just the folder's.
      eventTitle = mfilter (/= pgName) $ eventName <$> taggedEvent (pdEvent pgDir)
      showPerson = formatPerson True . TS.fromText
      subFolders = length $ filter (not . Text.null . sfPath) pgSubs
      (totalSize, sizeDetails) = statsSizes stats
      untracked = fiUntracked pgInfo
      -- The warning leads to the details for what they have, which is
      -- no reason to show the next folder's details too.
      untrackedParams = pgParams ++ [(keepViewParam, "1")]
      kindClasses = folderKindIcon (fiKind pgInfo)
      tab v = ViewTab (v == view) (folderViewRoute v pgName, pgParams)
      tabs = [ tab FolderGrid "fa-solid fa-grip" "Grid" Nothing
             , tab FolderList "fa-solid fa-list" "List" Nothing
             , tab FolderDetails "fa-solid fa-circle-info" "Details" $
                 if untracked > 0
                   then Just (untracked, counted untracked "untracked file" "untracked files")
                   else Nothing
             ]
      tools = folderTools view page
  $(widgetFile "folderhead")

-- | The tools of a folder's page: a menu jumping to a sub-folder, in
-- the views of the pictures, and the link showing the pictures one by
-- one, from the first.
folderTools :: FolderView -> FolderPage -> Widget
folderTools view page@FolderPage{..} = do
  let subs = case view of
        FolderGrid    -> pgShownSubs page
        FolderList    -> pgSubs
        FolderDetails -> []
      jumps = [ (sfLabel sub, sfAnchor sub) | sub <- subs ]
      start = listToMaybe (pgShown page)
  [whamlet|
    ^{jumpMenu jumps}
    $maybe img <- start
      <a .btn .btn-sm .btn-outline-secondary .slideshow href="@?{(ViewR pgName (imgName img), pgPicParams img)}"
         title="View the pictures one by one, from the first" aria-label="Slideshow">
        <span .fa-solid .fa-play aria-hidden="true">
        <span .d-none .d-sm-inline>Slideshow
    $nothing
      <button type="button" .btn .btn-sm .btn-outline-secondary .slideshow disabled aria-label="Slideshow">
        <span .fa-solid .fa-play aria-hidden="true">
        <span .d-none .d-sm-inline>Slideshow
  |]

-- | What the header of a sub-folder's pictures says about them: their
-- days (without the year, which the page's summary has), their three
-- most frequent cities, and their number.
subFolderSummary :: [Image] -> Text
subFolderSummary images =
  let days = map localDay $ mapMaybe imageLocalDate images
      range = showDayRange False <$> minimumMay days <*> maximumMay days
      cities = take 3 . map (deSymbolizeItem . fst) .
               sortOn (\(city, number) -> (Down number, deSymbolizeItem city)) .
               countItems $ mapMaybe (exifCity . imgExif) images
      places = if null cities then Nothing else Just (intercalate ", " cities)
  in intercalate " · " $
       catMaybes [range, places] ++ [countedPictures (length images)]

-- | The grid view of a folder: all its pictures (as browsing shows
-- them), in one page, sub-folder by sub-folder.
getFolderR :: ShortText -> Handler Html
getFolderR name = do
  page@FolderPage{..} <- folderPage name
  let groups = pgShownSubs page
      -- A folder without sub-folders needs no header for its only
      -- group.
      withHeads = withSubFolders groups
  defaultLayout $ do
    setHtmlTitle $ "folder " <> TS.toText name
    $(widgetFile "folder")

-- | How a picture was exposed, as far as known: the shutter speed,
-- the aperture and the sensitivity.
exposureParts :: Exif -> [Html]
exposureParts Exif{..} = catMaybes
  [ toHtml . (<> "s") . deSymbolizeItem <$> exifSSpeedDesc
  , fNumber . sformat shortest <$> exifAperture
  , toHtml . sformat ("ISO " % int) <$> exifISO
  ]

-- | How a picture was exposed (see 'exposureParts'), in one line.
showExposure :: Exif -> Html
showExposure = intercalate " · " . exposureParts

-- | A rating, as stars.
ratingStars :: Int -> Text
ratingStars rating = Text.replicate rating "★"

-- | The day and the time of day an image was taken at, both as the
-- table of images sorts them, and the day as shown next to a name.
imageTaken :: Image -> Maybe (Text, Text, Text)
imageTaken img = do
  time <- imageLocalDate img
  let fmt f = pack $ formatTime defaultTimeLocale f time
  return (fmt "%Y-%m-%d", fmt "%H:%M:%S", fmt "%-d %b %Y")

-- | What a row of the list says under the name where there is no
-- room for its columns: the day, the camera and the exposure, as far
-- as known.
rowSummary :: Maybe (Text, Text, Text) -> Maybe ShortText -> Exif -> Html
rowSummary taken camera exif =
  intercalate " · " $
    map toHtml (filter (not . Text.null)
                  [maybe "" (\(_, _, day) -> day) taken, maybe "" TS.toText camera])
    ++ exposureParts exif

-- | The list view of a folder: all its images, as a table.
getFolderListR :: ShortText -> Handler Html
getFolderListR name = do
  page@FolderPage{..} <- folderPage name
  let withSubs = withSubFolders pgSubs
      withRating = any ((> 0) . fromMaybe 0 . exifRating . imgExif) pgImages
      -- The columns before the date: picture, name and, with
      -- sub-folders, theirs.
      subColumn = 2 :: Int
      dateColumn = if withSubs then 3 else 2 :: Int
      sortColumns :: [[Int]]
      sortColumns = [ [subColumn, 0] | withSubs ] ++ [[dateColumn, 0], [1, 0]]
      sortColumnsEnc = encodeToLazyText (toJSON sortColumns)
      -- The rows' pictures are thumbnails, which the style sheet fits
      -- in a square.
      thumbsize = cfgThumbnailSize pgConfig
      rows = [ (img, imgExif img, sub) | sub <- pgSubs, img <- sfImages sub ]
  defaultLayout $ do
    setHtmlTitle $ "folder " <> TS.toText name
    $(widgetFile "folderlist")

-- | The details view of a folder: what is known about the folder
-- itself (its storage, event, dates, people, contents, sizes,
-- untracked files, cameras and lenses).
getFolderDetailsR :: ShortText -> Handler Html
getFolderDetailsR name = do
  page@FolderPage{..} <- folderPage name
  showPath <- getStoragePathRenderer
  let dir = pgDir
      allpaths = map (showPath . TS.toString) $ pdMainPath dir:pdSecPaths dir
      stats = pdStats dir
      people = sPeople stats
      daterange = sDateRange stats
      fc = folderClassFromStats stats
      exifs = map imgExif pgImages
      cameras = countItems . map (fmap deSymbolizeItem' . exifCamera) $ exifs
      lenses = countItems . map exifLens $ exifs
      event = pdEvent dir
      hint = folderHint dir
      untracked = folderOwnUntracked dir
  defaultLayout $ do
    setHtmlTitle $ "folder " <> TS.toText name
    $(widgetFile "folderdetails")
