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

-- | An image's page, in three views: an overview (a preview, the main
-- fields with the files they come from, and the files), its metadata
-- compared between its files, and its full record.
module Handler.Image
  ( getImageR
  , getImageMetadataR
  , getImageRecordR
  ) where

import qualified Data.Set           as Set
import qualified Data.Text          as Text
import qualified Data.Text.Short    as TS

import           Exif
import           Handler.ExifSources
import           Handler.List       (counted)
import           Handler.PageKeys
import           Handler.Utils
import           Handler.Widgets
import           Import
import           Indexer            (Symbol (..))
import           Repository
import           Repository.Names   (rangeName, rangeSize)
import           Utils.Timestamp    (zonedTimestamp)

-- | The views of an image's page.
data ImageView
  = ImageOverview
  | ImageMetadata
  | ImageRecord
  deriving (Eq)

-- | The address of a view of an image's page.
imageViewRoute :: ImageView -> ShortText -> ImageName -> Route App
imageViewRoute ImageOverview = ImageR
imageViewRoute ImageMetadata = ImageMetadataR
imageViewRoute ImageRecord   = ImageRecordR

-- | What all views of an image's page show.
data ImagePage = ImagePage
  { ipImage   :: !Image
  , ipParams  :: !UrlParams
    -- ^ The search that the page goes by (see 'viewerSearch'), if it
    -- was reached with one, whether or not it finds the image; kept by
    -- the links to its neighbours, to its other views, to its folder
    -- and to the viewer.
  , ipPrev    :: !(Maybe (ShortText, ImageName))
    -- ^ The folder and the name of the previous image, if any (see
    -- 'imagePage').
  , ipNext    :: !(Maybe (ShortText, ImageName))
    -- ^ Those of the next image.
  , ipSources :: !ImageExifSources
    -- ^ Where its exif comes from (see 'imageExifSources').
  , ipAllowed :: !(Symbol -> Bool)
    -- ^ Which symbols the user may see (see 'getSymbolAccess').
  }

-- | Reads what the views of an image's page need.
imagePage :: ShortText -> ImageName -> Handler ImagePage
imagePage folder iname = do
  dir <- getFolder folder
  img <- getFolderImage dir iname
  (given, atom) <- getAtomParams
  allowed <- getSymbolAccess
  -- The previous and next images: within a search, the pictures that
  -- the viewer goes by (see 'viewerSearch'), in its order (see
  -- 'imageNeighbours'); without one, the images of the folder, by
  -- time.
  (params, (prev, next)) <-
    if null given
      then do
        let images = pdTimeSort dir
            tkey = imageTimeKey img
            inFolder = (folder,) . snd
        return ([], ( inFolder <$> Set.lookupLT tkey images
                    , inFolder <$> Set.lookupGT tkey images ))
      else do
        (params, results) <- viewerSearch atom
        let neighbours = imageNeighbours results dir img
            place i = (imgParent i, imgName i)
        return ( params
               , (place <$> nbPrev neighbours, place <$> nbNext neighbours) )
  return ImagePage
    { ipImage = img
    , ipParams = params
    , ipPrev = prev
    , ipNext = next
    , ipSources = imageExifSources (pdImages dir) img
    , ipAllowed = allowed
    }

-- | The fields the user may see: all but the warnings, which only users
-- who may see problems ('TProblem') see, as they can name paths on the
-- server.
shownFields :: ImagePage -> [ExifField]
shownFields ImagePage{..} =
  [ field | field <- [minBound .. maxBound]
          , field /= FieldWarnings || ipAllowed TProblem ]

-- | The files of an image, each with what it is: those its exif comes
-- from, in the order of the merge, then the untracked ones.
imageFiles :: ImagePage -> [(Text, File)]
imageFiles ImagePage{..} =
  [ (roleLabel (srcRole source), file)
  | source <- iesSources ipSources, Just file <- [srcFile source] ] ++
  map ("Untracked",) (imgUntracked ipImage)

-- | The top of each view of an image's page: the image's name between
-- the links to its neighbours, a line summing it up, and the tabs of
-- the views (as for a folder's page, see @folderHead@ in
-- "Handler.Folder").
imageHead :: ImageView -> ImagePage -> Widget
imageHead view page@ImagePage{..} = do
  folderR <- handlerToWidget getFolderRoute
  let img = ipImage
      folder = imgParent img
      exif = iesExif ipSources
      captured = exifTimeHtml <$> exifCreateDate exif
      city = maybeDesymbolizeItem' (exifCity exif)
      country = maybeDesymbolizeItem' (exifCountry exif)
      equipment = Text.intercalate " + " $ catMaybes
        [ deSymbolizeItem <$> exifCamera exif
        , fieldText FieldLensName exif <|> fieldText FieldLensSpec exif ]
      files = imageFiles page
      size = sum (map (Repository.fileSize . snd) files)
      kind = mediaLabel (imgType img) <> ", " <> showImageStatus (imgStatus img)
      softMaster = flagsSoftMaster (imgFlags img)
      neighbour = uncurry (imageViewRoute view)
      tab v = ViewTab (v == view) (imageViewRoute v folder (imgName img), ipParams)
      tabs = [ tab ImageOverview "fa-regular fa-image" "Overview" Nothing
             , tab ImageMetadata "fa-solid fa-code-compare" "Metadata by file" Nothing
             , tab ImageRecord "fa-solid fa-list" "Record" Nothing
             ]
      -- The search of the page finds pictures (see 'ipParams').
      shortcuts = do
        keyTo "v" "This picture in the viewer"
          (ViewR folder (imgName img), ipParams)
        folderGridKey folder ipParams
        folderListKey folder ipParams
        gridKey True ipParams
        listKey True ipParams
        foldersKey ipParams
        keyTo "u" "Up to the folder" (folderR folder, ipParams)
  setHtmlTitle $ "image " <> TS.toText folder <> "/" <> TS.toText (unImageName (imgName img))
  $(widgetFile "imagehead")

-- | What an image is, in words.
mediaLabel :: MediaType -> Text
mediaLabel MediaImage   = "Picture"
mediaLabel MediaMovie   = "Movie"
mediaLabel MediaUnknown = "Unknown type"

-- | How many names the image page lists, at most, for the components
-- of a composite image or the composite images covering a component.
linkListCap :: Int
linkListCap = 10

-- | The names of a list shown on the image page: the first
-- 'linkListCap' ones, each with whether it is the last one shown (to
-- separate them), and how many more there are.
cappedList :: [a] -> ([(a, Bool)], Int)
cappedList xs =
  let (firstNames, rest) = splitAt linkListCap xs
  in (zip firstNames [i == length firstNames | i <- [1..]], length rest)

-- | A row of the main fields of the overview: its label, the image's
-- value (none if it has none), and the fields it shows, whose sources
-- it names.
data KeyRow = KeyRow
  { krLabel  :: !Text
  , krValue  :: !(Maybe Widget)
  , krFields :: ![ExifField]
  }

-- | The main fields of an image, in two columns: what was taken, when
-- and where (the date, place, people, keywords, title, caption and
-- rating), and how (the camera, lens, exposure, size and
-- orientation).
keyRows :: Exif -> ([KeyRow], [KeyRow])
keyRows exif@Exif{..} =
  ( [ KeyRow "Captured" (toWidget . exifTimeHtml <$> exifCreateDate) [FieldCreateDate]
    , KeyRow "Location" place [FieldCountry, FieldProvince, FieldCity, FieldLocation]
    , KeyRow "People" people [FieldPeople]
    , KeyRow "Keywords" (plain FieldKeywords) [FieldKeywords]
    , KeyRow "Title" (plain FieldTitle) [FieldTitle]
    , KeyRow "Caption" (plain FieldCaption) [FieldCaption]
    , KeyRow "Rating" (plain FieldRating) [FieldRating]
    ]
  , [ KeyRow "Camera" camera [FieldCamera, FieldMake]
    , uncurry (KeyRow "Lens") lens
    , KeyRow "Exposure" (joined [ plain FieldSSpeedDesc
                                , toWidget . fNumber <$> field FieldAperture
                                , toWidget . ("ISO " <>) <$> field FieldISO ])
        [FieldSSpeedDesc, FieldAperture, FieldISO]
    , KeyRow "Focal length" focalLength [FieldFocalLength, FieldFL35mm]
    , KeyRow "Flash" (joined [plain FieldFlashSource, plain FieldFlashMode])
        [FieldFlashSource, FieldFlashMode]
    , KeyRow "Size" size [FieldWidth, FieldHeight, FieldMegapixels]
    , KeyRow "Orientation" (plain FieldOrientation) [FieldOrientation]
    ]
  )
  where
    field f = fieldText f exif
    plain f = toWidget . toHtml <$> field f
    -- The parts that are there, separated by commas.
    joined parts =
      case catMaybes parts of
        [] -> Nothing
        present -> Just $ sequence_ (intersperse (toWidget (toHtml (", " :: Text))) present)
    search symbol value = [whamlet|<a href="@?{(SearchR, valueSearchParams symbol (Just value))}">#{value}|]
    placeParts = [ search symbol . deSymbolizeItem <$> value
                 | (symbol, value) <- [ (TCountry, exifCountry), (TProvince, exifProvince)
                                      , (TCity, exifCity), (TLocation, exifLocation) ] ]
    place = case catMaybes placeParts of
      [] -> Nothing
      present -> Just $ sequence_ (intersperse [whamlet|<span .px-1>›|] present)
    people
      | null exifPeople = Nothing
      | otherwise = Just $ sequence_ $ intersperse (toWidget (toHtml (", " :: Text)))
          [ [whamlet|<a href="@?{(SearchR, valueSearchParams TPerson (Just name))}">#{formatPerson True (TS.fromText name)}|]
          | name <- map deSymbolizeItem (toList exifPeople) ]
    make = deSymbolizeItem <$> exifMake
    camera =
      case exifCamera of
        Just name -> Just [whamlet|
          $newline never
          <a href=@{CameraInfoR (deSymbolizeItem' name)}>#{deSymbolizeItem name}
          $maybe m <- make
            \ (#{m})
          |]
        Nothing -> toWidget . toHtml <$> make
    -- The lens's name (the merge already took its specification if
    -- the name is a placeholder), else its specification, and the
    -- field it shows.
    lens =
      case (field FieldLensName, field FieldLensSpec) of
        (Just name, _) ->
          (Just [whamlet|<a href=@{lensInfoRoute exifLens}>#{name}|], [FieldLensName])
        (Nothing, Just spec) -> (Just (toWidget (toHtml spec)), [FieldLensSpec])
        (Nothing, Nothing) -> (Nothing, [FieldLensName])
    focalLength =
      case (field FieldFocalLength, field FieldFL35mm) of
        (Just fl, Just ff) | fl /= ff -> Just (toWidget (toHtml (fl <> " (" <> ff <> " equiv.)")))
        (fl, ff) -> toWidget . toHtml <$> (fl <|> ff)
    size =
      case (exifWidth, exifHeight) of
        (Just w, Just h) -> Just . toWidget . toHtml $
          sformat (int % "×" % int) w h <> maybe "" (", " <>) (field FieldMegapixels)
        _ -> plain FieldMegapixels

-- | The overview of an image's page: a preview, the image's main
-- fields with the files they come from (and its warnings, for users
-- who may see problems), how it relates to other images, and its
-- files.
getImageR :: ShortText -> ImageName -> Handler Html
getImageR folder iname = do
  page@ImagePage{..} <- imagePage folder iname
  config <- getConfig
  renderer <- getUrlRenderParams
  files <- liftIO . forM (imageFiles page) $ \(role, file) ->
    (role, file,) <$> zonedTimestamp (fileMTime file)
  let img = ipImage
      modifiedTimes = [ modified | (_, _, modified) <- files ]
      exif = iesExif ipSources
      (keyWhatRows, howRows) = keyRows exif
      -- The exif's warnings, for users who may see problems, if it has
      -- any.
      warningRows = [ KeyRow "Warnings" (Just (toWidget (toHtml warnings))) [FieldWarnings]
                    | ipAllowed TProblem, Just warnings <- [fieldText FieldWarnings exif] ]
      whatRows = keyWhatRows ++ warningRows
      -- Naming the sources only helps if there are several.
      sourcesOf row
        | length (iesSources ipSources) > 1 = sourcesOfFields ipSources (krFields row)
        | otherwise = []
      isFilledIn row = any (`elem` iesFilledIn ipSources) (krFields row)
      preview
        | imgType img == MediaUnknown = Nothing
        | otherwise = Just $ previewAttrs config renderer img
                               "(min-width: 992px) 33vw, 100vw"
      -- A composite image's range (its first and last names, and how
      -- many names it has), and its components.
      compositeRange =
        case imgRole img of
          CompositeOf range _ ->
            Just (rangeName range (irFirst range), rangeName range (irLast range),
                  rangeSize range)
          _ -> Nothing
      (componentsShown, componentsMore) =
        case imgRole img of
          CompositeOf _ components -> cappedList components
          _                        -> ([], 0)
      -- The composite images covering a component.
      (coveringShown, coveringMore) =
        case imgRole img of
          ComponentOf composites -> cappedList (toList composites)
          _                      -> ([], 0)
  defaultLayout $ do
    imageHead ImageOverview page
    $(widgetFile "image")

-- | Whether the image took a source's value.
data CellUse
  = CellTaken
  | CellNotTaken
  | CellAside
    -- ^ A value of the components that the composite image doesn't
    -- take, as it has one of its own (see 'Exif.fillCompositeExif').

-- | The class of a cell of the comparison, by whether the image took its
-- value.
cellClass :: CellUse -> Text
cellClass CellTaken    = "taken"
cellClass CellNotTaken = ""
cellClass CellAside    = "aside"

-- | A cell of the comparison of the metadata: a source's value, and
-- whether the image took it.
data CompareCell = CompareCell
  { ccLabel :: !Text
    -- ^ The source, for a phone's screen (where the cells stack).
  , ccValue :: !(Maybe Html)
  , ccUse   :: !CellUse
  }

-- | A row of the comparison of the metadata.
data CompareRow = CompareRow
  { crLabel  :: !Text
  , crResult :: !(Maybe Html)
  , crSame   :: !Bool
    -- ^ Whether there are several sources and each has the image's
    -- value (the components too, taken or not); the row then says so,
    -- instead of a cell per source.
  , crCells  :: ![CompareCell]
  }

-- | A field's row of the comparison.
compareRow :: Bool -> FieldRow -> CompareRow
compareRow several FieldRow{..} =
  CompareRow
    { crLabel = fieldLabel frField
    , crResult = fieldHtml frField <$> frResult
    , crSame = several && isJust frResult && all ((== frResult) . snd) frCells
    , crCells = [ CompareCell
                    { ccLabel = roleLabel (srcRole source) <> ": " <> srcName source
                    , ccValue = fieldHtml frField <$> value
                    , ccUse = use source
                    }
                | (source, value) <- frCells ]
    }
  where
    use source
      | source `elem` frFrom = CellTaken
      | srcRole source == RoleComponents = CellAside
      | otherwise = CellNotTaken

-- | How a group of the comparison is titled, given whether there are
-- several files (with one, all its values are "the same").
groupTitle :: Bool -> RowGroup -> Text
groupTitle _ GroupFilledIn          = "Inferred from other pictures"
groupTitle _ GroupDiffer            = "Differ between files"
groupTitle _ GroupMissingInSome     = "Missing in some files"
groupTitle True GroupSameInAll      = "Same in all files"
groupTitle False GroupSameInAll     = "In the file"
groupTitle _ GroupNotMerged         = "Each file's own, not merged"
groupTitle _ GroupInNone            = "In no file"

-- | The metadata of an image compared between the sources of its exif
-- (its files, and a composite image's components; see
-- 'imageExifSources'): one column per source, the fields grouped by
-- how they compare.
getImageMetadataR :: ShortText -> ImageName -> Handler Html
getImageMetadataR folder iname = do
  page@ImagePage{..} <- imagePage folder iname
  let sources = iesSources ipSources
      several = length sources > 1
      -- The groups count only the files (the components only for the
      -- values taken from them, see 'rowGroup').
      severalFiles = length (filter ((/= RoleComponents) . srcRole) sources) > 1
      rows = filter ((`elem` shownFields page) . frField) (fieldRows ipSources)
      grouped = [ (groupTitle severalFiles rowsGroup, map (compareRow several) inGroup)
                | rowsGroup <- [minBound .. pred GroupInNone]
                , let inGroup = filter ((== rowsGroup) . rowGroup) rows
                , not (null inGroup) ]
      inNone = [ Text.toLower (fieldLabel (frField row))
               | row <- rows, rowGroup row == GroupInNone ]
      columns = 2 + length sources
      isComposite = any ((== RoleComponents) . srcRole) sources
      hasFilledIn = not (null (iesFilledIn ipSources))
  defaultLayout $ do
    imageHead ImageMetadata page
    $(widgetFile "imagemetadata")

-- | The full record of an image: what the repository knows of it and of
-- each of its files (tracked and untracked), field by field. The
-- image's fields are those merged again ('imageExifSources'), the same
-- as the repository's; the warnings only for users who may see
-- problems.
getImageRecordR :: ShortText -> ImageName -> Handler Html
getImageRecordR folder iname = do
  page@ImagePage{..} <- imagePage folder iname
  showPath <- getStoragePathRenderer
  let img = ipImage
      fields exif = [ (fieldLabel field, fieldHtml field <$> fieldText field exif)
                    | field <- shownFields page ]
      role =
        case imgRole img of
          PlainImage -> "neither a composite image nor a component" :: Text
          CompositeOf range components ->
            sformat ("composite image of " % stext % " to " % stext % ", with " % stext)
              (nameText (rangeName range (irFirst range)))
              (nameText (rangeName range (irLast range)))
              (counted (length components) "component" "components")
          ComponentOf composites ->
            "component of " <> Text.intercalate ", " (map nameText (toList composites))
      nameText = TS.toText . unImageName
  files <- liftIO . forM (imageFiles page) $ \(fileRole, file) -> do
    modified <- zonedTimestamp (fileMTime file)
    changed <- zonedTimestamp (fileCTime file)
    return (fileRole, file, modified, changed)
  defaultLayout $ do
    imageHead ImageRecord page
    $(widgetFile "imagerecord")
