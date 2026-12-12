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
{-# LANGUAGE NoCPP             #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes       #-}
{-# LANGUAGE RecordWildCards   #-}
{-# LANGUAGE TemplateHaskell   #-}
{-# LANGUAGE TupleSections     #-}
{-# LANGUAGE ViewPatterns      #-}

module Handler.Widgets where

import           Data.Aeson.Text     (encodeToLazyText)
import qualified Data.Map.Strict     as Map
import           Data.Ord
import qualified Data.Set            as Set
import qualified Data.Text           as Text
import           Data.Time.Calendar  (addDays, diffGregorianDurationClip)
import           Formatting

import           Data.Time.LocalTime (LocalTime (localDay))
import           Exif
import           Handler.Utils
import           Import
import           Indexer
import           Pics
import           Repository
import           Stats               (DateRange)

showFile :: Repository.File -> Widget
showFile f = do
  showPath <- handlerToWidget getStoragePathRenderer
  $(widgetFile "showfile")

-- | The image standing for a folder in the results of a search, and
-- whether the search itself shows that image (rather than falling back
-- to another picture of the folder). The first of the images browsing
-- shows for the search (a matching hidden component gives its composite
-- images instead, unless the search is about the files) is tried first,
-- then the images that aren't hidden components, so that only such a
-- search can make one the cover; among these, a viewable image is
-- preferred. None for a folder without images.
folderCoverChoice :: Atom -> PicDir -> Maybe (Image, Bool)
folderCoverChoice atom folder =
  let all_images = Map.elems (pdImages folder)
      matching = map (, True) . concatMap (imagesShownForAtom atom folder) $
                   imageSearchFunction atom `filter` all_images
      fallback = map (, False) $ filter (not . isHiddenComponent) all_images
      images = matching ++ fallback
  in listToMaybe $ filter (not . null . allViewableImageFiles . fst) images ++ images

-- | The image standing for a folder in the results of a search (see
-- 'folderCoverChoice').
folderCoverImage :: Atom -> PicDir -> Maybe Image
folderCoverImage atom = fmap fst . folderCoverChoice atom

-- | The cover of a folder in a list (see 'imageBytesForList'), linking
-- to the folder, or to the picture if the search is about the files and
-- shows that picture (the viewer refuses one that isn't part of its
-- search, so a cover that didn't come from the search's matching
-- images links to the folder).
folderCover :: Int -> UrlParams -> Atom -> PicDir -> Widget
folderCover size params atom folder =
  case folderCoverChoice atom folder of
    Nothing  -> toWidget [hamlet|<span .disabled>N/A|]
    Just (img, matched) ->
      -- FIXME: this function is called in a loop, with the same atom, so
      -- atomFindsFiles is called repeatedly. [performance]
      let link_wrapper = if atomFindsFiles atom && matched
            then imageLinkWrapper
            else folderLinkWrapper
      in link_wrapper img params $ imageBytesForList size img

-- | Wraps a widget in a link to an image.
imageLinkWrapper :: Image -> [(Text, Text)] -> Widget -> Widget
imageLinkWrapper Image{imgParent = folder, imgName = image} params w =
  [whamlet|<a href=@?{(ViewR folder image, params)}>^{w}|]

-- | Wraps a widget in a link to a folder.
folderLinkWrapper :: Image -> [(Text, Text)] -> Widget -> Widget
folderLinkWrapper Image{imgParent = folder} params w = do
  folderR <- handlerToWidget getFolderRoute
  [whamlet|<a href=@?{(folderR folder, params)}>^{w}|]

-- | The picture of a row of the technical image list, at the given size
-- (the thumbnail size); the style sheet sets the box it is shown in
-- (@.list-thumb@), whatever the size.
imageBytes :: Int -> Image -> Widget
imageBytes thumbsize img =
  toWidget [hamlet|<img .list-thumb
                      src="@?{imageBytesAtRes img thumbsize}"
                      loading="lazy"
                      >|]

-- | The picture of an item of a list (usually its thumbnail), which the
-- style sheet crops to the shape of the list's pictures.
imageBytesForList :: Int -> Image -> Widget
imageBytesForList size img =
  toWidget [hamlet|<img
                      src="@?{imageBytesAtRes img size}"
                      loading="lazy" alt="Cover"
                      >|]

-- | The tab of a view, for 'viewsToolbar'.
data ViewTab = ViewTab
  { vtCurrent :: !Bool
  , vtLink    :: !(Route App, UrlParams)
  , vtIcon    :: !Text  -- ^ The classes of the icon.
  , vtLabel   :: !Text
  , vtWarning :: !(Maybe (Int, Text))
    -- ^ A number shown as a warning next to the label, and what it
    -- counts.
  }

-- | The bar below the summary of a page with several views: the tabs
-- of the views at the left (each a link, the current one marked, and
-- maybe with a number to warn about) and the page's tools at the
-- right.
viewsToolbar :: [ViewTab] -> Widget -> Widget
viewsToolbar tabs tools = $(widgetFile "viewstoolbar")

-- | The menu jumping to a group of the page, given the groups' names
-- and the ids of their elements. Nothing for less than two groups.
jumpMenu :: [(Text, Text)] -> Widget
jumpMenu jumps = $(widgetFile "jumpmenu")

-- | The previous and next buttons of a page, to the given pages (a
-- disabled button for none), with the given parameters.
prevNextLinks :: UrlParams -> Maybe (Route App) -> Maybe (Route App) -> Widget
prevNextLinks params prevRoute nextRoute = $(widgetFile "prevnext")

-- | The previous and next buttons to the pages of the keys before and
-- after a key, in a set of keys.
generatePrevNext :: (Ord k) => k -> Set k -> (k -> Route App) -> Widget
generatePrevNext k m r =
  prevNextLinks [] (r <$> Set.lookupLT k m) (r <$> Set.lookupGT k m)

-- | The links of a search page to the given page (the first page of
-- a grid) of the searches one step away (see 'searchSteps'), if the
-- search steps.
searchStepLinks :: Route App -> Maybe SearchSteps -> Widget
searchStepLinks _ Nothing = return ()
searchStepLinks route (Just steps) = [whamlet|
  <div .btn-group .search-steps role="group" aria-label="Step through the #{stepsWhat steps}">
    ^{stepLink "Previous" "fa-caret-left" (stepsPrev steps)}
    ^{stepLink "Next" "fa-caret-right" (stepsNext steps)}
  |]
  where
    stepLink :: Text -> Text -> Maybe SearchStep -> Widget
    stepLink which icon (Just step) =
      let label = which <> ": " <> stepLabel step
      in [whamlet|
        <a href=@?{(route, stepParams step)} .btn .btn-light .btn-sm title=#{label} aria-label=#{label}>
          <span .fa-solid .#{icon} .fa-lg aria-hidden="true">
        |]
    stepLink which icon Nothing = [whamlet|
      <button .btn .btn-light .btn-sm disabled=disabled aria-label="#{which}: none">
        <span .fa-solid .#{icon} .fa-lg aria-hidden="true">
      |]

imageList :: Int -> UrlParams -> Bool -> Bool -> [Image] -> Widget
imageList thumbsize params showParent hideStatus images = do
  let exifs = map imgExif images
      cameras = countItems . map exifCamera $ exifs
      numCameras = length cameras
      lenses = countItems . map exifLens $ exifs
      numLenses = length lenses
      sortColumns = toJSON $
                    if showParent
                      then [[1, 0], [3, 0], [2, 0]]
                      else [[2, 0], [1, 0]]::[[Int]]
      sortColumnsEnc = encodeToLazyText sortColumns
  folderR <- handlerToWidget getFolderRoute
  $(widgetFile "imagelist")

-- | The upper bound of the target row height of the image grid, in
-- pixels (see 'gridRowHeight').
gridRowMaxPx :: Int
gridRowMaxPx = 360

-- | The target row height of the image grid below its upper bound, as
-- a percentage of the viewport width (see 'gridRowHeight').
gridRowVw :: Int
gridRowVw = 20

-- | The viewport width, in pixels, below which the image grid has no
-- rows, but the pictures one below the other, each as wide as the
-- grid: phones, where rows of several small pictures show too little
-- of each. The style sheet (@css\/basic.css@), which does this, has
-- the same breakpoint in its media query (as @max-width: 575.98px@,
-- which is how Bootstrap writes "below 576").
gridNarrowPx :: Int
gridNarrowPx = 576

-- | The target height of the rows of the image grid, as a CSS length:
-- a share of the viewport width, up to a bound, so that most laptop
-- and desktop windows show about three landscape pictures per row,
-- and very wide ones four or more. The style sheet lays out the rows
-- from it; it is set here, on the grid, as 'gridSizes' needs the same
-- numbers.
gridRowHeight :: Text
gridRowHeight =
  sformat ("min(" % int % "vw, " % int % "px)") gridRowVw gridRowMaxPx

-- | The @style@ attribute of the image grid: the target row height,
-- from which the style sheet lays out the rows.
gridStyle :: Text
gridStyle = sformat ("--grid-row-height: " % stext) gridRowHeight

-- | The lower limit on the aspect ratio (width over height) of an
-- item of the image grid: the style sheet (@css\/basic.css@) has the
-- same number, and crops a taller picture to its item. (It has an
-- upper limit too, which nothing here depends on.)
gridMinAspect :: Double
gridMinAspect = 0.2

-- | How much larger than at the target row height the pictures of the
-- grid are typically shown, as the rows are stretched to fill the
-- width. Only used for choosing the preview to load ('gridSizes').
gridRowStretch :: Double
gridRowStretch = 1.25

-- | The @sizes@ attribute of a picture of the image grid with the
-- given aspect ratio (width over height): an estimate of the width it
-- is shown at, for the browser to choose the preview to load from the
-- @srcset@. It follows the layout: in narrow viewports, the viewport
-- width (one picture below the other, see 'gridNarrowPx'). Otherwise,
-- a share of the viewport width, like the row height
-- ('gridRowHeight'), and a width in pixels from the viewport width at
-- which the row height reaches its bound. A panorama, which would be
-- wider than the grid by that, gets the viewport width, as a picture
-- is never shown wider than the grid. A picture taller than the lower
-- limit on the aspect ratio ('gridMinAspect') is shown in an item at
-- the limit, so wider than its own aspect ratio says.
gridSizes :: Double -> Text
gridSizes ar
  | vw >= 100 = "100vw"
  | otherwise =
      sformat ("(max-width: " % int % ".98px) 100vw, (min-width: " % int %
               "px) " % int % "px, " % fixed 1 % "vw")
        (gridNarrowPx - 1)
        (gridRowMaxPx * 100 `div` gridRowVw)
        (ceiling (itemAr * fromIntegral gridRowMaxPx * gridRowStretch) :: Int)
        vw
  where
    itemAr = max gridMinAspect ar
    vw = itemAr * fromIntegral gridRowVw * gridRowStretch

-- | The upper bound of the target height of the rows of folder covers
-- in the folders list, in pixels: the style sheet (@css\/basic.css@)
-- has the same number, in @--cover-row-height@ of @.folder-covers@
-- (see 'coverSizes').
coverRowPx :: Double
coverRowPx = 150

-- | The upper bound of the target height of the rows of folder covers
-- in the filtered view of the folders list (see 'coverRowPx'): the
-- style sheet's @--cover-row-height@ of @.folder-covers.flat@.
filteredCoverRowPx :: Double
filteredCoverRowPx = 200

-- | The aspect ratio of the item of the folded folders of a month,
-- the mosaic of their covers: the style sheet's @--ar@ of
-- @.folder-tile.rest-tile@.
mosaicAspect :: Double
mosaicAspect = 1.6

-- | Where a folder's cover is shown in the folders list (see
-- 'coverSizes').
data CoverBox
  = CoverTile     -- ^ A folder's tile, in its month's row.
  | FoldedTile    -- ^ The tile of a folder folded into its month's
                  -- item: hidden until the page's filters show it, in
                  -- the filtered view.
  | MosaicCover   -- ^ One of the four covers of a month's item of
                  -- folded folders.
  deriving (Eq, Show, Enum, Bounded)

-- | The @sizes@ attribute of a folder's cover in the folders list (see
-- 'previewAttrs'), given where it is shown and the aspect ratio of its
-- picture: an estimate of the width the picture is shown at.
--
-- A cover's picture fills its box and is cropped to it, so it is shown
-- as tall as the box, and as wide as the box's height times the wider
-- of the two aspect ratios, the box's and the picture's. The boxes
-- follow the style sheet (the @.folder-tile@ rules in
-- @css\/basic.css@):
--
-- * a tile is as tall as its row, stretched to fill the width like the
--   image grid's rows ('gridRowStretch'); its aspect ratio is its
--   picture's, but at least 1, so the wider of the two is the
--   picture's, or 1;
-- * a folded folder's tile is only shown in the filtered view, which
--   has taller rows ('filteredCoverRowPx');
-- * a mosaic's covers are each a quarter of its tile, so half as tall,
--   with the tile's aspect ratio ('mosaicAspect');
-- * on phones (see 'gridNarrowPx'), tiles are 3:2 and half the
--   viewport wide, so a third of its width tall, and a mosaic's
--   covers half that.
--
-- Rows are as tall as their upper bound ('coverRowPx'), which they are
-- only in windows at least 1500 pixels wide: in narrower ones they are
-- lower (10vw), so this overestimates, and the browser may load one
-- size larger than needed, never a softer one.
coverSizes :: CoverBox -> Double -> Text
coverSizes box ar =
  sformat ("(max-width: " % int % ".98px) " % fixed 1 % "vw, " % int % "px")
    (gridNarrowPx - 1)
    (phoneVw * max 1.5 ar)
    (round (rowPx * gridRowStretch * max boxAr ar) :: Int)
  where
    -- The height of the box: its row's in pixels (at most), and in
    -- percent of the viewport width on phones; and its aspect ratio
    -- (outside phones).
    (rowPx, phoneVw, boxAr) = case box of
      CoverTile   -> (coverRowPx,         100 / 3, 1)
      FoldedTile  -> (filteredCoverRowPx, 100 / 3, 1)
      MosaicCover -> (coverRowPx / 2,     50 / 3,  mosaicAspect)

-- | The aspect ratio (width over height) that the style sheet
-- (@css\/basic.css@) gives a picture of unknown dimensions, in the
-- image grid (whose script corrects it once the picture loads) and as
-- a folder's cover.
defaultAspect :: Double
defaultAspect = 1.5

-- | The previews to offer for a picture with the given display
-- dimensions (see 'displaySizeForImage'): every automatically built
-- size, the thumbnail's included, each with the width of its preview
-- (a size bounds the longest side, and previews are never larger than
-- the picture). Sizes that give the same preview as a smaller one are
-- left out. A picture of unknown dimensions is taken to be square, so
-- each preview is as wide as its size, and its @sizes@ use the default
-- shape ('defaultAspect'). In the image grid, whose script gives it its
-- real shape once it loads, a landscape up to that shape then gets the
-- preview it needs, a portrait one a size larger, and a wider picture
-- less than it needs. A folder's cover keeps the default shape, so
-- there a portrait, filling the box's width, gets less than it needs.
previewWidths :: Config -> Maybe (Int, Int) -> [(Int, Int)]
previewWidths config dimensions =
  case dimensions of
    Nothing -> [ (size, size) | size <- sizes ]
    Just (width, height) ->
      let longest = max width height
          previewWidth :: Int -> Int
          previewWidth size
            | longest <= size = width
            | otherwise = max 1 . round $
                (fromIntegral width * fromIntegral size / fromIntegral longest :: Double)
      in map swap . Map.toAscList . Map.fromListWith min $
           [ (previewWidth size, size) | size <- sizes ]
  where
    sizes = Set.toList (cfgAutoImageSizes config)

-- | The size of the preview for the @src@ attribute of a picture, given
-- the previews offered for it (see 'previewWidths'): the middle one.
-- Browsers that know @srcset@ ignore @src@ when the candidates give
-- their widths, so this only matters to the others. Without previews to
-- offer (no automatic sizes, as only tests configure), the thumbnail.
previewSrcSize :: Config -> [(Int, Int)] -> Int
previewSrcSize config previews =
  maybe (cfgThumbnailSize config) fst . headMay $
    drop (length previews `div` 2) previews

-- | The attributes of a picture's image that choose its preview: the
-- @src@ (see 'previewSrcSize') and, if there are several previews to
-- offer (see 'previewWidths'), the @srcset@ of them, with the given
-- @sizes@ (an estimate of the width the picture is shown at), for the
-- browser to choose the smallest one that is sharp.
previewAttrs :: Config
             -> (Route App -> [(Text, Text)] -> Text)
             -> Image
             -> Text
             -> [(Text, Text)]
previewAttrs config renderer img sizes =
  ("src", url (previewSrcSize config previews)) : srcset
  where
    previews = previewWidths config (displaySizeForImage img)
    url = uncurry renderer . imageBytesAtRes img
    candidate (res, width) = sformat (stext % " " % int % "w") (url res) width
    srcset
      | length previews > 1 =
          [ ("srcset", Text.intercalate ", " $ map candidate previews)
          , ("sizes", sizes)
          ]
      | otherwise = []

-- | The attributes of a picture of the image grid: for its item, the
-- aspect ratio (as the @--ar@ custom property, from which the style
-- sheet sizes it), and for the image, the previews to choose from (see
-- 'previewAttrs', with 'gridSizes'). A picture of unknown dimensions
-- gets no aspect ratio, as the style sheet gives it a default one
-- ('defaultAspect'), corrected once the picture loads (see
-- @js\/grid.ts@).
gridItemAttrs :: Config
              -> (Route App -> [(Text, Text)] -> Text)
              -> Image
              -> ([(Text, Text)], [(Text, Text)])
gridItemAttrs config renderer img =
  ( maybe [] (\ar -> [("style", sformat ("--ar: " % fixed 4) ar)]) aspect
  , previewAttrs config renderer img . gridSizes $ fromMaybe defaultAspect aspect
  )
  where
    aspect = do
      (width, height) <- displaySizeForImage img
      return (fromIntegral width / fromIntegral height :: Double)

-- | The image grid of the browse page: the pictures in rows of equal
-- height, in order, each as wide as its aspect ratio asks for (see
-- the @.grid@ rules in @css\/basic.css@). Each leads to the viewer,
-- with the given parameters (the search it is part of).
imageGrid :: Config -> UrlParams -> [Image] -> Widget
imageGrid config params = imageGridWith config (const params)

-- | An image grid (see 'imageGrid') whose pictures each lead to the
-- viewer with parameters of their own.
imageGridWith :: Config -> (Image -> UrlParams) -> [Image] -> Widget
imageGridWith config params images = do
  renderer <- getUrlRenderParams
  let items = [ (img, gridItemAttrs config renderer img) | img <- images ]
  [whamlet|
     <div .grid style="#{gridStyle}">
       $forall (img@Image{imgParent=p}, (itemAttrs, imageAttrs)) <- items
         <a .grid-item href=@?{(ViewR p (imgName img), params img)} *{itemAttrs}>
           <img
             .grid-item-image
             *{imageAttrs}
             loading="lazy"
             alt="#{imgName img}"
             >
      |]

showExif :: Exif -> Widget
showExif Exif {..} = do
  let create_date = showExifTime <$> exifCreateDate
      f1 = fixed 1
      focal_length =
        case (exifFocalLength, exifFL35mm) of
          (Nothing, Nothing) -> "unknown focal length"
          (Just fn, Nothing) -> sformat (f1 % "mm (unknown equiv.)") fn
          (Nothing, Just ff) -> sformat (f1 % "mm (FF)") ff
          (Just fn, Just ff) ->
            if fn == ff
              then sformat (f1 % "mm (FF)") fn
              else sformat (f1 % "mm (" % f1 % "mm equiv.)") fn ff
      aperture = fNumber $ maybe "?" (sformat f1) exifAperture
      sspeed = fromMaybe "?" (maybeDesymbolizeItem exifSSpeedDesc) <> "s"
      shutterCount = sformat int <$> exifShutterCount
      iso = "ISO " ++ maybe "unknown" show exifISO
      rating = maybe "unrated" (\v -> if v == 0
                                 then "unrated"
                                 else sformat ("rated " % int % " stars") v
                               ) exifRating
      flash_source = formatFlashSource (fiSource exifFlashInfo)
      flash_mode   = maybe ("unknown"::Text) deSymbolizeItem (fiMode exifFlashInfo)
      dimensions = case (exifWidth, exifHeight) of
        (Nothing, Nothing) -> "dimensions missing entirely"
        (Just w, Nothing)  -> sformat (int % " wide, height missing") w
        (Nothing, Just h)  -> sformat ("width missing, " % int % " high") h
        (Just w, Just h)   -> sformat (int % "×" % int) w h
      megapixels = maybe "unknown" (sformat (f1 % " MP")) exifMegapixels
  -- The warnings are the image's problems.
  allowed <- handlerToWidget getSymbolAccess
  $(widgetFile "exif")

showMaybeField :: Text -> Maybe Text -> Widget
showMaybeField r Nothing   = toWidget [hamlet|<i>#{r}|]
showMaybeField _ (Just "") = toWidget [hamlet|<i>empty|]
showMaybeField _ (Just v)  = toWidget [hamlet|#{v}|]

showMaybeSymItem :: Text -> Maybe SymbolizedItem -> Widget
showMaybeSymItem r = showMaybeField r . fmap deSymbolizeItem

showSetField :: Set SymbolizedItem -> Widget
showSetField (Set.null -> True) =
  toWidget [hamlet|<i>empty|]
showSetField v =
  toWidget [hamlet|#{Text.intercalate ", " (map deSymbolizeItem $ Set.toList v)}|]

showListWithHeader :: Text -> [ShortText] -> Widget
showListWithHeader txt [] =
  toWidget [hamlet|
                  <tr>
                    <td>#{txt}
                    <td><i>none
           |]
showListWithHeader txt (x:xs) =
  toWidget [hamlet|
                  <tr>
                    <td colspan=#{length xs}>#{txt}
                    <td>#{x}
                  $forall w <- xs
                    <tr>
                      <td>#{w}
            |]

noImageSearchPossible :: Text -> Widget
noImageSearchPossible search_string =
  toWidget [hamlet|
       <div .card .border-danger>
         <div .card-header>
           No image search possible
         <div .card-body>
           The filter <i>#{search_string}</i>
           is not able to match files. How did you end up on this page?
           |]

noItemsFound :: Text -> Bool -> Widget
noItemsFound filter_desc images =
  let what = if images then "images" else "folders"::Text
  in toWidget [hamlet|
       <div .card .border-warning>
         <div .card-header>
           Nothing found
         <div .card-body>
           The filter <i>#{filter_desc}</i>
           doesn't match any #{what}.
           |]

-- | Buttons to flag and un-flag an image (or only to un-flag it).
--
-- They are handled by js/flag-actions.ts, which sends PUT/DELETE requests
-- to the flag URL (with the CSRF token from the page), and shows the result
-- as a notification.
imageFlagActions :: ShortText -> ImageName -> Bool -> Widget
imageFlagActions folder image flag =
  toWidget [hamlet|
            <span .image-flag-actions data-flag-url=@{ImageFlagR folder image}>
              $if flag
                <button .btn .btn-light type=button data-flag=true>Flag
              <button .btn .btn-light type=button data-flag=false>Un-flag
              |]

imageViewActions :: ShortText -> ImageName -> UrlParams -> Widget
imageViewActions folder image params =
  toWidget [hamlet|
            <a href=@?{(ViewR folder image, params)} title="View image in Corydalis">
              <span .fa-regular .fa-image .fa-lg>#
            <a href=@{ImageBytesR folder image} target=_blank title="View image in the browser">
              <span .fa-solid .fa-eye .fa-lg>#
            <a href=@{ImageBytesR folder image} download=#{image} title="Download image">
              <span .fa-solid .fa-download .fa-lg>#
           |]

movieViewActions :: Image -> UrlParams -> Widget
movieViewActions img params = do
  let folder = imgParent img
      image = imgName img
      download = maybe "" Repository.fileName (bestMovie img)
  toWidget [hamlet|
            <a href=@?{(ViewR folder image, params)} title="View movie in Corydalis">
              <span .fa-regular .fa-image .fa-lg>#
            <a href=@{MovieBytesR folder image} target=_blank title="Play movie in the browser">
              <span .fa-solid .fa-eye .fa-lg>#
            <a href=@{MovieBytesR folder image} download=#{download} title="Download the movie">
              <span .fa-solid .fa-download .fa-lg>#
           |]

actionsWidget :: UrlParams -> Image -> Widget
actionsWidget params img =
  case imgType img of
    MediaImage   -> imageViewActions (imgParent img) (imgName img) params
    MediaMovie   -> movieViewActions img params
    MediaUnknown -> toWidget [hamlet|<p>No actions for files of unknown type 😞|]

showCameraLink :: Maybe ShortText -> Widget
showCameraLink (Just camera) =
  toWidget [hamlet|<a href=@{CameraInfoR camera}>#{camera}|]
showCameraLink Nothing =
  toWidget [hamlet|#{unknown}|]

showDateRange :: Text -> Maybe DateRange -> Widget
showDateRange _ Nothing =
  toWidget [hamlet|No date information.|]
showDateRange kind (Just (begin, end)) =
  let formatter = showLocalDateWithFormat "%A, %B %d %Y"
      begin' = localDay begin
      end' = localDay end
  in toWidget
   [hamlet|
            $if begin' == end'
              This #{kind} contains pictures taken on
              #{formatter begin'}.
            $else
              This #{kind} contains pictures taken between
              #{formatter begin'} and
              #{formatter end'} (#{showDaysDuration (diffGregorianDurationClip (addDays 1 end') begin')}).
           |]
