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
{-# LANGUAGE RecordWildCards   #-}
{-# LANGUAGE TupleSections     #-}
{-# LANGUAGE ViewPatterns      #-}

module Handler.Utils where

import           Exif
import           Import
import           Indexer
import           Pics
import           Repository
import           Repository.Build      (hintMinPics)
import           Repository.Scan
import           Repository.State
import           SearchLanguage        (readSearch, writeSearch)
import           Stats                 (Occurrence (..), Trends)
import           System.Posix.Types    (FileOffset)
import           Utils.Parsing         (parseDecimal)
import           Utils.Storage         (relativeStoragePath)

import           Data.Aeson.Key        (fromText)
import qualified Data.Map.Strict       as Map
import qualified Data.Set              as Set
import           Data.Prefix.Units
import qualified Data.Text             as Text
import qualified Data.Text.Lazy        as TL
import qualified Data.Text.Short       as TS
import           Data.Time
import           System.Random         (getStdRandom, randomR)
import           Text.Blaze            (Markup, toMarkup, (!))
import qualified Text.Blaze.Html5      as H
import qualified Text.Blaze.Html5.Attributes as A
import           Text.Blaze.Html.Renderer.Text (renderHtml)


-- | Formats a double as a percent value. NaN values are transformed
-- into a Nothing.
formatPercent :: Double -> Maybe TL.Text
formatPercent v | isNaN v = Nothing
                | otherwise = Just $ format (fixed 2) v

-- | The size of the files that statistics count, and how it splits
-- by kind of file (the kinds that have any), as a sentence's list.
statsSizes :: Stats -> (FileOffset, Text)
statsSizes stats =
  let sizes = filter ((> 0) . snd)
        [ ("raw files" :: Text, sRawSize stats)
        , ("processed files", sProcSize stats)
        , ("standalone files", sStandaloneSize stats)
        , ("sidecar files", sSidecarSize stats)
        , ("movies", sMovieSize stats)
        , ("untracked files", sUntrackedSize stats)
        ]
  in ( sum $ map snd sizes
     , Text.intercalate ", " [ Text.pack (showBinary size) <> " " <> what
                             | (what, size) <- sizes ]
     )

showBinary :: (Integral a) => a -> String
showBinary = (++ "B") . showValue FormatBinary . convert
  where convert :: (Integral a) => a -> Int
        convert = fromIntegral

fcName :: FolderClass -> Text
fcName FolderRaw         = "raw"
fcName FolderStandalone  = "standalone"
fcName FolderUnprocessed = "not fully processed"
fcName FolderProcessed   = "fully processed"
fcName FolderEmpty       = "empty"
fcName FolderMixed       = "mixed"

fcShortName :: FolderClass -> Text
fcShortName FolderRaw         = "raw"
fcShortName FolderStandalone  = "standalone"
fcShortName FolderUnprocessed = "in progress"
fcShortName FolderProcessed   = "processed"
fcShortName FolderEmpty       = "empty"
fcShortName FolderMixed       = "mixed"

isIcon :: ImageStatus -> [Text]
isIcon ImageOrphaned    = [iconPlainFile]
isIcon ImageStandalone  = [iconProcessed]
isIcon ImageUnprocessed = [iconRaw]
isIcon ImageProcessed   = [iconRaw, iconProcessed]

iconRaw :: Text
iconRaw = "fa-solid fa-file-image"

iconProcessed :: Text
iconProcessed = "fa-regular fa-file-image"

iconPlainFile :: Text
iconPlainFile = "fa-regular fa-file-lines"

iconMovie :: Text
iconMovie = "fa-solid fa-video"

iconDone :: Text
iconDone = "fa-solid fa-check"

iconWIP :: Text
iconWIP = "fa-solid fa-hourglass-half"

iconFolder :: Text
iconFolder = "fa-regular fa-folder"

fcIcon :: FolderClass -> [Text]
fcIcon FolderRaw         = [iconRaw]
fcIcon FolderStandalone  = [iconProcessed]
fcIcon FolderUnprocessed = [iconRaw, iconProcessed, iconWIP]
fcIcon FolderProcessed   = [iconRaw, iconProcessed, iconDone]
fcIcon FolderEmpty       = [iconFolder]
fcIcon FolderMixed       = [iconProcessed, iconRaw, iconProcessed]

fcDescription :: FolderClass -> Text
fcDescription FolderRaw         = "contains only unprocessed RAW files"
fcDescription FolderStandalone  = "contains only files without a RAW format"
fcDescription FolderUnprocessed = "contains unprocessed RAW files (and possibly \
                                   \standalone files)"
fcDescription FolderProcessed   = "contains RAW files, all processed"
fcDescription FolderEmpty       = "contains no image files"
fcDescription FolderMixed       = "contains both RAW files (processed) \
                                  \and files without RAW storage"

atomIcon :: Symbol -> Text
atomIcon TCountry       = "fa-solid fa-globe"
atomIcon TProvince      = "fa-solid fa-map"
atomIcon TCity          = "fa-solid fa-building"
atomIcon TLocation      = "fa-solid fa-signs-post"
atomIcon TPerson        = "fa-solid fa-user"
atomIcon TKeyword       = "fa-solid fa-tag"
atomIcon TTitle         = "fa-solid fa-comment"
atomIcon TCaption       = "fa-solid fa-comment-dots"
atomIcon TYear          = "fa-solid fa-calendar"
atomIcon TSeason        = "fa-solid fa-leaf"
atomIcon TMonth         = "fa-solid fa-calendar-days"
atomIcon TDay           = "fa-solid fa-calendar-day"
atomIcon TCamera        = "fa-solid fa-camera"
atomIcon TLens          = "fa-solid fa-circle-dot"
atomIcon TFStop         = "fa-regular fa-circle" -- FIXME: check font-awesome sometimes
atomIcon TShutterSpeed  = "fa-solid fa-stopwatch"
atomIcon TIso           = "fa-solid fa-gauge"
atomIcon TFocalLength   = "fa-solid fa-ruler-horizontal" -- FIXME: sigh…
atomIcon TPhysicalFocalLength = "fa-solid fa-ruler-horizontal"
atomIcon TProblem       = "fa-solid fa-bomb"
atomIcon TType          = "fa-solid fa-photo-film"
atomIcon TFolder        = "fa-solid fa-folder"
atomIcon TFileName      = "fa-solid fa-file"
atomIcon TStatus        = "fa-solid fa-file-circle-check"
atomIcon TFClass        = "fa-solid fa-folder-tree"
atomIcon TRating        = "fa-solid fa-star"
atomIcon TPplCnt        = "fa-solid fa-users"
atomIcon TKwdCnt        = "fa-solid fa-tags"
atomIcon TFlashSrc      = "fa-solid fa-bolt"
atomIcon TFlashMode     = "fa-solid fa-bolt-lightning"
atomIcon TMegapixels    = "fa-solid fa-chart-area"
atomIcon TEvent         = "fa-solid fa-calendar-check"
atomIcon TEventKind     = "fa-solid fa-shapes"

lensOthers :: LensInfo
lensOthers = unknownLens { liName = mkSymbolizedItem ("others"::Text), liSpec = mkSymbolizedItem ("others"::Text) }

formatMaybeSymbolUnknown :: Maybe SymbolizedItem -> Text
formatMaybeSymbolUnknown = maybe "unknown" deSymbolizeItem

showLocalTime :: ZonedTime -> Text
showLocalTime =
  Text.pack . formatTime defaultTimeLocale "%F %T%4Q %EZ"

-- | Formats a time with whole seconds, for display where sub-second
-- precision is just noise (e.g. tooltips on relative times).
showLocalTimeSeconds :: ZonedTime -> Text
showLocalTimeSeconds =
  Text.pack . formatTime defaultTimeLocale "%F %T %EZ"

-- | An exif time in full, with its zone if it has one (see
-- 'showLocalTime').
showExifTime :: ExifTime -> Text
showExifTime (ExifTime local zone) =
  maybe (Text.pack (formatTime defaultTimeLocale "%F %T%4Q" local))
        (showLocalTime . ZonedTime local) zone

-- | A time, as the given format shows it, with its full value (see
-- 'showLocalTime') on hover. The machine-readable value has at most
-- three decimals, as HTML allows.
timeHtml :: String -> ZonedTime -> Html
timeHtml fmt time =
  timeElement (formatTime defaultTimeLocale "%FT%T%3Q%Ez" time)
              (showLocalTime time)
              (formatTime defaultTimeLocale fmt time)

-- | A @time@ element: its machine-readable value, its full value (on
-- hover), and what it shows.
timeElement :: String -> Text -> String -> Html
timeElement machine full visible =
  H.time ! A.datetime (H.toValue machine)
         ! A.title (H.toValue full)
         $ H.toHtml visible

-- | A file's time, to whole seconds and without its zone, for a table
-- that names the zones in its header (see 'zoneNames'), with the full
-- time on hover.
fileTimeHtml :: ZonedTime -> Html
fileTimeHtml = timeHtml "%F %T"

-- | The zones of some times, as their abbreviations (e.g. "CEST/CET"
-- for files of the summer and of the winter), each once, in the order
-- they first appear; none without times.
zoneNames :: [ZonedTime] -> Maybe Text
zoneNames [] = Nothing
zoneNames times =
  Just . Text.intercalate "/" . ordNub $ map (Text.pack . timeZoneName . zonedTimeZone) times

-- | An exif time, to whole seconds and with its zone, with the full
-- time on hover. A time without a zone shows none, and its machine
-- value is a local time; its hover says that the file gives no zone.
exifTimeHtml :: ExifTime -> Html
exifTimeHtml et@(ExifTime local zone) =
  case zone of
    Just z -> timeHtml "%F %T %EZ" (ZonedTime local z)
    Nothing ->
      timeElement (formatTime defaultTimeLocale "%FT%T%3Q" local)
                  (showExifTime et <> ", no time zone in the file")
                  (formatTime defaultTimeLocale "%F %T" local)

showLocalDateWithFormat :: (FormatTime t) => String -> t -> Text
showLocalDateWithFormat fmt =
  Text.pack . formatTime defaultTimeLocale fmt

showLocalDate :: (FormatTime t) => t -> Text
showLocalDate = showLocalDateWithFormat "%F"

-- | Formats a duration in days as a human-readable string.
showDaysDuration :: CalendarDiffDays -> Text
showDaysDuration dd@(CalendarDiffDays m _) =
  Text.pack $ formatTime defaultTimeLocale fmt dd
  where fmt = if m > 0
              then "%b months and %d days"
              else "%d days"

showExifDate :: Image -> Text
showExifDate =
  maybe "?" showExifTime . exifCreateDate . imgExif

imgRowClass :: Image -> Text
imgRowClass img =
  case imgStatus img of
   ImageOrphaned -> "danger"
   _             -> ""

reloadPics :: Handler ()
reloadPics = do
  ctx <- getContext
  liftIO $ launchScanFileSystem ctx

getPicsAndFolder :: ShortText -> Handler (Repository, PicDir)
getPicsAndFolder folder = do
  pics <- getPics
  case Map.lookup folder (repoDirs pics) of
   Nothing  -> notFound
   Just dir -> return (pics, dir)

getFolder :: ShortText -> Handler PicDir
getFolder = fmap snd . getPicsAndFolder

getFolderImage :: PicDir -> ImageName -> Handler Image
getFolderImage dir iname =
  maybe notFound return $ Map.lookup iname (pdImages dir)

getImage :: ShortText -> ImageName -> Handler Image
getImage folder iname = do
  dir <- getFolder folder
  getFolderImage dir iname

lookupImage :: Repository -> ShortText -> ImageName -> Maybe Image
lookupImage (repoDirs -> pics) folder image = do
  dir <- Map.lookup folder pics
  Map.lookup image (pdImages dir)

-- | Returns the function showing storage paths to the current user:
-- the full paths, if they have access to them (see
-- 'hasAccessToStoragePaths'), or otherwise relative ones (see
-- 'relativeStoragePath').
getStoragePathRenderer :: Handler (FilePath -> Text)
getStoragePathRenderer = do
  access <- hasAccessToStoragePaths
  config <- getConfig
  return $ if access then pack else relativeStoragePath config

-- | Quotes text for a POSIX shell: always in single quotes, inside which
-- nothing is special but the single quote itself, written as @'\\''@ (end
-- the quotes, an escaped quote, quote again). Unlike quoting only when
-- needed, every path then looks the same, and selecting it whole gives
-- one shell word.
shellQuote :: Text -> Text
shellQuote t = "'" <> Text.replace "'" "'\\''" t <> "'"

-- | A shell command that writes text to a file, replacing what the file
-- held (with @>|@, also if the shell is set not to overwrite files with
-- @>@), for the user to paste in a POSIX shell: @cat@, with the text in
-- a here-document. The file then holds the text, ending with a newline
-- (one is added if it lacks it), unless it is empty. The path is quoted
-- (see 'shellQuote'), and so is the document's end marker, so that the
-- shell expands nothing in the text; the marker (@EOF@, or else @EOF1@,
-- @EOF2@ and so on) is one that no line of the text is. The text must
-- not hold NUL characters, which a shell drops.
hereDocCommand :: Text  -- ^ The path of the file.
               -> Text  -- ^ The text.
               -> Text
hereDocCommand path content =
  "cat >| " <> shellQuote path <> " <<" <> shellQuote marker <> "\n" <>
  body <> marker <> "\n"
  where
    body | Text.null content || "\n" `Text.isSuffixOf` content = content
         | otherwise = content <> "\n"
    taken = Set.fromList (Text.lines body)
    -- Ends after as many steps as the text has lines, at most.
    marker = firstFree (0 :: Int)
    firstFree n =
      let m = if n == 0 then "EOF" else "EOF" <> tshow n
      in if m `Set.member` taken then firstFree (n + 1) else m

-- | Shows a path (or other text the user may paste in a shell) quoted
-- for a shell (see 'shellQuote'), keeping its spaces as they are:
-- HTML would show (and copy) several spaces as one, a tab as a space
-- and a newline as a space.
quoteMarkup :: Text -> Markup
quoteMarkup =
  (H.span ! A.class_ "shell-quoted") . toMarkup . shellQuote

folderLocations :: PicDir -> Text
folderLocations =
  Text.intercalate ", " . map deSymbolizeItem . catMaybes . Map.keys . gExifLocations . pdExif

folderPeople :: PicDir -> Text
folderPeople =
  Text.intercalate ", " . map (formatPerson True . deSymbolizeItem') . catMaybes . Map.keys . gExifPeople . pdExif

folderKeywords :: PicDir -> Text
folderKeywords =
  Text.intercalate ", " . map deSymbolizeItem . catMaybes . Map.keys . gExifKeywords . pdExif

buildTopNItems :: (Ord a)
               => a -> Map.Map ShortText (Occurrence a) -> Int -> [(Integer, FileOffset, ShortText, a, Trends)]
buildTopNItems d m n =
  let allItems = sortBy (flip compare) $
                 Map.foldlWithKey' (\a k (Occurrence cnt sz _ li tr _) ->
                                       (cnt, sz, k, li, tr):a) [] m
      top10 = if length allItems > n
                then let t10 = reverse $ take (n-1) allItems
                         r  = drop (n-1) allItems
                         StrictTriple rc rs tr =
                           foldl' (\(StrictTriple c s t) (cnt, sz, _, _, tr') ->
                                      StrictTriple (c+cnt) (s+sz) (Map.unionWith (+) t tr'))
                             (StrictTriple 0 0 Map.empty) r
                     in (rc, rs, "Others", d, tr): t10
              else allItems
  in top10

showLensAperture :: Maybe LensAperture -> Html
showLensAperture Nothing = "?"
showLensAperture (Just (FixedAperture f)) =
  fNumber (sformat (fixed 1) f) <> toHtml (sformat (" (" % fixed 3 % ")") f)
showLensAperture (Just (VariableAperture min' max')) =
  fNumber (sformat (fixed 1 % "-" % fixed 1) min' max')
    <> toHtml (sformat (" (" % fixed 3 % "-" % fixed 3 % ")") min' max')

showLensFL :: Maybe LensFocalLength -> TL.Text
showLensFL Nothing = "?"
showLensFL (Just (Prime fl)) =
  format (fixed 0 % "mm (" <> fixed 3 % ")") fl
showLensFL (Just (Zoom min' max')) =
  format (fixed 0 % "-" % fixed 0 % "mm (" % fixed 3 % "-" % fixed 3 % ")")
    min' max' min' max'

countItems :: (Ord a) => [a] -> [(a, Int64)]
countItems =
  Map.toList .
  foldl' (\m c -> Map.insertWith (+) c 1 m) Map.empty

getParams :: Handler [(Text, Text)]
getParams = reqGetParams <$> getRequest

-- | Returns the function telling whether the current user can search
-- by a symbol, and see its values.
--
-- Problems need access to storage paths (see
-- 'hasAccessToStoragePaths'): they hold the messages of the tools
-- reading the files, which can name paths on the server.
getSymbolAccess :: Handler (Symbol -> Bool)
getSymbolAccess = do
  access <- hasAccessToStoragePaths
  return $ \s -> access || s /= TProblem

-- | The parameter of an address that holds a search as text, in the
-- search language (see "SearchLanguage").
searchTextParam :: Text
searchTextParam = "q"

-- | The parameters that hold a search as text.
writtenSearchParams :: Atom -> UrlParams
writtenSearchParams atom = [(searchTextParam, writeSearch atom)]

-- | How the pages of the current request write a search in their own
-- links: in the notation in which the request has its own. A request
-- with the text of a search ('searchTextParam') gets links with the
-- text; any other one, also without a search, gets them in the stack
-- notation, in which the application's links start a search.
getSearchWriter :: Handler (Atom -> UrlParams)
getSearchWriter =
  maybe atomToParams (const writtenSearchParams) <$>
    lookupGetParam searchTextParam

-- | Returns the search of the request, refusing those using symbols
-- the user can't search by (see 'getSymbolAccess'), and the
-- parameters for the page's own links to keep it: those of the search
-- as it was read (in its canonical form, whatever form the address
-- had, and in its notation, see 'getSearchWriter'), and none for a
-- request without a search.
--
-- The search is the text of the request, if it has one
-- ('searchTextParam'): nothing else in the address is then read as a
-- search, so that an address can have other parameters. Without the
-- text, the search is in the parameters themselves, in the stack
-- notation.
--
-- The page also tells which filters the quick search leading to it
-- skipped, if any (see 'skippedParams'). The parameter that is about
-- the view and not the search ('keepViewParam') is not among the
-- parameters returned, so the page's own links don't have it.
getAtomParams :: Handler (UrlParams, Atom)
getAtomParams = do
  (skipped, params) <- partition isSkippedParam .
                       filter ((/= keepViewParam) . fst) <$> getParams
  texts <- lookupGetParams searchTextParam
  atom <- either (\message -> invalidArgs [message]) return $ case texts of
    []      -> parseAtomParams params
    [typed] -> first ("This search can't be run: " <>) (readSearch typed)
    _       -> Left "The text of the search (q) is given more than once"
  requireSymbolsAccess (atomSymbols atom)
  noticeSkipped skipped
  write <- getSearchWriter
  return (if null params then [] else write atom, atom)

-- | The prefix of the parameters holding the filters skipped by a quick
-- search, see 'skippedParams'.
skippedParamPrefix :: Text
skippedParamPrefix = "skipped-"

-- | The parameter holding the number of skipped filters not listed, see
-- 'skippedParams'.
skippedMoreParam :: Text
skippedMoreParam = skippedParamPrefix <> "more"

-- | Whether a parameter is about the filters skipped by a quick search.
isSkippedParam :: (Text, Text) -> Bool
isSkippedParam = (skippedParamPrefix `isPrefixOf`) . fst

-- | How many skipped filters are listed, see 'skippedParams'.
maxSkippedShown :: Int
maxSkippedShown = 5

-- | The parameters telling the page following a quick search which of
-- its filters it skipped (as they had no results): the first few
-- filters' own parameters, with a prefix, and how many others there
-- are. A word found by some symbols skips all others (e.g. "Spain",
-- found as a country, skips the city, the folder, etc.), so there can
-- be many, and only the first few are shown anyway.
--
-- They are part of that page's address, as they describe its contents,
-- but not of its links (e.g. to other pages of the results), which then
-- no longer tell about them.
skippedParams :: [Atom] -> UrlParams
skippedParams skipped =
  let (listed, rest) = splitAt maxSkippedShown skipped
      more = [ (skippedMoreParam, tshow (length rest)) | not (null rest) ]
  in map (first (skippedParamPrefix <>)) (concatMap atomToParams listed) ++
     more

-- | The request's parameters about the filters skipped by a quick
-- search, as they are, for passing them on to another page.
requestSkippedParams :: Handler UrlParams
requestSkippedParams = filter isSkippedParam <$> getParams

-- | Tells the user about the filters skipped by a quick search, given
-- their parameters (see 'skippedParams'), if any. Invalid ones are
-- ignored, as they only make for a notice.
noticeSkipped :: UrlParams -> Handler ()
noticeSkipped params =
  let (moreParams, atomParams) = partition ((== skippedMoreParam) . fst) params
      more = fromMaybe 0 $ do
        (_, v) <- headMay moreParams
        either (const Nothing) Just (parseDecimal v)
  in case parseAtomListParams (mapMaybe unprefix atomParams) of
       Right listed@(_:_) ->
         addNotice NoticeWarning $ skippedMessage listed (max 0 more)
       _ -> return ()
  where unprefix (k, v) = (, v) <$> stripPrefix skippedParamPrefix k

-- | The message listing the filters skipped by a quick search, given
-- those to list, and the number of others.
skippedMessage :: [Atom] -> Int -> Text
skippedMessage listed more =
  let others = if more == 0
                 then ""
                 else sformat (" and " % int % " more") more
  in "The following filters had no results so they were skipped: " <>
     ", " `Text.intercalate` map atomDescription listed <> others <> "."

-- | Refuses the request if the user can't search by all the given
-- symbols (see 'getSymbolAccess').
requireSymbolsAccess :: [Symbol] -> Handler ()
requireSymbolsAccess symbols = do
  allowed <- getSymbolAccess
  case filter (not . allowed) symbols of
    []  -> return ()
    s:_ -> permissionDenied $
             "Searching by " <> symbolName s <> " needs a login"

-- | The search of the request as the viewer goes by it, and its
-- pictures (see 'viewerSearch').
getAtomAndSearch :: Handler (UrlParams, SearchResults)
getAtomAndSearch = getAtomParams >>= viewerSearch . snd

-- | The search that the pages of a picture (the viewer, and an image's
-- page reached with a search) go by, given the request's, with its
-- parameters and its pictures: the request's search, unless it finds
-- no pictures, as a search for folders (such as by kind of event)
-- never does. They then go by the search for everything, as the
-- viewer does without a search, rather than show a picture with
-- nothing to step to. Any picture of a folder is shown within the search that they go
-- by, whether or not the search finds it: its previous and next are
-- then the pictures found around it (see 'imageNeighbours').
viewerSearch :: Atom -> Handler (UrlParams, SearchResults)
viewerSearch atom = do
  -- Loads the repository on the first request (the search reads it).
  void getPics
  ctx <- getContext
  images <- liftIO $ searchImages ctx atom
  write <- getSearchWriter
  if Map.null (fst images)
    then (write ConstTrue,) <$> liftIO (searchImages ctx ConstTrue)
    else return (write atom, images)

atomAsParam :: Symbol -> Maybe ShortText -> (Text, Text)
atomAsParam s (Just t) = (symbolName s, TS.toText t)
atomAsParam s Nothing  = (negSymbolName s, "")

resolutionParam :: Text
resolutionParam = "res"

makeResParam :: Int -> [(Text, Text)]
makeResParam res = [(resolutionParam, sformat shown res)]

getResParam :: Handler (Maybe ImageSize)
getResParam = do
  res <- lookupGetParam resolutionParam
  case res of
    Nothing -> return Nothing
    Just v -> case parseDecimal v of
      Left msg   -> invalidArgs [msg]
      Right res' -> return . Just . ImageSize $ res'

-- | Helper to build an image bytes URL for a specific resolution.
imageBytesAtRes :: Image -> Int -> (Route App, [(Text, Text)])
imageBytesAtRes Image{imgParent = folder, imgName = iname} res =
  (ImageBytesR folder iname, makeResParam res)

-- | Helper to build a LensInfo route from a LensInfo.
lensInfoRoute :: LensInfo -> Route App
lensInfoRoute li = LensInfoR (deSymbolizeItem' $ liName li)

setHtmlTitle :: Text -> Widget
setHtmlTitle = setTitle . toHtml . ("Corydalis: " <>)

-- | Formats a keeper rate (see 'keeperRate') as a percentage.
formatKeeperRate :: Double -> TL.Text
formatKeeperRate = format (fixed 2 % "%") . (* 100)

counterOne :: Int64
counterOne = 1

-- | Text shown on the charts, which may come from the pictures' metadata
-- (e.g. camera and lens names), and so can't be trusted.
--
-- The charts' library (Plotly) reads a subset of HTML in the text it
-- shows (links, styled spans, line breaks), and decodes HTML entities;
-- the text is thus sent escaped, so that it shows as written. Only @&@,
-- @<@ and @>@ are escaped: that is enough to keep Plotly from reading
-- markup, and Yesod's HTML escaping (blaze's) can't be used, as it also
-- turns @"@ into @&quot;@, which Plotly doesn't decode (it only knows a
-- few named entities), so the quotes would show as @&quot;@.
--
-- Text known to be safe, and meant to be read as markup, isn't of this
-- type (e.g. the hover templates).
newtype PlotText = PlotText Text
  deriving (Eq, Show)

instance IsString PlotText where
  fromString = PlotText . fromString

instance ToJSON PlotText where
  toJSON (PlotText t) = String (escapePlotText t)

-- | Escapes the characters Plotly reads as markup (see 'PlotText').
escapePlotText :: Text -> Text
escapePlotText =
  Text.replace ">" "&gt;" . Text.replace "<" "&lt;" . Text.replace "&" "&amp;"

-- | Makes chart text from a name (e.g. from the pictures' metadata).
plotText :: ShortText -> PlotText
plotText = PlotText . TS.toText

data GraphData a b c = GraphData
  { gdName  :: PlotText
  , gdType  :: ShortText
  , gdX     :: Maybe [a]
  , gdY     :: Maybe [b]
  , gdZ     :: Maybe [c]
  , gdText  :: Maybe [PlotText]
  , gdMode  :: Maybe Text
  , gdExtra :: [(Text, Value)]
  }

instance Default (GraphData a b c) where
  def = GraphData { gdName = ""
                  , gdType = "scatter"
                  , gdX = Nothing
                  , gdY = Nothing
                  , gdZ = Nothing
                  , gdText = Nothing
                  , gdMode = Nothing
                  , gdExtra = []
                  }

instance (ToJSON a, ToJSON b, ToJSON c) => ToJSON (GraphData a b c) where
  toJSON GraphData {..} =
    object $ [ "name"  .= gdName
             , "type"  .= gdType
             , "x"     .= gdX
             , "y"     .= gdY
             , "z"     .= gdZ
             , "text"  .= gdText
             , "mode"  .= gdMode
             ] ++ map (\(a, b) -> fromText a .= b) gdExtra

computeApFLStats :: [Image] -> Map.Map (Double, Double) Int64
computeApFLStats =
  foldl' (\m i ->
             let e = imgExif i
                 fl = exifFocalLength e
                 aper = exifAperture e
             in case (fl, aper) of
                  (Just fl', Just aper') -> Map.insertWith (+) (fl', aper') counterOne m
                  _ -> m
         ) Map.empty

buildLensApFL :: [Image] -> Value
buildLensApFL images =
  let faml = Map.toList $ computeApFLStats images
      (xys, cnt) = unzip faml
      maxCnt = fromIntegral $ maybe 5 maximum $ fromNullable cnt
      (x, y) = unzip xys
      allApertures = sort y
      hoverFmt ((fl', ap'), cnt') =
        sformat (fixed 1 % "mm @ f/" % fixed 1 % ": " % int % " images")
        fl' ap' cnt'
      jsonl = def { gdName = ""
                  , gdType = "scatter"
                  , gdMode = Just "markers"
                  , gdX = Just x
                  , gdY = Just y
                  , gdExtra = [ ("colorscale", "YIGnBu")
                              , ("reversescale", Bool True)
                              , ("marker", object [ "size" .= (toJSON cnt::Value)
                                                  , "sizemin" .= toJSON (4::Int)
                                                  , "sizemode" .= String "area"
                                                  , "sizeref" .= toJSON (2.0 * maxCnt / (90 ** 2)::Double)
                                                  ])
                              , ("text", toJSON $ map hoverFmt faml)
                              , ("hoverinfo", "text")
                              ]
                  } :: GraphData Double Double Double
  in object [ "lensflap"  .= [jsonl]
            , "ytickvals" .= allApertures
            , "yticktext" .= map show allApertures
            ]

-- | Builds statistics for UI display from occurrence data.
-- Takes a default value for the "others" category, limits for top items to display
-- in bar chart and trend chart, accessor functions for item names, and a map of occurrences.
-- Returns a JSON object with two fields: "imagecount" (bar chart data) and "trends" (trend lines).
buildCamLensStats :: Ord a
                  => a                       -- ^ Default value for "others" category
                  -> Int                     -- ^ Limit for number of items to display in bar chart
                  -> Int                     -- ^ Limit for number of items to display in trend chart
                  -> (a -> ShortText)             -- ^ Function to extract item name for bar chart
                  -> (a -> ShortText)             -- ^ Function to extract item name for trend chart
                  -> Map ShortText (Occurrence a) -- ^ Map of camera/lens occurrences
                  -> Value                   -- ^ JSON object with "imagecount" and "trends"
buildCamLensStats others n1 n2 nameFn1 nameFn2 stats =
  let top1 = buildTopNItems others stats n1
      top2 = buildTopNItems others stats n2
      jsonl = foldl' (\a (cnt, _, k, li, _) ->
                        def { gdName = plotText (nameFn1 li)
                            , gdType = "bar"
                            , gdMode = Just "markers"
                            , gdX = Just [plotText k]
                            , gdY = Just [fromIntegral cnt]
                            , gdExtra = [("hovertemplate", "%{label}: %{y}<extra></extra>")]
                            }:a)
              ([]::[GraphData PlotText Int64 Int64]) top1
      jsont = foldl' (\a (_, _, _, li, tr) ->
                        let (d, c) = unzip $ Map.assocs tr
                            d' = map (uncurry $ sformat (int % "-" % int)) d
                            c' = map fromIntegral c
                        in
                        def { gdName = plotText (nameFn2 li)
                            , gdType = "bar"
                            , gdX = Just d'
                            , gdY = Just c'
                            , gdExtra = [("hovertemplate", "%{fullData.name}: %{value}<extra>%{label}</extra>")]
                            }:a)
              ([]::[GraphData Text Int64 Int64]) top2
  in object [ "imagecount" .= jsonl
            , "trends"     .= jsont
            ]

-- | Formats the length of a period between two days, both included,
-- in calendar years, months, weeks and days, keeping the two largest
-- non-zero units (e.g. "1 year and 2 months").
formatPeriod :: Day -> Day -> TL.Text
formatPeriod start end =
  let CalendarDiffDays allMonths allDays =
        diffGregorianDurationClip (addDays 1 end) start
      (years, months) = allMonths `quotRem` 12
      (weeks, days) = allDays `quotRem` 7
      pl :: Integer -> TL.Text
      pl n = if n > 1 then "s" else ""
      fpl :: Integer -> TL.Text -> Maybe TL.Text
      fpl n t = if n > 0
                then Just (format (int % " " % text % text) n t (pl n))
                else Nothing
      elems = [ fpl years "year"
              , fpl months "month"
              , fpl weeks "week"
              , fpl days "day"
              ]
  in TL.intercalate " and " $ take 2 $ catMaybes elems

-- | How the pages of the current request tell the person which search
-- they show: a search that came as text ('searchTextParam') by its
-- text, as the language writes it, and any other one by a description
-- of its filters. A word of the language is many filters, one for
-- each field that it is searched in, so describing them all would
-- bury the word that was typed. The search for everything has no
-- text, and is described.
getSearchDescriber :: Handler (Atom -> Text)
getSearchDescriber = do
  typed <- lookupGetParam searchTextParam
  return $ \atom ->
    let written = writeSearch atom
    in if isNothing typed || null written
         then atomDescription atom
         else written

-- | Parses the parameters to the (real) handler and build search-related
-- attributes.
searchContext :: Handler (Ctx, Config, [(Text, Text)], Atom, Text, Repository)
searchContext = do
  ctx <- getContext
  (_, atom) <- getAtomParams
  write <- getSearchWriter
  describe <- getSearchDescriber
  pics <- getPics
  return (ctx, ctxConfig ctx, write atom, atom, describe atom, pics)

-- | Gets the top N and the rest of non-"unknown" items from a
-- NameStats.
topN :: Int -> NameStats a -> ([a], [a])
topN n =
  splitAt n .
  map fst .
  sortBy (flip compare `on` snd) .
  foldl' (\l (a, b) ->
             case a of
               Nothing -> l
               Just a' -> (a', b):l
         ) [] .
  Map.toList

formatPicRate :: Integer -> Integer -> Integer -> Text
formatPicRate days pics period =
  let ddays = fromIntegral days::Double
      dpics = fromIntegral pics
      dperiod = fromIntegral period
      rate = dpics * dperiod / ddays
  in sformat (fixed 2) rate

formatFlashSource :: Maybe FlashSource -> Text
formatFlashSource f =
  case f of
    Nothing                  -> "unknown"
    Just FlashSourceNone     -> "no flash used"
    Just FlashSourceInternal -> "camera internal flash"
    Just FlashSourceExternal -> "external flash"

-- | Pick a random image from a list of images.
randomPick :: SearchResultsPics -> IO (Maybe Image)
randomPick images = do
  if Map.null images
    then return Nothing
    else do
      idx <- getStdRandom $ randomR (0, Map.size images - 1)
      -- This _should_ be safe, since idx in the right range. If not,
      -- well...
      return . Just . snd . Map.elemAt idx $ images

-- | A random number from zero up to below a number (above zero).
randomBelow :: Int -> IO Int
randomBelow n = getStdRandom $ randomR (0, n - 1)

-- | How many times 'randomShownImage' draws a position before it
-- draws among the pictures shown.
randomShownTries :: Int
randomShownTries = 32

-- | A random picture of the library, as browsing shows it: each
-- picture but the hidden components (see 'isHiddenComponent') with
-- the same chance, given a source of random numbers (see
-- 'randomBelow').
--
-- It draws a position among all the images, counted folder by folder,
-- and draws again if that is a hidden component; after
-- 'randomShownTries' draws, it draws among the pictures shown, which
-- needs a pass over all of them. Each draw is a walk over the folders;
-- unlike a search, it builds and caches nothing.
randomShownImage :: (Int -> IO Int) -> Repository -> IO (Maybe Image)
randomShownImage random repo
  | total == 0 = return Nothing
  | otherwise  = attempt randomShownTries
  where
    images = map pdImages . filter (not . Map.null . pdImages) . Map.elems $
             repoDirs repo
    total = sum (map Map.size images)
    -- The image at a position, counted folder by folder.
    at _ [] = Nothing
    at i (m:ms) = let n = Map.size m
                  in if i < n then Just (snd (Map.elemAt i m)) else at (i - n) ms
    attempt :: Int -> IO (Maybe Image)
    attempt 0 = do
      let visible = concatMap (filter (not . isHiddenComponent) . Map.elems) images
      if null visible
        then return Nothing
        else index visible <$> random (length visible)
    attempt k = do
      img <- (`at` images) <$> random total
      case img of
        Just i | not (isHiddenComponent i) -> return img
        _                                  -> attempt (k - 1)

-- | A part of a page updated in place while the repository is being
-- scanned (see js/live-update.ts), from its widget and whether it still
-- changes: as JSON, with its HTML (without the page around it) and
-- whether to ask for it again.
--
-- Only the widget's body is kept: a part can't bring style sheets or
-- scripts of its own (e.g. a @.lucius@ or @.julius@ file next to its
-- template), as these would be lost at each update.
liveUpdate :: (Widget, Bool) -> Handler Value
liveUpdate (part, changes) = do
  pc <- widgetToPageContent part
  html <- withUrlRenderer $ pageBody pc
  return $ object [ "html" .= renderHtml html
                  , "active" .= changes
                  ]

-- | Says what a folder looks like (the kind of event that its hint
-- suggests), and why.
hintDescription :: EventHint -> Text
hintDescription hint =
  "It looks like " <> kindPhrase (hintKind hint) <> ", as " <> why hint
  where
    why SeveralDays  = "its pictures span more than two days."
    why AWeekOrMore  = "its pictures span a week or more."
    why ManyPictures = "it has at least " <> tshow hintMinPics <> " pictures."
