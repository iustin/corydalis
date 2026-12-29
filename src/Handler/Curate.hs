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
{-# LANGUAGE RecordWildCards       #-}
{-# LANGUAGE TemplateHaskell       #-}
{-# LANGUAGE TupleSections         #-}
{-# LANGUAGE TypeFamilies          #-}

module Handler.Curate
  ( getCurateR
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Set        as Set
import qualified Data.Text       as Text
import qualified Data.Text.Short as TS

import           Exif            (gExifFlashMode, gExifFlashSrc, lensShortName)
import           Handler.Events  (declaredFolders, suggestedFolders)
import           Handler.Items
import           Handler.Utils
import           Handler.Widgets (showDateRange)
import           Import          hiding (Status)
import           Indexer
import           Repository
import           Stats               (Occurrence (..))

-- | Data of a chart's series; the text shown is escaped (see 'PlotText').
data XGraphData a b = XGraphData
  { xgdName       :: PlotText
  , xgdType       :: Text
  , xgdX          :: [a]
  , xgdY          :: [b]
  , xgdText       :: Maybe [PlotText]
--  , gdYAxis :: Maybe Text
  , xgdMode       :: Maybe Text
  , xgdYaxis      :: Maybe Text
  , xgdMarkerSize :: Maybe Int
  }

instance Default (XGraphData a b) where
  def = XGraphData { xgdName = ""
                   , xgdType = "scatter"
                   , xgdX = []
                   , xgdY = []
                   , xgdText = Nothing
                   , xgdMode = Nothing
                   , xgdYaxis = Nothing
                   , xgdMarkerSize = Just 15
                  }

instance (ToJSON a, ToJSON b) => ToJSON (XGraphData a b) where
  toJSON XGraphData {..} =
    object [ "name"  .= xgdName
           , "type"  .= xgdType
           , "x"     .= xgdX
           , "y"     .= xgdY
           , "text"  .= xgdText
           , "yaxis" .= xgdYaxis
           , "mode"  .= xgdMode
           , "marker" .= maybe (object []) (\ms -> object [ "size" .= map (const ms) xgdX]) xgdMarkerSize
           ]

-- | Holds words that should be filtered out from the lens graph.
--
-- All vendors are going overboard… this is not helpful for the
-- graph. Full text remains available in lens list.
hideLensWords :: Set Text
hideLensWords = Set.fromList
  [ "AF-S"
  , "VR"
  , "M.Zuiko"
  , "Digital"
  , "AF"
  , "ED"
  , "DG"
  , "Asph."
  , "Power"
  , "OIS"
  , "Pro"
  , "IS"
  , "FL"
  ]

getCurateR :: Handler TypedContent
getCurateR = do
  pics <- getPics
  foldersR <- getFoldersRoute
  let RepoStats
        (Stats unprocessed standalone processed orphaned untracked movies
             rawsize procsize standalonesize sidecarsize untrksize moviesize
             bycamera bylens _pplcnt daterange _shapes _aspects _roles) fcm _ =
          repoStats pics
      allpics = unprocessed + standalone + processed + movies
      totalsize = rawsize + procsize + standalonesize + sidecarsize + untrksize + moviesize
      fstats = Map.toAscList fcm
      numfolders = Map.size $ repoDirs pics
      numLenses = Map.size bylens
      numCameras = Map.size bycamera
      -- TODO: deduplicate with Utils and possibly other uses.
      -- TODO: resolve deSymbolize.
      buildTop10 m n = let allItems = sortBy (flip compare) $
                             Map.foldlWithKey' (\a k (Occurrence cnt sz _ _ _ _) ->
                                                  (cnt, sz, deSymbolizeItem' k):a) [] m
                           top10 = if length allItems > n
                                     then let t10 = reverse $ take (n-1) allItems
                                              r  = drop (n-1) allItems
                                              StrictPair rc rs =
                                               foldl' (\(StrictPair c s) (cnt, sz, _) ->
                                                         StrictPair (c+cnt) (s+sz))
                                                 (StrictPair 0 0) r
                                          in (rc, rs, "Others"): t10
                                     else allItems
                       in top10
      top10c = buildTop10 bycamera 10
      json = foldl' (\a (cnt, sz, k) ->
                       def { xgdName = plotText k
                           , xgdType = "scatter"
                           , xgdMode = Just "markers"
                           , xgdX = [fromIntegral cnt]
                           , xgdY = [fromIntegral sz]
                           }:a)
               ([]::[XGraphData Int64 Int64]) top10c
      -- TODO: resolve deSymbolize
      top10l = buildTopNItems lensOthers (Map.mapKeys deSymbolizeItem' bylens) 12
      top10l' = map (\(a,b,txt,d, t) ->
                       let w = Text.words $ TS.toText txt
                           w' = filter (not . (`Set.member` hideLensWords)) w
                       in (a, b, Text.unwords w', d, t)) top10l
      jsonl = foldl' (\a (cnt, _, k, li, _) ->
                        def { xgdName = plotText (lensShortName li)
                            , xgdType = "bar"
                            , xgdMode = Just "markers"
                            , xgdX = [PlotText k]
                            , xgdY = [fromIntegral cnt]
                            }:a)
              ([]::[XGraphData PlotText Int64]) top10l'
      perFolderStats = Map.foldl'
                       (\l f -> let stats = pdStats f
                                in (fromIntegral $ totalStatsSize stats,
                                    fromIntegral $ totalStatsCount stats,
                                    pdName f):l) [] (repoDirs pics)
      (xdata, ydata, textdata) = unzip3 perFolderStats
      j2 = [ def { xgdName = "Folders"
                 , xgdType = "scatter"
                 , xgdMode = Just "markers"
                 , xgdX = xdata
                 , xgdY = ydata
                 , xgdText = Just (map plotText textdata)
                 }::XGraphData Int64 Int64
           ]
      perYearStats = let stats = Map.foldl'
                          (\l f -> Map.foldl' (\l' p ->
                            let picYear = imageYear p
                                is = updateStatsWithPic zeroStats p
                            in Map.insertWith sumStats picYear is l') l (pdImages f)
                          ) Map.empty (repoDirs pics)
                      in Map.foldlWithKey' (\l k s -> (fromIntegral $ totalStatsSize s,
                                                       fromIntegral $ totalStatsCount s,
                                                       k):l) [] stats
      (yssize, yscount, ysyears) = unzip3 perYearStats
      -- FIXME: map the "no-year" case to something better. For now, use -
      -- 2, so there's a clear gap.
      no_year = maybe 0 (\x -> minimum x - 2) . fromNullable . catMaybes $ ysyears
      years_values = map (fromIntegral . fromMaybe no_year) ysyears
      json_years_count = def
        { xgdName = "Count"
        , xgdType = "scatter"
        , xgdMode = Nothing
        , xgdX = years_values
        , xgdY = map fromInteger yscount
        , xgdText = Nothing
        , xgdMarkerSize = Nothing
        }::XGraphData Int64 Int64
      json_years_size = def
        { xgdName = "Size"
        , xgdType = "scatter"
        , xgdMode = Nothing
        , xgdX = years_values
        , xgdY = map fromInteger yssize
        , xgdText = Nothing
        , xgdYaxis = Just "y2"
        , xgdMarkerSize = Nothing
        }::XGraphData Int64 Int64

      perMonthStats = let stats = Map.foldl'
                            (\l f -> Map.foldl' (\l' p ->
                              let picYM = imageYearMonth p
                                  is = updateStatsWithPic zeroStats p
                              in Map.insertWith sumStats picYM is l') l (pdImages f)
                            ) Map.empty (repoDirs pics)
                      in Map.foldlWithKey' (\l k s -> (fromIntegral $ totalStatsSize s,
                                                       fromIntegral $ totalStatsCount s,
                                                       k):l) [] stats
      (mssize, mscount, msdates) = unzip3 perMonthStats
      -- FIXME: map the "no-date" case to something better. For now, use -
      -- 2, so there's a clear gap.
      no_date = maybe (0, 1) (\x -> let (y, m) = minimum x in (y-2, m)) . fromNullable . catMaybes $ msdates
      formatMonth (y, m) = sformat (left 4 '0' % "-" % left 2 '0') y m
      month_values = map (formatMonth . fromMaybe no_date) msdates
      json_months_count = def
        { xgdName = "Count"
        , xgdType = "scatter"
        , xgdMode = Nothing
        , xgdX = month_values
        , xgdY = map fromInteger mscount
        , xgdText = Nothing
        , xgdMarkerSize = Nothing
        }::XGraphData Text Int64
      json_months_size = def
        { xgdName = "Size"
        , xgdType = "scatter"
        , xgdMode = Nothing
        , xgdX = month_values
        , xgdY = map fromInteger mssize
        , xgdText = Nothing
        , xgdYaxis = Just "y2"
        , xgdMarkerSize = Nothing
        }::XGraphData Text Int64

      problems = topN 3 $ repoProblems pics
      -- FIXME: improve the breakdown computation.
      suggestedEvents = length (suggestedFolders pics)
      declared = map (pdEvent . fst) (declaredFolders pics)
      declaredEvents = length (mapMaybe taggedEvent declared)
      declaredDayToDay = length declared - declaredEvents
      problems' = bimap (map TS.toText) (map TS.toText) problems
      exifstats = repoExif pics
      imageFilter s = (ListImagesR, writtenSearchParams (Status s))
      folderFilter cs =
        (foldersR, writtenSearchParams (anyAtom (map FClass cs)))
  allowed <- getSymbolAccess
  isAuth <- isJust <$> maybeAuthId
  let html = do
        setTitle "Corydalis: curate"
        mtok <- reqToken <$> getRequest
        $(widgetFile "curate")
  defaultLayoutJson html (return $ object [ "global" .= json
                                          , "folders" .= j2
                                          , "lenses"  .= jsonl
                                          , "years"   .= [json_years_size, json_years_count]
                                          , "months"  .= [json_months_size, json_months_count]
                                          ])
