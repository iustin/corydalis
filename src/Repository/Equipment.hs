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

-- | Filling in the camera and the lens that a movie's files don't
-- name, from the pictures taken with the same camera.
--
-- Older cameras write into their movies the camera's model but not its
-- serial number, and the lens's specification but not its name. As a
-- camera is known by its model and serial number together, and a lens by
-- its name, such a movie would count as taken by another camera, and
-- with another lens, than the pictures taken next to it.
--
-- 'fillEquipment' takes them from the images that do name them, but
-- only when there is a single choice: first among the images of the
-- movie's folder, and only if none of those fits, among those of the
-- whole library. The library can hold several bodies of a model (e.g.
-- the pictures of several photographers), and the movie's folder is the
-- better witness of which one took it; when several fit, nothing says
-- which is right, and the movie is left as it is.
module Repository.Equipment
  ( fillEquipment
  ) where

import qualified Data.Map.Strict      as Map
import qualified Data.Set             as Set

import           Exif
import           Import.NoFoundation
import           Repository

-- | A camera body: its serial number, and its name (see
-- 'exifCamera').
type Body = (SymbolizedItem, SymbolizedItem)

-- | A lens, with the serial number of the body it was used on, if
-- known.
type UsedLens = (Maybe SymbolizedItem, LensInfo)

-- | The cameras and the lenses that some images name.
data Equipment = Equipment
  { eqBodies :: !(Map SymbolizedItem (Set Body))
    -- ^ The bodies of each camera model.
  , eqLenses :: !(Map (SymbolizedItem, SymbolizedItem) (Set UsedLens))
    -- ^ The lenses of each specification used on each camera model
    -- (the keys are the model, then the specification). The model is
    -- there as different makers' lenses can have the same
    -- specification.
  }

instance Semigroup Equipment where
  Equipment b1 l1 <> Equipment b2 l2 =
    Equipment (Map.unionWith (<>) b1 b2) (Map.unionWith (<>) l1 l2)

instance Monoid Equipment where
  mempty = Equipment Map.empty Map.empty

-- | The cameras and the lenses that the images of a folder name.
folderEquipment :: PicDir -> Equipment
folderEquipment = foldl' addImage mempty . pdImages
  where
    addImage eq img =
      let exif = imgExif img
          lens = exifLens exif
          add key = Map.insertWith (<>) key . Set.singleton
      in case exifModel exif of
           Nothing    -> eq
           Just model -> Equipment
             { eqBodies = case (exifSerial exif, exifCamera exif) of
                 (Just serial, Just camera) -> add model (serial, camera) (eqBodies eq)
                 _                          -> eqBodies eq
             , eqLenses = if isLensNamed lens
                 then add (model, liSpec lens) (exifSerial exif, lens) (eqLenses eq)
                 else eqLenses eq
             }

-- | Whether a lens has a name of its own. A lens without one is named by
-- its specification.
isLensNamed :: LensInfo -> Bool
isLensNamed lens = liName lens `notElem` [liSpec lens, liName unknownLens]

-- | Fills in the cameras and the lenses of the movies whose files don't
-- name them (see the module's description), and computes again what the
-- folders derive from them. The folders must be finished (see
-- 'Repository.Build.finishFolder'). A folder where nothing is filled in
-- is returned as it is.
--
-- What is filled in is kept in the movies' own exif ('imgExif') only,
-- not in that of their files.
fillEquipment :: RepoDirs -> RepoDirs
fillEquipment dirs = Map.map fillFolder dirs
  where
    -- Only built when a movie needs it.
    library = foldMap folderEquipment dirs
    fillFolder dir =
      let filled = Map.mapMaybe (fillMovie (folderEquipment dir) library) (pdImages dir)
          images = filled `Map.union` pdImages dir
      in if Map.null filled
           then dir
           else dir { pdImages = images
                    , pdExif = buildGroupExif images
                    , pdStats = computeFolderStats dir { pdImages = images }
                    }

-- | A movie with its camera and lens filled in from the given equipment,
-- that of its folder, then that of the library; none if there is nothing
-- to fill in, or if it is not a movie.
fillMovie :: Equipment -> Equipment -> Image -> Maybe Image
fillMovie folder library img = do
  guard $ imgType img == MediaMovie
  let exif = imgExif img
      lens = exifLens exif
  model <- exifModel exif
  let -- What fits in the folder, or if nothing does, in the library.
      candidates pick key =
        case Map.lookup key (pick folder) of
          Just found -> found
          Nothing    -> Map.findWithDefault Set.empty key (pick library)
      body = do
        guard $ isNothing (exifSerial exif)
        onlyOne $ candidates eqBodies model
      namedLens = do
        guard $ not (isLensNamed lens) && liSpec lens /= liSpec unknownLens
        chooseLens (exifSerial exif <|> fst <$> body) lens $
          candidates eqLenses (model, liSpec lens)
      withBody (serial, camera) e = e { exifSerial = Just serial, exifCamera = Just camera }
      withLens l e = e { exifLens = l }
  guard $ isJust body || isJust namedLens
  return img { imgExif = maybe id withBody body . maybe id withLens namedLens $ exif }

-- | A movie's lens with the name of the given ones, if they all have the
-- same one. Its other fields are filled in only where it has none, and
-- only if the lenses don't differ in them either.
--
-- As different photographers can have their own copies of a lens, its
-- serial number is taken only from the lenses used on the movie's body
-- (whose serial number is given), if that is known.
chooseLens :: Maybe SymbolizedItem -> LensInfo -> Set UsedLens -> Maybe LensInfo
chooseLens body lens found = do
  let onBody = Set.filter ((\serial -> isJust serial && serial == body) . fst) found
      fill field from = field lens <|> join (onlyOne (Set.map (field . snd) from))
  name <- onlyOne $ Set.map (liName . snd) found
  return lens { liName = name
              , liFL = fill liFL found
              , liAp = fill liAp found
              , liSerial = fill liSerial onBody }

-- | The element of a set that has only one.
onlyOne :: Set a -> Maybe a
onlyOne found =
  case Set.toList found of
    [x] -> Just x
    _   -> Nothing
