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
-- 'fillEquipment' takes them from the images that do name them. For the
-- camera, those of its model in the movie's folder come first, if they
-- are all from one body, as the library can hold several bodies of a
-- model (e.g. in the pictures of several photographers), and the folder
-- is the better witness of which one took the movie. Otherwise the
-- library decides, if nearly all its images of the model are from one
-- body (see 'mainBody'). The lens is looked for among those used on
-- that body, then among the others. When there is still more than one
-- choice, nothing says which is right, and the movie is left as it is.
module Repository.Equipment
  ( fillEquipment
  ) where

import           Control.Monad        (mfilter)
import qualified Data.Map.Strict      as Map
import qualified Data.Set             as Set

import           Exif
import           Import.NoFoundation
import           Repository

-- | A camera body of a known model: its serial number.
type Body = SymbolizedItem

-- | A lens, with the serial number of the body it was used on, if
-- known.
type UsedLens = (Maybe Body, LensInfo)

-- | The cameras and the lenses that some images name.
data Equipment = Equipment
  { eqBodies :: !(Map SymbolizedItem (Map Body Int))
    -- ^ The bodies of each camera model, with the number of images from
    -- each.
  , eqLenses :: !(Map (SymbolizedItem, SymbolizedItem) (Set UsedLens))
    -- ^ The lenses of each specification used on each camera model
    -- (the keys are the model, then the specification). The model is
    -- there as different makers' lenses can have the same
    -- specification.
  }

instance Semigroup Equipment where
  Equipment b1 l1 <> Equipment b2 l2 =
    Equipment (Map.unionWith (Map.unionWith (+)) b1 b2) (Map.unionWith (<>) l1 l2)

instance Monoid Equipment where
  mempty = Equipment Map.empty Map.empty

-- | The cameras and the lenses that the images of a folder name.
folderEquipment :: PicDir -> Equipment
folderEquipment = foldl' addImage mempty . pdImages
  where
    addImage eq img =
      let exif = imgExif img
          lens = exifLens exif
      in case exifModel exif of
           Nothing    -> eq
           Just model -> Equipment
             { eqBodies = case exifSerial exif of
                 Just body -> Map.insertWith (Map.unionWith (+)) model
                                (Map.singleton body 1) (eqBodies eq)
                 Nothing   -> eqBodies eq
             , eqLenses = if isLensNamed lens
                 then Map.insertWith (<>) (model, liSpec lens)
                        (Set.singleton (exifSerial exif, lens)) (eqLenses eq)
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
-- that of its folder and that of the library; none if there is nothing
-- to fill in, or if it is not a movie.
fillMovie :: Equipment -> Equipment -> Image -> Maybe Image
fillMovie folder library img = do
  guard $ imgType img == MediaMovie
  let exif = imgExif img
      lens = exifLens exif
  model <- exifModel exif
  let body = do
        guard $ isNothing (exifSerial exif)
        chooseBody folder library model
      namedLens = do
        guard $ not (isLensNamed lens) && liSpec lens /= liSpec unknownLens
        chooseLens folder library model (exifSerial exif <|> body) lens
      withBody serial e =
        e { exifSerial = Just serial
          , exifCamera = Just . mkSymbolizedItem $
              cameraName (Just (deSymbolizeItem model)) (deSymbolizeItem serial) }
      withLens l e = e { exifLens = l }
  guard $ isJust body || isJust namedLens
  return img { imgExif = maybe id withBody body . maybe id withLens namedLens $ exif }

-- | The body of the given model that took a movie, from the equipment
-- of its folder and of the library: the only one of the folder, or else
-- the library's main one. If the folder has several, the main one must
-- be among them.
chooseBody :: Equipment -> Equipment -> SymbolizedItem -> Maybe Body
chooseBody folder library model =
  case Map.keys inFolder of
    [body] -> Just body
    []     -> main
    _      -> mfilter (`Map.member` inFolder) main
  where
    bodiesOf = Map.findWithDefault Map.empty model . eqBodies
    inFolder = bodiesOf folder
    main = mainBody (bodiesOf library)

-- | The body that more than 95% of the images of a camera model are
-- from, given the number of images from each. A library usually has the
-- pictures of one owner, with a few from other people, who can have the
-- same camera; two bodies in regular use are never told apart by this.
mainBody :: Map Body Int -> Maybe Body
mainBody counts =
  listToMaybe [ body | (body, images) <- Map.toList counts, images * 100 > total * 95 ]
  where total = sum counts

-- | A movie's lens, with the name of the lenses of its specification
-- used on the given camera model, from the equipment of its folder and
-- of the library; none if they have several names. Its other fields are
-- filled in only where it has none, and only if those lenses that have
-- them don't differ in them either.
--
-- The lenses used on the movie's body (whose serial number is given, if
-- known) come first, then those used on others, each time those of the
-- folder before those of the library. As different photographers can
-- have their own copies of a lens, its serial number is taken only from
-- the lenses used on the movie's body.
chooseLens :: Equipment -> Equipment -> SymbolizedItem -> Maybe Body
           -> LensInfo -> Maybe LensInfo
chooseLens folder library model body lens = do
  let lensesOf = Map.findWithDefault Set.empty (model, liSpec lens) . eqLenses
      isOnBody (serial, _) = isJust serial && serial == body
      onBody = Set.filter isOnBody
      inBoth = [lensesOf folder, lensesOf library]
  found <- find (not . Set.null) (map onBody inBoth ++ inBoth)
  -- A lens lacks a field if a file lost it (e.g. in an export): that says
  -- nothing against the others' value.
  let fill field from =
        field lens <|> onlyOne (Set.fromList (mapMaybe (field . snd) (Set.toList from)))
  name <- onlyOne $ Set.map (liName . snd) found
  return lens { liName = name
              , liFL = fill liFL found
              , liAp = fill liAp found
              , liSerial = fill liSerial (onBody found) }

-- | The element of a set that has only one.
onlyOne :: Set a -> Maybe a
onlyOne found =
  case Set.toList found of
    [x] -> Just x
    _   -> Nothing
