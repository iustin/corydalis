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


{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Renaming the cache files from the names of older versions (a dash
-- and a bare suffix, e.g. @photo.jpg-1024@) to the current ones (see
-- 'cachedBasename'), so that an upgrade doesn't rebuild them; the cache
-- cleanup deletes the files with the old names otherwise.
--
-- This only looks at the names: the cache files of the pictures are in
-- the sub-directories of the cache directory (as the pictures' paths
-- are absolute), and each one with an old ending is renamed, whether
-- its picture still exists or not (the cache cleanup deletes those of
-- the pictures that are gone). Of the files at the root of the cache
-- directory, only the repository cache is renamed (see
-- 'oldRepositoryCacheName'); the others (the lock) and the temporary
-- directory are left alone.
module Cache.Rename
  ( RenameEvent (..)
  , RenameCounts (..)
  , newCacheName
  , oldRepositoryCacheName
  , renameCacheFiles
  ) where

import           Data.Char          (isDigit)
import qualified Data.Text          as Text
import           System.Directory   (listDirectory, renameFile)
import           System.Posix.Files (getSymbolicLinkStatus, isDirectory,
                                     isRegularFile)

import           Cache
import           Import.NoFoundation hiding (path)
import           Pics                (viewableEnding)

-- | What happened to one cache file with an old name, or would happen
-- in a dry run. The paths are absolute.
data RenameEvent
  = Renamed FilePath FilePath      -- ^ Renamed (old, new path).
  | TargetExists FilePath FilePath -- ^ Left alone, as a file with its
                                   -- new name exists (old, new path).
  | NameTooLong FilePath FilePath  -- ^ Left alone, as its new name is
                                   -- too long (old, new path), see
                                   -- 'isNameTooLongError'.
  | RenameFailed FilePath Text     -- ^ The rename failed.
  | ReadFailed FilePath Text       -- ^ Looking at a directory or an
                                   -- entry failed, so the files there
                                   -- weren't renamed.
  deriving (Show, Eq)

-- | How many cache files were renamed (or would be, in a dry run), were
-- left alone as their new names exist or are too long, or failed (a
-- rename, or looking at a directory or an entry).
data RenameCounts = RenameCounts
  { rcRenamed  :: !Int
  , rcExisting :: !Int
  , rcTooLong  :: !Int
  , rcFailed   :: !Int
  } deriving (Show, Eq)

-- | The current name of a cache file with an old name, if it has one:
-- the ending after the name's last dash, @exif@, @bexif@, @embedded2@,
-- or a positive number of up to nine digits (a preview's size, see
-- 'oldPreviewEnding'), becomes the current ending.
--
-- The images extracted before @embedded2@ (named @-embedded@) didn't
-- get the orientation of their file, so they keep their name, for the
-- cache cleanup to delete them.
newCacheName :: Config -> FilePath -> Maybe FilePath
newCacheName config name = do
  let (rsuffix, rest) = break (== '-') (reverse name)
      suffix = reverse rsuffix
  stem <- reverse <$> stripPrefix "-" rest
  guard . not $ null stem
  ending <- case suffix of
    "exif"      -> Just exifCacheEnding
    "bexif"     -> Just bExifCacheEnding
    "embedded2" -> Just viewableEnding
    _ | not (null suffix), length suffix <= 9, all isDigit suffix ->
          case readMay suffix of
            Just size | size > 0 -> Just $ oldPreviewEnding config size
            _                    -> Nothing
      | otherwise -> Nothing
  return $ stem ++ "." ++ ending

-- | The ending, in the current names, of a preview of the given size
-- with an old name: a thumbnail up to the configured thumbnail size, a
-- PNG, and a scaled preview above, a JPEG, as the old versions built
-- them.
--
-- This names the format the file has, not the one a preview of that
-- size is built in today (see 'scaledImagePath'): the thumbnails are
-- now JPEG images, so an old PNG thumbnail keeps a PNG name, which the
-- server doesn't look for, and the cache cleanup deletes, instead of
-- being served as a JPEG image. It does so only as long as the
-- configured thumbnail size is the one the old version ran with: with
-- a larger one, the old scaled previews up to it get a PNG name too,
-- and are deleted, so the upgrade notes ask to run the renaming first.
oldPreviewEnding :: Config -> Int -> String
oldPreviewEnding config size
  | size <= cfgThumbnailSize config = "thumb" ++ show size ++ ".png"
  | otherwise                       = "scaled" ++ show size ++ ".jpg"

-- | The old name of the repository cache, at the root of the cache
-- directory, now 'repositoryCacheName'.
oldRepositoryCacheName :: FilePath
oldRepositoryCacheName = "repo-cache"

-- | Renames the cache files with old names (see 'newCacheName'), or, in
-- a dry run, only reports what would be renamed.
--
-- A file whose new name is taken, or too long (the new endings are
-- longer), is left alone. The caller holds the
-- cache lock (see 'lockCache'), as nothing else must change the cache
-- meanwhile; renaming a file keeps its modification time, by which the
-- cache files are compared (see 'modifiedAt'), so the renamed files
-- are still up to date.
renameCacheFiles :: Bool                  -- ^ Whether this is a dry run.
                 -> Config
                 -> (RenameEvent -> IO ()) -- ^ Called for each file.
                 -> IO RenameCounts
renameCacheFiles dryRun config report = do
  counts <- newIORef (RenameCounts 0 0 0 0)
  let root = cfgCacheDir config
      record event = do
        modifyIORef' counts $ \c -> case event of
          Renamed {}      -> c { rcRenamed = rcRenamed c + 1 }
          TargetExists {} -> c { rcExisting = rcExisting c + 1 }
          NameTooLong {}  -> c { rcTooLong = rcTooLong c + 1 }
          RenameFailed {} -> c { rcFailed = rcFailed c + 1 }
          ReadFailed {}   -> c { rcFailed = rcFailed c + 1 }
        report event
      message = Text.pack . show
      unreadable path = record . ReadFailed path . message
      -- The entries of a directory, sorted for a stable report.
      entriesOf dir = tryIO (sort <$> listDirectory dir) >>=
                        either (\e -> [] <$ unreadable dir e) return
      visit dir = entriesOf dir >>= mapM_ (\name -> do
        let path = dir </> name
        tryIO (getSymbolicLinkStatus path) >>= \case
          Left e -> unreadable path e
          Right st
            | isDirectory st -> visit path
            | isRegularFile st -> forM_ (newCacheName config name) $
                renameOne path . (dir </>)
            -- Links and special files aren't cache files.
            | otherwise -> return ())
      renameFailed old new e
        | isNameTooLongError e = record $ NameTooLong old new
        | otherwise            = record . RenameFailed old $ message e
      renameOne old new =
        tryIO (getSymbolicLinkStatus new) >>= \case
          Right _ -> record $ TargetExists old new
          Left e | isDoesNotExistError e ->
                     if dryRun
                       then record $ Renamed old new
                       else tryIO (renameFile old new) >>=
                              either (renameFailed old new)
                                     (const . record $ Renamed old new)
                 | otherwise -> renameFailed old new e
  -- At the root, the directories, and the repository cache: its other
  -- files and the temporary directory aren't the cache files of
  -- pictures.
  rootEntries <- entriesOf root
  forM_ rootEntries $ \name -> do
    let path = root </> name
    unless (path == cacheTempDir config) $
      tryIO (getSymbolicLinkStatus path) >>= \case
        Left e -> unreadable path e
        Right st
          | isDirectory st -> visit path
          | isRegularFile st && name == oldRepositoryCacheName ->
              renameOne path (root </> repositoryCacheName)
          | otherwise -> return ()
  readIORef counts
