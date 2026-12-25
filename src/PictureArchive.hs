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
{-# LANGUAGE OverloadedStrings #-}

-- | Downloading many images at once, as one zip file.
--
-- The zip is written while it is sent, from one file at a time, so it
-- needs neither temporary files nor much memory, whatever its size. The
-- price is that a problem can only be reported before the first byte;
-- after that, all that is left is to break off the download. So
-- 'archiveEntry' checks each file beforehand, and 'archiveSource' is
-- for the files that passed.
module PictureArchive
  ( ArchiveEntry(..)
  , archiveFiles
  , archiveEntry
  , archiveSource
  ) where

import           Codec.Archive.Zip.Writer     (ZipError (..), checkName, entry,
                                               writeZip)
import           Data.Conduit.List            (unconsM)
import qualified Data.Text.Short              as TS
import           Data.Time.LocalTime          (LocalTime, zonedTimeToLocalTime)
import           System.Log.FastLogger        (toLogStr)
import           UnliftIO.Exception           (bracket, throwIO, tryAny)

import           Import.NoFoundation          hiding (bracket, fileName,
                                               fileSize, throwIO, tryAny)
import           Pics
import           Repository
import           Utils.Timestamp              (zonedTimestamp)

-- | A file of the zip, checked and ready to be sent.
data ArchiveEntry = ArchiveEntry
  { aeName :: !Text
    -- ^ Its name in the zip, such as @folder/IMG_0001.jpg@.
  , aeSize :: !Integer
    -- ^ Its size when it was checked, in bytes. The zip has whatever the
    -- file holds when its turn comes.
  , aeTime :: !LocalTime
    -- ^ Its modification time, in the server's time zone, as a zip has
    -- no zones.
  , aeOpen :: !(IO Handle)
    -- ^ Opens it for reading, checking again that it may be read.
  }

-- | The processed files of those images that have one (see
-- 'imageProcessedFile'), with their names in the zip.
--
-- The names are unique, if the images are: the names of the folders are
-- unique, and in a folder, files with the same name are of the same
-- image.
archiveFiles :: [Image] -> [(Text, File)]
archiveFiles images =
  [ (TS.toText (imgParent img <> "/" <> fileName f), f)
  | img <- images, Just f <- [imageProcessedFile img] ]

-- | Checks that a file can be put in the zip, under the given name, by
-- opening it once. Returns the reason for the user if not; the log has
-- the details.
archiveEntry :: LogFn -> Config -> (Text, File) -> IO (Either Text ArchiveEntry)
archiveEntry logfn config (name, f) = do
  let open = ensureStorageFile logfn config f >> openRegularFile (fileFullPath f)
      refused reason = Left $ "Can't download " <> name <> ": " <> reason
  time <- zonedTimeToLocalTime <$> zonedTimestamp (fileMTime f)
  checked <- tryAny $ do
    either throwIO return $ checkName name
    size <- bracket open hClose hFileSize
    -- The library also stops there, but only once it has sent that much.
    when (size > maxEntrySize) . throwIO $ EntryTooLarge name
    return size
  case checked of
    Right size -> return . Right $ ArchiveEntry name size time open
    Left err -> do
      logfn LevelWarn $ "Cannot put " <> toLogStr (fileFullPath f) <>
        " in a zip file: " <> toLogStr (show err)
      return . refused $ failReason err

-- | Why a file can't be put in the zip, for the user.
failReason :: SomeException -> Text
failReason err
  | Just zipError <- fromException err = zipReason zipError
  | Just (ImageError reason) <- fromException err = reason
  | Just ioe <- fromException err, isDoesNotExistError ioe =
      "The file is no longer there; a rescan will update the library."
  | otherwise = "The file can't be read; the server's log says why."

-- | The largest file that a zip can hold without an extension that not
-- all programs read.
maxEntrySize :: Integer
maxEntrySize = 4294967294

-- | Why the zip can't hold a file, for the user.
zipReason :: ZipError -> Text
zipReason (EntryTooLarge _) = "The file is too large (4 GB or more)."
zipReason _ = "A zip file can't hold a file with this name (it can't \
              \have a backslash, or start like a Windows drive)."

-- | The zip with the given files, in pieces, reading one file at a time.
--
-- It throws if a file can't be read any more when its turn comes. The
-- file being read is closed with the resources of the monad, if the
-- download ends early.
archiveSource :: MonadResource m => [ArchiveEntry] -> ConduitT i ByteString m ()
archiveSource entries =
  writeZip yield (map zipEntry entries) >>= either (liftIO . throwIO) return
  where zipEntry e = entry (aeName e) (aeTime e) (lift . unconsM) $
                       sealConduitT (sourceIOHandle (aeOpen e))
