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
{-# LANGUAGE NoImplicitPrelude     #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE QuasiQuotes           #-}
{-# LANGUAGE RecordWildCards       #-}
{-# LANGUAGE TemplateHaskell       #-}
{-# LANGUAGE TupleSections         #-}
{-# LANGUAGE TypeFamilies          #-}
{-# LANGUAGE ViewPatterns          #-}

module Handler.FlaggedImages
  ( getFlaggedImagesR
  , getFlaggedImagesListR
  , getFlaggedArchiveR
  , postFlaggedArchiveR
  , getRemoveMyFlagsR
  , postRemoveMyFlagsR
  , putImageFlagR
  , deleteImageFlagR
  )
where

import           Control.Concurrent.STM.TSem  (signalTSem, waitTSem)
import qualified Control.Exception
import           Control.Monad.Trans.Resource (allocate, register)
import           Data.ByteString.Builder      (byteString)
import qualified Data.List.NonEmpty           as NonEmpty
import qualified Data.Text                    as Text
import           Database.Esqueleto.Legacy    ((?.), (^.))
import qualified Database.Esqueleto.Legacy    as E
import           Network.Wai.Handler.Warp     (pauseTimeout)
import           System.Log.FastLogger        (toLogStr)

import           Handler.List                 (counted)
import           Handler.Utils
import           Handler.Widgets
import           Import                       hiding (fileSize)
import           Pics                         (imageProcessedFile)
import           PictureArchive
import           Repository

-- | A flagged image, as a row of the page.
data FlaggedRow = FlaggedRow
  { frFolder  :: !ShortText
  , frName    :: !ImageName
  , frAuthors :: ![Maybe Text]
    -- ^ Who flagged it, without a name if the user no longer exists.
  , frMine    :: !Bool
    -- ^ Whether the current user did.
  , frImage   :: !(Maybe Image)
    -- ^ The image, if it is still in the library.
  }

-- | A download of flagged images, as the page offers it.
data FlaggedDownload = FlaggedDownload
  { fdScope    :: !FlagScope
  , fdName     :: !Text
  , fdFiles    :: !Int
    -- ^ How many files it has.
  , fdSize     :: !Integer
    -- ^ Their total size, as of the last scan.
  , fdLeftOut  :: !Int
    -- ^ How many of the flagged images are left out.
  , fdTooBig   :: !(Maybe Text)
    -- ^ How much it is over the size limit, if so (see 'overLimit').
  , fdPossible :: !Bool
    -- ^ Whether it has files, and not too large ones.
  }

flaggedDownload :: AppSettings -> FlagScope -> Text -> [FlaggedRow] -> FlaggedDownload
flaggedDownload settings scope name rows = FlaggedDownload
  { fdScope    = scope
  , fdName     = name
  , fdFiles    = length files
  , fdSize     = size
  , fdLeftOut  = length rows - length files
  , fdTooBig   = tooBig
  , fdPossible = not (null files) && isNothing tooBig
  }
  where files = archiveFiles $ mapMaybe frImage rows
        size = sum $ map (fromIntegral . fileSize . snd) files
        tooBig = overLimit settings size

-- | How much a download of the given size is over the limit, if it is.
-- The difference is named, as sizes are shown rounded, and one just over
-- the limit would look the same as the limit.
overLimit :: AppSettings -> Integer -> Maybe Text
overLimit settings size
  | size > limit = Just . pack $
      showBinary (size - limit) <> " over the limit of " <> showBinary limit
  | otherwise    = Nothing
  where limit = appDownloadSizeLimit settings

-- | Whether images can be downloaded together: never on a public site,
-- to keep the load of large downloads off it.
downloadsAllowed :: AppSettings -> Bool
downloadsAllowed settings =
  builtSite /= PublicSite && appDownloadSizeLimit settings > 0

-- | The flagged images of all the users, each on one row, whoever and
-- however many flagged it.
getFlaggedImagesR :: Handler Html
getFlaggedImagesR = do
  cuser <- requireAuthId
  flagged <- runDB
    $ E.select
    $ E.from $ \(flaggedimage `E.LeftOuterJoin` user) -> do
      E.on $ E.just (flaggedimage ^. FlaggedImageAuthorId) E.==. user ?. UserId
      E.orderBy [ E.asc (flaggedimage ^. FlaggedImageFolder)
                , E.asc (flaggedimage ^. FlaggedImageName)
                , E.asc (user ?. UserName)
                ]
      return (flaggedimage, user ?. UserName)
  pics <- getPics
  let flags = [ (flag, author) | (Entity _ flag, E.Value author) <- flagged ]
      image flag = (flaggedImageFolder flag, flaggedImageName flag)
      row sameImage =
        let (folder, name) = image . fst $ NonEmpty.head sameImage
        in FlaggedRow
             { frFolder  = folder
             , frName    = name
             , frAuthors = map snd $ toList sameImage
             , frMine    = any ((== cuser) . flaggedImageAuthorId . fst) sameImage
             , frImage   = lookupImage pics folder name
             }
      rows = map row $ NonEmpty.groupBy ((==) `on` image . fst) flags
      mine = length $ filter frMine rows
  settings <- appSettings <$> getYesod
  let downloads = [ flaggedDownload settings MyFlags "my flagged images" $
                      filter frMine rows
                  , flaggedDownload settings AllFlags "all flagged images" rows ]
  mtok <- reqToken <$> getRequest
  defaultLayout $ do
    setHtmlTitle "listing flagged images"
    $(widgetFile "flaggedimages")

-- | The flagged images that are still in the library, each once, however
-- many users flagged it.
flaggedImages :: FlagScope -> Handler [Image]
flaggedImages scope = do
  authors <- case scope of
    MyFlags  -> (\cuser -> [FlaggedImageAuthorId ==. cuser]) <$> requireAuthId
    AllFlags -> return []
  flagged <- runDB $
    selectList authors [Asc FlaggedImageFolder, Asc FlaggedImageName]
  pics <- getPics
  return . mapMaybe (uncurry $ lookupImage pics) $
    ordNub [ (flaggedImageFolder f, flaggedImageName f) | Entity _ f <- flagged ]

-- | The paths of the flagged images' processed files, one per line, for
-- use by other programs.
--
-- Each image is there once, with the file that the viewer shows (see
-- 'imageProcessedFile'). Those without one (images with only a raw file,
-- movies with no picture) are left out, and so are those no longer in
-- the library.
getFlaggedImagesListR :: FlagScope -> Handler Text
getFlaggedImagesListR scope = do
  images <- flaggedImages scope
  return . Text.unlines $
    map (pack . fileFullPath) (mapMaybe imageProcessedFile images)

-- | Shows the flagged images page, as 'getRemoveMyFlagsR' does.
getFlaggedArchiveR :: FlagScope -> Handler Html
getFlaggedArchiveR _ = redirect FlaggedImagesR

-- | Downloads the flagged images as one zip file, which is made while it
-- is sent (see "PictureArchive").
--
-- Whatever can be checked is checked before the start, as a download
-- can't show an error: if it is refused, the reply is the flagged images
-- page again, with the reason.
postFlaggedArchiveR :: FlagScope -> Handler TypedContent
postFlaggedArchiveR scope = do
  user <- requireAuthId >>= runDB . get404
  app <- getYesod
  let settings = appSettings app
      ctx = appContext app
      logfn = ctxLogger ctx
  unless (downloadsAllowed settings) notFound
  files <- archiveFiles <$> flaggedImages scope
  when (null files) $
    refuse conflict409 $
      "None of the flagged images can be downloaded: they have only a raw " <>
      "file or a movie, or are no longer in the library."
  -- Taken before the pictures are opened, as that uses the disk too, and
  -- freed at the end of the request, however it ends.
  (_, free) <- allocate (takeSlot $ appDownloads app) $ \taken ->
    when taken . atomically . signalTSem $ appDownloads app
  unless free $ refuse serviceUnavailable503
    "Other downloads are running; try again when one of them ends."
  (problems, entries) <- liftIO $
    partitionEithers <$> mapM (archiveEntry logfn (ctxConfig ctx)) files
  forM_ (headMay problems) $ \problem ->
    refuse conflict409 $ case length problems of
      1   -> problem
      bad -> problem <> " In all, " <> tshow bad <>
             " images can't be downloaded; the server's log names them."
  let size = sum $ map aeSize entries
  forM_ (overLimit settings size) $ \tooBig ->
    refuse conflict409 $
      "The images are too large to download together: they are " <> tooBig <> "."
  let what = "of " <> counted (length entries) "flagged image" "flagged images" <>
             " (" <> pack (showBinary size) <> ") by user " <> tshow (userName user)
  $logInfo $ "Starting the download " <> what
  -- A browser that goes away, or stalls for too long, raises nothing
  -- here, so the end of the request says it, if nothing else did.
  endLogged <- newIORef False
  void . register $ do
    logged <- readIORef endLogged
    unless logged . logfn LevelWarn . toLogStr $
      "The download " <> what <> " ended early"
  -- Only here is the reason known: over HTTP/2, the server doesn't log
  -- what breaks off a reply. An asynchronous exception is no failure: it
  -- stops the download, e.g. as the browser cancelled it.
  let broken e = liftIO $ do
        when (isSyncException e) $ do
          writeIORef endLogged True
          logfn LevelError . toLogStr $
            "The download " <> what <> " failed: " <> tshow (e :: SomeException)
        Control.Exception.throwIO e
  addHeader "Content-Disposition" "attachment; filename=\"flagged-images.zip\""
  -- Without it, nginx would write a large download to a temporary file.
  addHeader "X-Accel-Buffering" "no"
  -- The http2 library before 5.4.8 ends a reply that takes longer than
  -- the server's timeout (30 s), however well it flows. The timeout for
  -- a browser that takes no more data is another one, and still holds.
  waiRequest >>= liftIO . pauseTimeout
  respondSource "application/zip" $ do
    (archiveSource entries `catchC` broken) .| mapC (Chunk . byteString)
    writeIORef endLogged True
    $logInfo $ "Finished the download " <> what
  where
    takeSlot slots = atomically $
      (True <$ waitTSem slots) `orElse` return False
    refuse :: Status -> Text -> Handler a
    refuse status reason = do
      $logInfo $ "Refused a download of flagged images: " <> reason
      addNotice NoticeDanger reason
      getFlaggedImagesR >>= sendResponseStatus status

-- | Shows the flagged images page: if the session had ended when its
-- button was used, the login leads here.
getRemoveMyFlagsR :: Handler Html
getRemoveMyFlagsR = redirect FlaggedImagesR

-- | Removes all the flags of the current user, also of images that are
-- no longer in the library, and shows the flagged images page again.
postRemoveMyFlagsR :: Handler Html
postRemoveMyFlagsR = do
  cuser <- requireAuthId
  runDB $ deleteWhere [FlaggedImageAuthorId ==. cuser]
  redirect FlaggedImagesR

flagImageMsg :: Bool -> Text
flagImageMsg True  = "Image flagged"
flagImageMsg False = "Image already flagged!"

unFlagImageMsg :: Bool -> Text
unFlagImageMsg True  = "Image flag removed"
unFlagImageMsg False = "Image was not flagged!"

-- | Flags an image for the current user, returning whether they hadn't
-- flagged it already.
flagImage :: ShortText -> ImageName -> Handler Bool
flagImage folder iname = do
  _     <- getImage folder iname
  cuser <- requireAuthId
  r     <- runDB $ insertUnique $ FlaggedImage folder iname cuser
  return $ isJust r

-- | Removes the current user's flag of an image, returning whether
-- there was one. The flags of other users stay.
unFlagImage :: ShortText -> ImageName -> Handler Bool
unFlagImage folder iname = do
  cuser <- requireAuthId
  runDB $ do
    fi <- getBy $ UniqueFlaggedImage folder iname cuser
    case fi of
      Just (Entity fii _) -> delete fii >> return True
      Nothing             -> return False

-- | The JSON reply: the notice to show.
flagJson :: Text -> NoticeKind -> Handler Value
flagJson msg kind = returnJson $ Notice kind msg

-- | Sets or removes an image's flag, replying with JSON only: the flag
-- is changed by the page's script, as browsers can't send PUT or DELETE
-- requests from HTML forms.
flagHandler
  :: (ShortText -> ImageName -> Handler Bool)
  -> (Bool -> Text)
  -> ShortText
  -> ImageName
  -> Handler Value
flagHandler action msggen folder iname = do
  r <- action folder iname
  let msg  = msggen r
      kind = if r then NoticeSuccess else NoticeWarning
  flagJson msg kind

putImageFlagR :: ShortText -> ImageName -> Handler Value
putImageFlagR = flagHandler flagImage flagImageMsg

deleteImageFlagR :: ShortText -> ImageName -> Handler Value
deleteImageFlagR = flagHandler unFlagImage unFlagImageMsg
