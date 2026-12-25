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
  , getRemoveMyFlagsR
  , postRemoveMyFlagsR
  , putImageFlagR
  , deleteImageFlagR
  )
where

import qualified Data.List.NonEmpty        as NonEmpty
import qualified Data.Text                 as Text
import           Database.Esqueleto.Legacy ((?.), (^.))
import qualified Database.Esqueleto.Legacy as E

import           Handler.Utils
import           Handler.Widgets
import           Import
import           Pics                      (imageJpegFile)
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

-- | The paths of the flagged images' JPEGs, one per line, for use by
-- other programs.
--
-- Each image is there once, with the JPEG that the viewer shows (see
-- 'imageJpegFile'). Those without one (images with only a raw file,
-- movies with no picture) are left out, and so are those no longer in
-- the library.
getFlaggedImagesListR :: FlagScope -> Handler Text
getFlaggedImagesListR scope = do
  images <- flaggedImages scope
  return . Text.unlines $
    map (pack . fileFullPath) (mapMaybe imageJpegFile images)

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
