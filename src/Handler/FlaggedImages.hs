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
  , putImageFlagR
  , deleteImageFlagR
  )
where

import qualified Data.Text                 as Text
import           Database.Esqueleto.Legacy ((?.), (^.))
import qualified Database.Esqueleto.Legacy as E

import           Handler.Utils
import           Handler.Widgets
import           Import
import           Repository

getFlaggedImagesR :: Handler Html
getFlaggedImagesR = do
  flagged <- runDB
    $ E.select
    $ E.from $ \(flaggedimage `E.LeftOuterJoin` user) -> do
      E.on $ E.just (flaggedimage ^. FlaggedImageAuthorId) E.==. user ?. UserId
      return ( flaggedimage ^. FlaggedImageFolder
             , flaggedimage ^. FlaggedImageName
             , user ?. UserName
             )
  pics <- getPics
  let flagged' = map (\(E.Value dir, E.Value name, E.Value author) ->
                         let img = lookupImage pics dir name
                         in (dir, name, author, img)) flagged
  defaultLayout $ do
    setHtmlTitle "listing flagged images"
    $(widgetFile "flaggedimages")

-- | The paths of the flagged images' processed files, one per line, for
-- use by other programs.
--
-- Each image is there once, with the processed picture that the viewer
-- shows. Those without one (unprocessed images, movies with no picture)
-- are left out, and so are those no longer in the library.
getFlaggedImagesListR :: Handler Text
getFlaggedImagesListR = do
  flagged <- runDB $
    selectList [] [Asc FlaggedImageFolder, Asc FlaggedImageName]
  pics <- getPics
  let images = mapMaybe (\(Entity _ f) ->
                           lookupImage pics (flaggedImageFolder f) (flaggedImageName f))
                        flagged
      processed = mapMaybe (headMay . imgJpegPath) images
  return . Text.unlines $ map (pack . fileFullPath) processed

flagImageMsg :: Bool -> Text
flagImageMsg True  = "Image flagged"
flagImageMsg False = "Image already flagged!"

unFlagImageMsg :: Bool -> Text
unFlagImageMsg True  = "Image flag removed"
unFlagImageMsg False = "Image was not flagged!"

flagImage :: ShortText -> ImageName -> Handler Bool
flagImage folder iname = do
  _     <- getImage folder iname
  cuser <- requireAuthId
  r     <- runDB $ insertUnique $ FlaggedImage folder iname cuser
  return $ isJust r

unFlagImage :: ShortText -> ImageName -> Handler Bool
unFlagImage folder iname = runDB $ do
  let u = UniqueFlaggedImage folder iname
  fi <- getBy u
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
