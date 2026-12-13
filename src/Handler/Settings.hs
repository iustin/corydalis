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

module Handler.Settings
  ( getSettingsR
  ) where

import           Handler.Utils
import           Import

import qualified Data.Set            as Set
import           Data.Time.LocalTime (getZonedTime)
import           System.Directory    (getSymbolicLinkTarget)
import           Utils.TimeZone      (ZoneSources (zsTZ))

-- | The local time zone's file, used when the @TZ@ variable is not
-- set.
localTimeFile :: FilePath
localTimeFile = "/etc/localtime"

getSettingsR :: Handler Html
getSettingsR = do
  config <- getConfig
  -- The time zone the pages show times in: the TZ variable, else the
  -- local zone's file (and the zone file it links to, which names
  -- it), and the zone's current name and offset.
  tzVariable <- zsTZ . appZoneSources <$> getYesod
  localTimeLink <- liftIO $ either (const Nothing) Just <$>
                     tryIO (getSymbolicLinkTarget localTimeFile)
  now <- liftIO getZonedTime
  let currentZone = formatTime defaultTimeLocale "%Z (%Ez)" now
  defaultLayout $ do
    setTitle "Corydalis: Settings"
    $(widgetFile "settings")
