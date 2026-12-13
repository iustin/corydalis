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

module Handler.SettingsSpec (spec) where

import           TestImport

import           Data.Time.LocalTime (getZonedTime)
import           Utils.TimeZone      (ZoneSources (..))

spec :: Spec
spec = parallel $ do
  zoneSourcesSpec
  pageSpec

pageSpec :: Spec
pageSpec = withApp $ do
  it "loads the settings page and checks it looks right" $ do
    login
    checkRoute SettingsR
    htmlAllContain "h1" "Settings"
  it "shows the maximum folder depth" $ do
    login
    checkRoute SettingsR
    bodyContains "looking for matching directories down to depth"
  it "shows the time zone" $ do
    login
    checkRoute SettingsR
    -- The tests' zone (see Main), and its current name.
    htmlAnyContain "li" "CET-1CEST,M3.5.0,M10.5.0/3"
    zone <- liftIO $ formatTime defaultTimeLocale "%Z (%Ez)" <$> getZonedTime
    htmlAnyContain "li" zone
  it "shows the directories quoted for a shell" $ do
    config <- ctxConfig . appContext <$> getTestYesod
    login
    checkRoute SettingsR
    bodyContains $ quotedPathHtml (cfgCacheDir config)
    forM_ (cfgSourceDirs config ++ cfgOutputDirs config) $
      bodyContains . quotedPathHtml

-- | The time zone's sources, other than the tests' own.
zoneSourcesSpec :: Spec
zoneSourcesSpec = do
  let withTZ tz = withAppChanged (\app -> app { appZoneSources = (appZoneSources app) { zsTZ = tz } })
  withTZ (Just "") $
    it "says an empty TZ is UTC" $ do
      login
      checkRoute SettingsR
      htmlAnyContain "li" "is set but empty: UTC"
  withTZ Nothing $
    it "says the local zone's file is used without TZ" $ do
      login
      checkRoute SettingsR
      htmlAnyContain "li" "variable is not set: the local zone"
