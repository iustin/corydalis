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

import           Application         (appMain)
import           Options.Applicative
import           Prelude
import           Settings.Development (corydalisVersionInfo)

-- | The settings files, given as arguments (--version and --help are
-- added in main). The RTS options (+RTS ... -RTS) are taken out of the
-- arguments before they get here.
parseSettingsFiles :: Parser [FilePath]
parseSettingsFiles =
  some (argument str (metavar "SETTINGS..." <>
                      help "The settings files (YAML); a setting in \
                           \several files is taken from the first one"))

main :: IO ()
main = do
  files <- execParser $
    info (helper <*> versionOption <*> parseSettingsFiles)
         (progDesc "Corydalis, a photo library browser")
  appMain files
  where versionOption = infoOption corydalisVersionInfo
                          (long "version" <> help "Show the version and exit")
