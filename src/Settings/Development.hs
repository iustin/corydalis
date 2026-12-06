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

{-# LANGUAGE CPP               #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell   #-}

module Settings.Development where

import           ClassyPrelude
import           Data.Text                  hiding (unpack)
import           Data.Text.IO
import           Language.Haskell.TH
import           Language.Haskell.TH.Syntax

development :: Bool
development =
#if DEVELOPMENT
  True
#else
  False
#endif

production :: Bool
production = not development

-- | The two builds: a private site, where all pages need a login, or
-- a public site (the public-site flag), where read-only pages don't.
data SiteKind = PrivateSite | PublicSite
  deriving (Eq, Show)

-- | Which of the two this binary is, from the same define as the
-- authorization's (in Foundation).
builtSite :: SiteKind
builtSite =
#if PUBLIC_SITE
  PublicSite
#else
  PrivateSite
#endif

-- | The name of a site kind, as --version shows it.
siteKindName :: SiteKind -> String
siteKindName PrivateSite = "private site"
siteKindName PublicSite  = "public site"

gitVersion :: String
gitVersion =
  $(addDependentFile "git-version" >>
    runIO (unpack . strip <$>
           Data.Text.IO.readFile "git-version") >>=
    stringE)

buildDate :: String
buildDate = __DATE__

corydalisVersion :: String
corydalisVersion = gitVersion ++ ", built on " ++ buildDate

-- | The version and the build's variant, for the executables'
-- --version option.
corydalisVersionInfo :: String
corydalisVersionInfo =
  "Corydalis " ++ corydalisVersion ++ " (" ++ siteKindName builtSite ++ ")"
