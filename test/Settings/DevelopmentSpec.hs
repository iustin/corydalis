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

module Settings.DevelopmentSpec (spec) where

import           Settings.Development (SiteKind (..), builtSite,
                                       corydalisVersion, corydalisVersionInfo,
                                       siteKindName)
import           TestImport

spec :: Spec
spec = do
  describe "siteKindName" $
    it "names both kinds" $ do
      siteKindName PrivateSite `shouldBe` "private site"
      siteKindName PublicSite `shouldBe` "public site"
  describe "corydalisVersionInfo" $
    -- The tests are built without the public-site flag.
    it "names the version, and a private site build" $ do
      builtSite `shouldBe` PrivateSite
      corydalisVersionInfo `shouldBe`
        "Corydalis " ++ corydalisVersion ++ " (private site)"
