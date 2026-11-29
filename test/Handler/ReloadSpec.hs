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

module Handler.ReloadSpec (spec) where

import           Yesod.Core (defaultCsrfParamName)

import           TestImport

spec :: Spec
spec = parallel $ withApp $ do
  it "loads the reload page and checks GET doesn't work" $ do
    login
    checkRouteIs ReloadR 405
  it "starts a rescan from a form, redirecting without a message" $ do
    login
    performWithToken "POST" ReloadR
    followRedirectOK
    bodyNotContains "Rescan triggered"
  it "starts a rescan from the page's script, with a JSON reply" $ do
    login
    checkRoute HomeR
    token <- pageCsrfToken
    request $ do
      setMethod "POST"
      setUrl ReloadR
      addRequestHeader ("Accept", "application/json")
      addCsrfHeader token
    statusIs 200
    bodyContains "\"notice\":{\"kind\":\"success\",\"text\":\"Rescan triggered\"}"
    -- The rescan button and status link; whether the rescan is still
    -- going depends on how fast it is.
    bodyContains "\"rescan-status\":{\"active\":"
    bodyContains "form=\\\"rescan-form\\\""
  it "reports an anonymous JSON request as unauthenticated" $ do
    -- The page's script then says that the session has expired.
    get $ AuthR LoginR
    token <- pageCsrfToken
    request $ do
      setMethod "POST"
      setUrl ReloadR
      addRequestHeader ("Accept", "application/json")
      addCsrfHeader token
    statusIs 401
  it "marks the rescan forms for the page's script" $ do
    login
    checkRoute CurateR
    htmlCount "form[action$=/reload][data-rescan]" 2
  describe "returns to the referring page" $ do
    let reloadFrom referer = do
          login
          checkRoute HomeR
          token <- pageCsrfToken
          request $ do
            setMethod "POST"
            setUrl ReloadR
            addRequestHeader ("Referer", referer)
            addCsrfHeader token
    it "if it is on this site" $ do
      reloadFrom "http://localhost:3000/curate"
      responseLocation >>= liftIO . (`shouldBe` Just "http://localhost:3000/curate")
    it "but not if it is on another site" $ do
      reloadFrom "https://evil.example/curate"
      responseLocation >>= liftIO . (`shouldBe` Just "http://localhost:3000/")
    it "nor if it only starts with the site's address" $ do
      reloadFrom "http://localhost:3000.evil.example/curate"
      responseLocation >>= liftIO . (`shouldBe` Just "http://localhost:3000/")
  it "rejects a request without a CSRF token" $ do
    login
    post ReloadR
    statusIs 403
  it "rejects a request with a wrong CSRF token" $ do
    login
    request $ do
      setMethod "POST"
      setUrl ReloadR
      addPostParam defaultCsrfParamName "wrong"
    statusIs 403
  it "accepts the token from the form in the page layout" $ do
    login
    checkRoute HomeR
    request $ do
      setMethod "POST"
      setUrl ReloadR
      addPostParam "unused" "unused"
      addToken_ "form[action$=/reload] "
    followRedirectOK
  it "includes the token in the form on the curate page" $ do
    login
    checkRoute CurateR
    -- One in the page layout, one in the page itself.
    htmlCount "form[action$=/reload] input[name=_token]" 2
