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

module Settings.StaticFilesSpec (spec) where

import           Data.Aeson           (Value, eitherDecodeFileStrict', withObject,
                                       (.:))
import           Data.Aeson.Types     (Parser, parseEither)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text            as T
import           Network.Wai.Test     (simpleBody, simpleHeaders)
import           System.Directory     (doesDirectoryExist, listDirectory)
import           Yesod.Core           (Yesod (addStaticContent), renderRoute)
import           Yesod.EmbeddedStatic (EmbeddedStatic)

import           Settings.StaticFiles (css_bundle_css,
                                       icons_apple_touch_icon_png,
                                       icons_favicon_svg, js_viewer_js,
                                       manifest_json)
import           TestImport

-- | Extracts @(src, type)@ pairs from a web app manifest's @icons@ array.
parseManifestIcons :: Value -> Parser [(Text, Text)]
parseManifestIcons = withObject "Manifest" $ \o -> do
  icons <- o .: "icons"
  mapM (withObject "Icon" $ \i -> (,) <$> i .: "src" <*> i .: "type") icons

-- | The files that the static subsite serves: those below @static/@,
-- except hidden ones, by their paths relative to it.
staticDirFiles :: IO [FilePath]
staticDirFiles = go "static"
  where
    go dir = do
      names <- sort <$> listDirectory dir
      fmap concat . forM (filter (not . ("." `isPrefixOf`)) names) $ \name -> do
        let path = dir </> name
        isDir <- doesDirectoryExist path
        if isDir
          then go path
          else return [path]

-- | Whether the last response sets a cookie.
responseSetsCookie :: YesodExample App Bool
responseSetsCookie = withResponse $ \response ->
  return $ any ((== "Set-Cookie") . fst) (simpleHeaders response)

-- | The URL path of a static route, without its query.
staticPath :: Route EmbeddedStatic -> Text
staticPath r = "/static/" <> T.intercalate "/" (fst $ renderRoute r)

spec :: Spec
spec = withApp $ do
  describe "the static subsite" $ do
    it "serves the files under /static/res/" $ do
      liftIO $ staticPath manifest_json
        `shouldBe` "/static/res/manifest.json"
      get $ StaticR manifest_json
      statusIs 200

    it "serves each file in static/ with its contents and type" $ do
      files <- liftIO staticDirFiles
      liftIO $ files `shouldSatisfy` (not . null)
      forM_ files $ \file -> do
        contents <- liftIO $ BL.readFile file
        let rel = fromMaybe file $ stripPrefix "static/" file
        get $ "/static/res/" <> T.pack rel
        statusIs 200
        withResponse $ \response -> liftIO $
          simpleBody response `shouldBe` contents
      get $ StaticR css_bundle_css
      assertHeader "Content-Type" "text/css"
      get $ StaticR js_viewer_js
      assertHeader "Content-Type" "text/javascript"
      get $ StaticR icons_favicon_svg
      assertHeader "Content-Type" "image/svg+xml"
      get $ StaticR icons_apple_touch_icon_png
      assertHeader "Content-Type" "image/png"

    it "serves the fonts that the style sheet refers to" $ do
      css <- liftIO $ readFileUtf8 "static/css/bundle.css"
      let fonts = [ T.takeWhile (/= '"') chunk
                  | chunk <- drop 1 (T.splitOn "url(\"../fonts/" css) ]
      liftIO $ fonts `shouldSatisfy` (not . null)
      forM_ fonts $ \font -> do
        -- Relative to the style sheet's URL.
        get $ "/static/res/fonts/" <> font
        statusIs 200

    it "serves the icons that the manifest refers to" $ do
      decoded <- liftIO $ eitherDecodeFileStrict' "static/manifest.json"
      icons <- either
        (\err -> liftIO (expectationFailure $
                   "Failed to parse manifest icons: " <> err) >> return [])
        return
        (decoded >>= parseEither parseManifestIcons)
      liftIO $ icons `shouldSatisfy` (not . null)
      forM_ icons $ \(src, mime) -> do
        -- Relative to manifest.json's URL (/static/res/manifest.json).
        get $ "/static/res/" <> src
        statusIs 200
        assertHeader "Content-Type" (encodeUtf8 mime)

    it "links the favicon and Apple touch icon from pages" $ do
      login
      checkRoute HomeR
      htmlCount "link[rel=icon][type=image/svg+xml][href*=icons/favicon.svg]" 1
      htmlCount "link[rel=apple-touch-icon][href*=icons/apple-touch-icon.png]" 1
      htmlCount "link[rel=icon][sizes=32x32][href$=/favicon.ico]" 1

    it "returns 404 for missing files" $ do
      get ("/static/res/no-such-file.js" :: Text)
      statusIs 404

    it "doesn't touch the session" $ do
      -- The static subsite answers without running Yesod's handler
      -- machinery, so the (cacheable) static files never carry the
      -- session cookie, unlike pages.
      login
      checkRoute HomeR
      responseSetsCookie >>= liftIO . (`shouldBe` True)
      result <- runHandler $
        addStaticContent "css" "text/css" "body { color: black; }"
      widget <- case result of
        Just (Right (route, _)) -> return [route]
        other -> liftIO (expectationFailure $
                   "Unexpected addStaticContent result: " <> show other)
                   >> return []
      forM_ (map StaticR [js_viewer_js, css_bundle_css] ++ widget) $ \route -> do
        get route
        statusIs 200
        responseSetsCookie >>= liftIO . (`shouldBe` False)

    it "serves the content generated by widgets" $ do
      result <- runHandler $
        addStaticContent "js" "text/javascript" "var widgetTest = 1;"
      case result of
        Just (Right (route, _)) -> do
          get route
          statusIs 200
          withResponse $ \response -> liftIO $ do
            simpleBody response `shouldSatisfy` (("widgetTest" :: LByteString) `isInfixOf`)
            lookup "Content-Type" (simpleHeaders response)
              `shouldBe` Just "text/javascript"
        other -> liftIO $ expectationFailure $
          "Unexpected addStaticContent result: " <> show other
