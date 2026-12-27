module Main (main) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef (newIORef, readIORef, writeIORef)
import Network.HTTP.Types (HeaderName, Status, status200, status302, status304, status404)
import Network.Wai (Application, defaultRequest)
import Network.Wai.Internal (Request (..), Response (..), ResponseReceived (..))
import System.Directory (createDirectoryIfMissing)
import System.FilePath (normalise, takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Obelisk.Asset.Serve.Wai

main :: IO ()
main = withSystemTempDirectory "serve-wai" $ \root -> do
  writeFixture root
  defaultMain $ tests root

-- | An asset directory laid out the way @assets.nix@'s @mkAsset@ writes it,
-- next to the unprocessed fallback directory.
writeFixture :: FilePath -> IO ()
writeFixture root = do
  let write path contents = do
        createDirectoryIfMissing True $ takeDirectory $ root </> path
        BS.writeFile (root </> path) contents
  write "assets/app.js/type" "redirect"
  write "assets/app.js/target" "0hash-app.js"
  write "assets/0hash-app.js/type" "immutable"
  write "assets/0hash-app.js/encodings/identity" "console.log('a long, uncompressed script');"
  write "assets/0hash-app.js/encodings/gzip" "gz"
  write "static/app.js" "console.log('a long, uncompressed script');"
  write "static/plain.txt" "plain"
  write "secret.txt" "secret"

tests :: FilePath -> TestTree
tests root =
  testGroup
    "obelisk-asset-serve-wai"
    [ testGroup
        "serveAsset"
        [ testCase "redirects a logical name to its hashed name" $ do
            r <- single "app.js" []
            status r @?= status302
            header "Location" r @?= Just "0hash-app.js"
            header "Cache-Control" r @?= lookup "Cache-Control" doNotCache
        , testCase "serves a hashed asset in the smallest accepted encoding, cached permanently" $ do
            r <- single "0hash-app.js" [("Accept-Encoding", "gzip, deflate")]
            status r @?= status200
            file r @?= Just (normalise (assets </> "0hash-app.js/encodings/gzip"))
            header "Content-Encoding" r @?= Just "gzip"
            header "Content-Type" r @?= Just (mimeTypeOf "app.js")
            header "Cache-Control" r @?= lookup "Cache-Control" cachePermanently
        , testCase "serves identity when the client accepts no encoding" $ do
            r <- single "0hash-app.js" []
            file r @?= Just (normalise (assets </> "0hash-app.js/encodings/identity"))
            header "Content-Encoding" r @?= Just "identity"
        , testCase "answers 304 to a conditional request for a hashed asset" $ do
            r <- single "0hash-app.js" [("If-Modified-Since", "Thu, 1 Jan 1970 00:00:00 GMT")]
            status r @?= status304
        , testCase "serves an unprocessed asset from the fallback directory, uncached" $ do
            r <- single "plain.txt" []
            file r @?= Just (normalise (static </> "plain.txt"))
            header "Cache-Control" r @?= lookup "Cache-Control" doNotCache
        , testCase "serves an unknown hashed name as its unhashed fallback" $ do
            r <- single "0stale-plain.txt" []
            file r @?= Just (normalise (static </> "plain.txt"))
        , testCase "answers 404 for a missing asset" $ do
            r <- single "missing.txt" []
            status r @?= status404
        , testCase "refuses a path that leaves the asset directories" $ do
            r <- single "../secret.txt" []
            status r @?= status404
        , testCase "refuses an absolute path" $ do
            r <- single (root </> "secret.txt") []
            status r @?= status404
        ]
    , testGroup
        "serveAssetInPlace"
        [ testCase "serves the hashed asset for a logical name, uncached" $ do
            r <- run (serveAssetInPlace assets static "app.js") (request [])
            status r @?= status200
            file r @?= Just (normalise (assets </> "0hash-app.js/encodings/identity"))
            header "Cache-Control" r @?= lookup "Cache-Control" doNotCache
        ]
    , testCase "mimeTypeOf knows WebAssembly" $
        mimeTypeOf "frontend.wasm" @?= "application/wasm"
    ]
  where
    assets = root </> "assets"
    static = root </> "static"
    single p hs = run (serveAsset assets static p) (request hs)

-- | A request with the given headers. The asset path is an argument of
-- 'serveAsset', so the request path does not matter.
request :: [(HeaderName, ByteString)] -> Request
request hs = defaultRequest {requestHeaders = hs}

-- | Run an application on a request and return its response.
run :: Application -> Request -> IO Response
run app req = do
  ref <- newIORef Nothing
  ResponseReceived <- app req $ \r -> writeIORef ref (Just r) >> pure ResponseReceived
  maybe (fail "the application did not respond") pure =<< readIORef ref

status :: Response -> Status
status = \case
  ResponseFile s _ _ _ -> s
  ResponseBuilder s _ _ -> s
  ResponseStream s _ _ -> s
  ResponseRaw _ r -> status r

header :: HeaderName -> Response -> Maybe ByteString
header name = lookup name . headers
  where
    headers = \case
      ResponseFile _ hs _ _ -> hs
      ResponseBuilder _ hs _ -> hs
      ResponseStream _ hs _ -> hs
      ResponseRaw _ r -> headers r

-- | The file a response serves, if any, as a normalised path.
file :: Response -> Maybe FilePath
file = \case
  ResponseFile _ _ path _ -> Just (normalise path) -- the code may build "dir/./file"
  _ -> Nothing
