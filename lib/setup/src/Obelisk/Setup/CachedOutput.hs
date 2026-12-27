-- | Content-addressed caching for a single generated output file.
--
-- The cache key covers the ordered input paths and their contents plus the
-- output contents. The sidecar is a hidden dotfile next to the output so it
-- does not join browser asset namespaces.
module Obelisk.Setup.CachedOutput
  ( cachedOutput
  ) where

import Control.Exception (bracket)
import Control.Monad (when)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.Bits (shiftR, (.&.))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.Char (intToDigit, isHexDigit)
import Data.Word (Word64)
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , removeFile
  , renameFile
  )
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO
  ( Handle
  , IOMode (ReadMode)
  , hClose
  , openBinaryTempFile
  , withBinaryFile
  )

-- | Run @action@ on a temporary path when the cache does not already hold a
-- valid output for the ordered inputs. A returned 'True' means the action ran;
-- 'False' means the existing output and sidecar were a cache hit.
cachedOutput :: FilePath -> [FilePath] -> (FilePath -> IO ()) -> IO Bool
cachedOutput output inputs action = do
  stampM <- readStamp sidecar
  hit <- case stampM of
    Nothing -> pure False
    Just stamp -> validate stamp
  if hit
    then pure False
    else do
      let dir = takeDirectory output
          base = takeFileName output
      createDirectoryIfMissing True dir
      inputBefore <- hashInputs inputs
      withTempPath dir ("." <> base <> ".tmp") $ \tmpOutput -> do
        action tmpOutput
        inputAfter <- hashInputs inputs
        when (inputBefore /= inputAfter)
          $ ioError
          $ userError
          $ "[Setup] Inputs changed while generating cached output for " <> output
        outputHash <- hashFile tmpOutput
        withTempPath dir ("." <> base <> ".cache.tmp") $ \tmpSidecar -> do
          BS.writeFile tmpSidecar (renderStamp (Stamp (toHex inputAfter) (toHex outputHash)))
          renameFile tmpOutput output
          renameFile tmpSidecar sidecar
        pure True
  where
    sidecar = takeDirectory output </> ("." <> takeFileName output <> ".cache")

    validate stamp = do
      outputExists <- doesFileExist output
      if not outputExists
        then pure False
        else do
          outputHash <- hashFile output
          if toHex outputHash /= stampOutput stamp
            then pure False
            else do
              inputHash <- hashInputs inputs
              pure (toHex inputHash == stampInput stamp)

-- | The stored cache entry: hex digests of the ordered input paths and bytes
-- and of the output bytes.
data Stamp = Stamp
  { stampInput :: BS.ByteString
  , stampOutput :: BS.ByteString
  }

renderStamp :: Stamp -> BS.ByteString
renderStamp stamp =
  BSC.unlines
    [ "obelisk-cached-output-v2"
    , "input " <> stampInput stamp
    , "output " <> stampOutput stamp
    ]

readStamp :: FilePath -> IO (Maybe Stamp)
readStamp path = do
  exists <- doesFileExist path
  if exists
    then parseStamp <$> BS.readFile path
    else pure Nothing

parseStamp :: BS.ByteString -> Maybe Stamp
parseStamp content = case BSC.lines content of
  ["obelisk-cached-output-v2", inputLine, outputLine] ->
    Stamp
      <$> digestField "input " inputLine
      <*> digestField "output " outputLine
  _ -> Nothing
  where
    digestField prefix line = do
      digest <- BS.stripPrefix prefix line
      if BS.length digest == 64 && BSC.all isHexDigit digest
        then pure digest
        else Nothing

-- | Create a uniquely named temporary file in @dir@, run @action@ with its
-- path, and remove the path on exit or exception.
withTempPath :: FilePath -> String -> (FilePath -> IO a) -> IO a
withTempPath dir template =
  bracket
    ( do
        (path, handle) <- openBinaryTempFile dir template
        hClose handle
        pure path
    )
    removeIfExists

-- | Hash all input paths and bytes in order.
hashInputs :: [FilePath] -> IO BS.ByteString
hashInputs inputs = do
  ctx <- foldInputs (SHA256.update SHA256.init "obelisk-cached-output-inputs-v1\0") inputs
  pure (SHA256.finalize ctx)

foldInputs :: SHA256.Ctx -> [FilePath] -> IO SHA256.Ctx
foldInputs ctx [] = pure ctx
foldInputs ctx (path : rest) = do
  ctx' <- hashInput ctx path
  foldInputs ctx' rest
  where
    hashInput current file = do
      let pathBytes = BSC.pack (show file)
          withPath =
            SHA256.update
              (SHA256.update current "input-path\0")
              (encodeLength (BS.length pathBytes) <> pathBytes)
      withBinaryFile file ReadMode $ \handle ->
        streamFile handle (SHA256.update withPath "input-bytes\0")

hashFile :: FilePath -> IO BS.ByteString
hashFile path =
  withBinaryFile path ReadMode $ \handle -> do
    ctx <- streamFile handle SHA256.init
    pure (SHA256.finalize ctx)

-- | Stream a file into the SHA-256 context, framing the byte count at the end.
streamFile :: Handle -> SHA256.Ctx -> IO SHA256.Ctx
streamFile handle initial = go initial 0
  where
    go !ctx !count = do
      chunk <- BS.hGetSome handle 32768
      if BS.null chunk
        then pure (SHA256.update ctx (encodeLength count))
        else go (SHA256.update ctx chunk) (count + BS.length chunk)

encodeLength :: Int -> BS.ByteString
encodeLength count =
  BS.pack
    [ fromIntegral (word `shiftR` shift)
    | shift <- [56, 48, 40, 32, 24, 16, 8, 0]
    ]
  where
    word :: Word64
    word = fromIntegral count

toHex :: BS.ByteString -> BS.ByteString
toHex = BSC.pack . foldMap byteHex . BS.unpack
  where
    byteHex byte =
      [ intToDigit (fromIntegral (byte `shiftR` 4))
      , intToDigit (fromIntegral (byte .&. 0x0f))
      ]

removeIfExists :: FilePath -> IO ()
removeIfExists path = do
  exists <- doesFileExist path
  when exists $ removeFile path
