module Main (main) where

import Control.Exception (SomeException, finally, throwIO, try)
import Control.Monad (forM_, unless, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (sort)
import System.Directory
  ( createDirectory
  , doesFileExist
  , getDirectoryContents
  , getModificationTime
  , getTemporaryDirectory
  , removeDirectoryRecursive
  , removeFile
  , setModificationTime
  )
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (hClose, openTempFile)

import Obelisk.Setup.CachedOutput (cachedOutput)

data Fixture = Fixture
  { fixtureInputs :: [FilePath]
  , fixtureOutput :: FilePath
  , fixtureCount :: IORef Int
  , fixtureTemps :: IORef [FilePath]
  }

main :: IO ()
main = do
  base <- createTempDir
  ( do
      withCaseDir base "initial-and-reuse" testInitialAndReuse
      withCaseDir base "input-changes" testInputChanges
      withCaseDir base "output-changed-or-missing" testOutputChangedOrMissing
      withCaseDir base "stamp-missing-or-corrupt" testStampMissingOrCorrupt
      withCaseDir base "action-failure" testActionFailure
      withCaseDir base "initial-action-failure" testInitialActionFailure
      withCaseDir base "input-mutation-during-action" testInputMutationDuringAction
      putStrLn "CachedOutputSpec: all tests passed"
    )
    `finally` removeDirectoryRecursive base

createTempDir :: IO FilePath
createTempDir = do
  tmp <- getTemporaryDirectory
  (dir, handle) <- openTempFile tmp "obelisk-cached-output-spec"
  hClose handle
  removeFile dir
  createDirectory dir
  pure dir

withCaseDir :: FilePath -> String -> (FilePath -> IO ()) -> IO ()
withCaseDir base name runTest = do
  let dir = base </> name
  createDirectory dir
  runTest dir `finally` removeDirectoryRecursive dir

newFixture :: FilePath -> [ByteString] -> IO Fixture
newFixture dir inputContents = do
  let inputs = [dir </> "input" <> show i <> ".txt" | i <- [1 .. length inputContents]]
  forM_ (zip inputs inputContents) $ uncurry BS.writeFile
  counter <- newIORef 0
  temps <- newIORef []
  pure
    Fixture
      { fixtureInputs = inputs
      , fixtureOutput = dir </> "output.js"
      , fixtureCount = counter
      , fixtureTemps = temps
      }

successAction :: Fixture -> IO (FilePath -> IO ())
successAction fixture = pure $ \tmp -> do
  recordInvocation fixture tmp
  contents <- mapM BS.readFile (fixtureInputs fixture)
  BS.writeFile tmp (BS.intercalate (BSC.pack "|") contents)

recordInvocation :: Fixture -> FilePath -> IO ()
recordInvocation fixture tmp = do
  modifyIORef' (fixtureCount fixture) (+ 1)
  modifyIORef' (fixtureTemps fixture) (tmp :)

callCached :: Fixture -> (FilePath -> IO ()) -> IO Bool
callCached fixture =
  cachedOutput (fixtureOutput fixture) (fixtureInputs fixture)

expectedOutput :: [ByteString] -> ByteString
expectedOutput = BS.intercalate (BSC.pack "|")

sidecarPath :: FilePath -> FilePath
sidecarPath output =
  takeDirectory output </> ("." <> takeFileName output <> ".cache")

fixtureFiles :: Fixture -> [FilePath]
fixtureFiles fixture =
  fixtureInputs fixture
    <> [fixtureOutput fixture, sidecarPath (fixtureOutput fixture)]

expectRun :: String -> Bool -> IO Bool -> IO ()
expectRun label expected action = do
  ran <- action
  unless (ran == expected)
    $ throwIO
    $ userError
    $ label <> ": expected " <> show expected <> ", got " <> show ran

assertActionCount :: Fixture -> Int -> IO ()
assertActionCount fixture expected = do
  actual <- readIORef (fixtureCount fixture)
  unless (actual == expected)
    $ throwIO
    $ userError
    $ "action count mismatch: expected " <> show expected <> ", got " <> show actual

assertOutput :: Fixture -> ByteString -> IO ()
assertOutput fixture expected = do
  actual <- BS.readFile (fixtureOutput fixture)
  unless (actual == expected)
    $ throwIO
    $ userError
    $ "output mismatch: expected " <> show expected <> ", got " <> show actual

assertTempCleaned :: Fixture -> IO ()
assertTempCleaned fixture = do
  temps <- readIORef (fixtureTemps fixture)
  forM_ temps $ \tmp -> do
    exists <- doesFileExist tmp
    when exists $
      throwIO (userError ("temporary file was not cleaned up: " <> tmp))

assertDirectoryContents :: FilePath -> [FilePath] -> IO ()
assertDirectoryContents dir expected = do
  entries <- getDirectoryContents dir
  let actual = sort [entry | entry <- entries, entry /= ".", entry /= ".."]
      expectedNames = sort (map takeFileName expected)
  unless (actual == expectedNames)
    $ throwIO
    $ userError
    $ "directory contents mismatch: expected "
      <> show expectedNames
      <> ", got "
      <> show actual

assertAllowedDirectoryContents :: FilePath -> [FilePath] -> IO ()
assertAllowedDirectoryContents dir allowed = do
  entries <- getDirectoryContents dir
  let allowedNames = map takeFileName allowed
  forM_ entries $ \entry ->
    unless (entry == "." || entry == ".." || entry `elem` allowedNames) $
      throwIO (userError ("unexpected leftover file: " <> (dir </> entry)))

replacePreservingLengthAndMtime :: FilePath -> ByteString -> IO ()
replacePreservingLengthAndMtime path newContent = do
  oldContent <- BS.readFile path
  oldMtime <- getModificationTime path
  unless (BS.length oldContent == BS.length newContent) $
    throwIO (userError "test helper requires an equal-length replacement")
  BS.writeFile path newContent
  setModificationTime path oldMtime
  newMtime <- getModificationTime path
  unless (newMtime == oldMtime) $
    throwIO (userError "test setup failed to restore modification time")

tryAny :: IO a -> IO (Either SomeException a)
tryAny = try

testInitialAndReuse :: FilePath -> IO ()
testInitialAndReuse dir = do
  fixture <- newFixture dir [BSC.pack "alpha", BSC.pack "beta"]
  action <- successAction fixture
  let expected = expectedOutput [BSC.pack "alpha", BSC.pack "beta"]
  expectRun "initial call should run the action" True (callCached fixture action)
  assertActionCount fixture 1
  assertOutput fixture expected
  expectRun "unchanged call should reuse cached output" False (callCached fixture action)
  assertActionCount fixture 1
  assertOutput fixture expected
  assertTempCleaned fixture
  assertDirectoryContents dir (fixtureFiles fixture)

testInputChanges :: FilePath -> IO ()
testInputChanges dir = do
  fixture <- newFixture dir [BSC.pack "abc", BSC.pack "def"]
  action <- successAction fixture
  expectRun "initial call should run the action" True (callCached fixture action)
  assertOutput fixture (expectedOutput [BSC.pack "abc", BSC.pack "def"])
  (firstInput, secondInput) <- case fixtureInputs fixture of
    [first, second] -> pure (first, second)
    _ -> throwIO (userError "expected exactly two inputs")

  replacePreservingLengthAndMtime firstInput (BSC.pack "xyz")
  expectRun "changed first input should rerun" True (callCached fixture action)
  assertActionCount fixture 2
  assertOutput fixture (expectedOutput [BSC.pack "xyz", BSC.pack "def"])
  expectRun "unchanged inputs should reuse refreshed output" False (callCached fixture action)
  assertActionCount fixture 2

  replacePreservingLengthAndMtime secondInput (BSC.pack "ghi")
  expectRun "changed second input should rerun" True (callCached fixture action)
  assertActionCount fixture 3
  assertOutput fixture (expectedOutput [BSC.pack "xyz", BSC.pack "ghi"])
  expectRun "unchanged inputs should reuse refreshed output" False (callCached fixture action)
  assertActionCount fixture 3

  BS.writeFile secondInput (BSC.pack "longer-value")
  expectRun "resized input should rerun" True (callCached fixture action)
  assertActionCount fixture 4
  assertOutput fixture (expectedOutput [BSC.pack "xyz", BSC.pack "longer-value"])
  expectRun "unchanged inputs should reuse refreshed output" False (callCached fixture action)
  assertActionCount fixture 4
  assertTempCleaned fixture
  assertDirectoryContents dir (fixtureFiles fixture)

testOutputChangedOrMissing :: FilePath -> IO ()
testOutputChangedOrMissing dir = do
  fixture <- newFixture dir [BSC.pack "abc", BSC.pack "def"]
  action <- successAction fixture
  let expected = expectedOutput [BSC.pack "abc", BSC.pack "def"]
  expectRun "initial call should run the action" True (callCached fixture action)
  assertOutput fixture expected

  replacePreservingLengthAndMtime (fixtureOutput fixture) (BSC.pack "tamper!")
  expectRun "changed output should rerun" True (callCached fixture action)
  assertActionCount fixture 2
  assertOutput fixture expected

  removeFile (fixtureOutput fixture)
  expectRun "missing output should rerun" True (callCached fixture action)
  assertActionCount fixture 3
  assertOutput fixture expected
  expectRun "repaired output should be reused" False (callCached fixture action)
  assertActionCount fixture 3
  assertTempCleaned fixture
  assertDirectoryContents dir (fixtureFiles fixture)

testStampMissingOrCorrupt :: FilePath -> IO ()
testStampMissingOrCorrupt dir = do
  fixture <- newFixture dir [BSC.pack "abc", BSC.pack "def"]
  action <- successAction fixture
  let expected = expectedOutput [BSC.pack "abc", BSC.pack "def"]
  expectRun "initial call should run the action" True (callCached fixture action)
  assertOutput fixture expected

  removeFile (sidecarPath (fixtureOutput fixture))
  expectRun "missing stamp should rerun" True (callCached fixture action)
  assertActionCount fixture 2
  assertOutput fixture expected

  BS.writeFile (sidecarPath (fixtureOutput fixture)) (BSC.pack "corrupt-stamp")
  expectRun "corrupt stamp should rerun" True (callCached fixture action)
  assertActionCount fixture 3
  assertOutput fixture expected
  expectRun "repaired stamp should be reused" False (callCached fixture action)
  assertActionCount fixture 3
  assertTempCleaned fixture
  assertDirectoryContents dir (fixtureFiles fixture)

testActionFailure :: FilePath -> IO ()
testActionFailure dir = do
  fixture <- newFixture dir [BSC.pack "abc", BSC.pack "def"]
  action <- successAction fixture
  let oldOutput = expectedOutput [BSC.pack "abc", BSC.pack "def"]
  expectRun "initial call should run the action" True (callCached fixture action)
  assertOutput fixture oldOutput

  case fixtureInputs fixture of
    firstInput : _ -> BS.writeFile firstInput (BSC.pack "xyz")
    [] -> throwIO (userError "expected at least one input")
  let failing tmp = do
        recordInvocation fixture tmp
        BS.writeFile tmp (BSC.pack "partial-new-output")
        throwIO (userError "deliberate action failure")
  result <- tryAny (callCached fixture failing)
  case result of
    Left _ -> pure ()
    Right _ -> throwIO (userError "action failure should propagate")
  assertActionCount fixture 2
  assertOutput fixture oldOutput
  assertTempCleaned fixture
  assertAllowedDirectoryContents dir (fixtureFiles fixture)

  recovery <- successAction fixture
  expectRun "next attempt after failure should run" True (callCached fixture recovery)
  assertActionCount fixture 3
  assertOutput fixture (expectedOutput [BSC.pack "xyz", BSC.pack "def"])
  expectRun "cache should work after recovery" False (callCached fixture recovery)
  assertActionCount fixture 3
  assertTempCleaned fixture
  assertDirectoryContents dir (fixtureFiles fixture)

testInputMutationDuringAction :: FilePath -> IO ()
testInputMutationDuringAction dir = do
  fixture <- newFixture dir [BSC.pack "abc", BSC.pack "def"]
  let mutateAction tmp =
        case fixtureInputs fixture of
          firstInput : _ -> do
            recordInvocation fixture tmp
            contents <- mapM BS.readFile (fixtureInputs fixture)
            BS.writeFile firstInput (BSC.pack "xyz")
            BS.writeFile tmp (BS.intercalate (BSC.pack "|") contents)
          [] -> throwIO (userError "expected at least one input")
  result <- tryAny (callCached fixture mutateAction)
  case result of
    Left _ -> pure ()
    Right _ -> throwIO (userError "input mutation during action should fail")
  assertActionCount fixture 1
  outputExists <- doesFileExist (fixtureOutput fixture)
  when outputExists $
    throwIO (userError "input mutation failure published an output file")
  stampExists <- doesFileExist (sidecarPath (fixtureOutput fixture))
  when stampExists $
    throwIO (userError "input mutation failure published a stamp file")
  assertTempCleaned fixture
  assertAllowedDirectoryContents dir (fixtureInputs fixture)

  stableAction <- successAction fixture
  expectRun "stable retry after input mutation should run" True (callCached fixture stableAction)
  assertActionCount fixture 2
  assertOutput fixture (expectedOutput [BSC.pack "xyz", BSC.pack "def"])
  expectRun "stable retry should cache output" False (callCached fixture stableAction)
  assertActionCount fixture 2
  assertTempCleaned fixture
  assertDirectoryContents dir (fixtureFiles fixture)

testInitialActionFailure :: FilePath -> IO ()
testInitialActionFailure dir = do
  fixture <- newFixture dir [BSC.pack "abc", BSC.pack "def"]
  let failing tmp = do
        recordInvocation fixture tmp
        BS.writeFile tmp (BSC.pack "partial-output")
        throwIO (userError "deliberate initial action failure")
  result <- tryAny (callCached fixture failing)
  case result of
    Left _ -> pure ()
    Right _ -> throwIO (userError "action failure should propagate")
  assertActionCount fixture 1
  outputExists <- doesFileExist (fixtureOutput fixture)
  when outputExists $
    throwIO (userError "failed action published an output file")
  assertTempCleaned fixture
  assertAllowedDirectoryContents
    dir
    (fixtureInputs fixture <> [sidecarPath (fixtureOutput fixture)])

  recovery <- successAction fixture
  expectRun "attempt after initial failure should run" True (callCached fixture recovery)
  assertActionCount fixture 2
  assertOutput fixture (expectedOutput [BSC.pack "abc", BSC.pack "def"])
  expectRun "cache should work after recovery" False (callCached fixture recovery)
  assertActionCount fixture 2
  assertTempCleaned fixture
  assertDirectoryContents dir (fixtureFiles fixture)
