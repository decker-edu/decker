import AgentGuideTests
import Data.ByteString.Char8 qualified as B
import DiagnosticsTests
import GHC.IO.Encoding
import MetaTests
import NotesTests
import SealTests
import SyncTests
import SelectTests
import ShortLinkTests
import System.Directory (withCurrentDirectory)
import System.FilePath.Posix
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import Text.Decker.Internal.Helper as H
import Text.Decker.Internal.URI
import Text.Decker.Server.Video
import WatchTests

main = do
  setLocaleEncoding utf8
  deckTemplate <- B.readFile "resource/decker/template/deck.html"
  --
  hspec $ do
    shortLinkTests
    sealTests
    syncTests
    metaTests
    watchTests
    selectTests
    notesTests
    diagnosticsTests
    agentGuideTests
    describe "makeRelativeTo" $
      it "calculates the path of file relative to dir. Includes '..'" $ do
        makeRelativeTo "" "img.png" `shouldBe` "img.png"
        makeRelativeTo "/one/two" "/one/two/img.png" `shouldBe` "img.png"
        makeRelativeTo "/one/two/three" "/one/two/four/img.png"
          `shouldBe` joinPath ["..", "four", "img.png"]
        makeRelativeTo "/some/where/else" "/one/two/four/img.png"
          `shouldBe` joinPath ["..", "..", "..", "one", "two", "four", "img.png"]
        makeRelativeTo
          "/Users/henrik/tmp/decker-demo/public"
          "/Users/henrik/tmp/decker-demo/public/cache/b48cadafb942dc1426316772321dd0c7.png"
          `shouldBe` joinPath ["cache", "b48cadafb942dc1426316772321dd0c7.png"]
    --
    describe "removeCommonPrefix" $
      it "removes the common prefix from two pathes." $ do
        H.removeCommonPrefix ("", "") `shouldBe` ("", "")
        H.removeCommonPrefix ("fasel/bla", "fasel/bla/lall")
          `shouldBe` ("", "lall")
        H.removeCommonPrefix ("lurgel/hopp", "fasel/bla/lall")
          `shouldBe` (joinPath ["lurgel", "hopp"], joinPath ["fasel", "bla", "lall"])
        H.removeCommonPrefix ("/lurgel/hopp", "fasel/bla/lall")
          `shouldBe` (joinPath ["/lurgel", "hopp"], joinPath ["fasel", "bla", "lall"])
        H.removeCommonPrefix ("/lurgel/hopp", "/fasel/bla/lall")
          `shouldBe` (joinPath ["lurgel", "hopp"], joinPath ["fasel", "bla", "lall"])
    describe "makeProjectPath" $
      it "creates an absolute path" $ do
        makeProjectPath "base" "/this"
          `shouldBe` "this"
        makeProjectPath "base" "this"
          `shouldBe` "base/this"
    describe "getSequenceNumber" $ do
      it "Extracts the sequence number from a numbered file name" $ do
        getSequenceNumber "img-0.png" `shouldBe` Just 0
        getSequenceNumber "img-recording-0.png" `shouldBe` Just 0
        getSequenceNumber "img-recording-0815.png" `shouldBe` Just 815
        getSequenceNumber "img.png" `shouldBe` Nothing
    describe "setSequenceNumber" $ do
      it "Sets the sequence number on a file name" $ do
        setSequenceNumber 3 "img.png" `shouldBe` "img-3.png"
        setSequenceNumber 4 "img-1.png" `shouldBe` "img-4.png"
    describe "getHighestSequenceNumber" $ do
      it "Extracts the highest sequence number from a list of file names" $ do
        getHighestSequenceNumber ["img-0.png", "img-3.png", "img-17.png"] `shouldBe` 17
        getHighestSequenceNumber ["img-0.png", "img-3.png", "img.png"] `shouldBe` 3
    describe "sortFragments" $ do
      it "Sorts fragments numerically, the unnumbered one first" $ do
        sortFragments ["a-recording-10.webm", "a-recording-2.webm", "a-recording.webm", "a-recording-1.webm"]
          `shouldBe` ["a-recording.webm", "a-recording-1.webm", "a-recording-2.webm", "a-recording-10.webm"]
    describe "existingVideos" $ do
      it "Lists only the fragments of this recording, in recording order" $
        withSystemTempDirectory "decker-video" $ \dir -> do
          mapM_
            (\f -> writeFile (dir </> f) "")
            [ "foo-recording-0.webm",
              "foo-recording-2.webm",
              "foo-recording-10.webm",
              "foo-recording-old.webm",
              "foo-recording-1.mp4",
              "foo-bar-recording.webm",
              "foo-bar-recording-1.webm"
            ]
          existingVideos (dir </> "foo-recording.webm")
            `shouldReturn` map (dir </>) ["foo-recording-0.webm", "foo-recording-2.webm", "foo-recording-10.webm"]
      it "Returns nothing for a missing directory" $
        existingVideos "does/not/exist/foo-recording.webm" `shouldReturn` []
    describe "replaceVideoUpload" $ do
      it "Keeps the upload when replacing a recording in the current directory" $
        withSystemTempDirectory "decker-video" $ \dir -> withCurrentDirectory dir $ do
          writeFile "foo-recording.webm" "old"
          writeFile "upload.webm" "new"
          replaceVideoUpload "upload.webm" "foo-recording.webm"
          readFile "foo-recording.webm" `shouldReturn` "new"
      it "Replaces all fragments with the upload" $
        withSystemTempDirectory "decker-video" $ \dir -> do
          let webm = dir </> "foo-recording.webm"
          mapM_ (\f -> writeFile (dir </> f) "old") ["foo-recording-0.webm", "foo-recording-1.webm"]
          writeFile (dir </> "upload.webm") "new"
          replaceVideoUpload (dir </> "upload.webm") webm
          existingVideos webm `shouldReturn` [webm]
          readFile webm `shouldReturn` "new"
    describe "appendVideoUpload" $ do
      let fragments dir = map (dir </>) ["foo-recording-0.webm", "foo-recording-1.webm", "foo-recording-2.webm"]
      it "Numbers the first and the appended recording" $
        withSystemTempDirectory "decker-video" $ \dir -> do
          let webm = dir </> "foo-recording.webm"
          writeFile webm "first"
          writeFile (dir </> "upload.webm") "second"
          appendVideoUpload (dir </> "upload.webm") webm
          existingVideos webm `shouldReturn` take 2 (fragments dir)
          mapM readFile (take 2 (fragments dir)) `shouldReturn` ["first", "second"]
      it "Appends after the highest fragment number" $
        withSystemTempDirectory "decker-video" $ \dir -> do
          let webm = dir </> "foo-recording.webm"
          writeFile (dir </> "foo-recording-0.webm") "first"
          writeFile (dir </> "foo-recording-1.webm") "second"
          writeFile (dir </> "upload.webm") "third"
          appendVideoUpload (dir </> "upload.webm") webm
          existingVideos webm `shouldReturn` fragments dir
          mapM readFile (fragments dir) `shouldReturn` ["first", "second", "third"]
