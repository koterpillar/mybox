module Mybox.Driver.IOSpec where

import Data.Set qualified as Set
import Data.Text qualified as Text
import Effectful.Concurrent (threadDelay)

import Mybox.Driver.Class
import Mybox.Driver.IO
import Mybox.Driver.Ops
import Mybox.Driver.Test
import Mybox.Prelude
import Mybox.Spec.Utils
import Mybox.SpecBase
import Mybox.Version

shouldFail :: IOE :> es => Eff es ExitCode -> Eff es ()
shouldFail action = action >>= (`shouldSatisfy` (\case ExitSuccess -> False; ExitFailure _ -> True))

spec :: Spec
spec = do
  describe "running processes" $ do
    describe "successful" $ do
      it "returns ExitSuccess for true command" $ do
        result <- drvRunOk $ "true" :| []
        result `shouldBe` ExitSuccess
      it "captures output from echo command" $ do
        result <- drvRunOutput $ "echo" :| ["hello", "world"]
        result `shouldBe` "hello world"
      it "handles empty output correctly" $ do
        result <- drvRunOutput $ "printf" :| [""]
        result `shouldBe` ""
      it "trims whitespace from output" $ do
        result <- drvRunOutput $ "echo" :| ["  trimmed  "]
        result `shouldBe` "trimmed"
      it "preserves whitespace and binary bytes in binary output" $ do
        result <- drvRunOutputBinary $ "printf" :| [" \t\n\\000\\377 \r\n"]
        result `shouldBe` " \t\n\NUL\255 \r\n"
      it "trims text output but preserves binary output when returning exit codes" $ do
        let command = shellRaw "printf '  output  \\n'; exit 7"
        drvRunOutputExit command >>= (`shouldBe` RunResult (ExitFailure 7) "output")
        drvRunOutputExitBinary command >>= (`shouldBe` RunResult (ExitFailure 7) "  output  \n")
    describe "failing" $ do
      it "returns ExitFailure for false command" $ do
        shouldFail $ drvRunOk $ "false" :| []
      it "reports an error" $
        drvRun ("false" :| []) `shouldThrow` errorCallContains ["false failed with exit code 1"]
      it "includes error in failure message" $
        shouldThrow
          (drvRun $ shellRaw "echo fail; echo err >&2; false")
          (errorCallContains ["/bin/sh -c 'echo fail; echo err >&2; false' failed with exit code 1; stderr: err"])
    describe "secrets" $ do
      it "masks the token in the error message" $
        drvRun ("env" :| ["GITHUB_TOKEN=supersecret123", "false"])
          `shouldThrow` errorCallContains ["GITHUB_TOKEN=***"]
      it "masks every token in a rendered command" $
        maskSecrets (shellJoin $ "env" :| ["GITHUB_TOKEN=supersecret123", "env", "GITHUB_TOKEN=anothersecret", "false"])
          `shouldBe` "env 'GITHUB_TOKEN=***' env 'GITHUB_TOKEN=***' false"
      it "masks the token in an authorization header" $
        maskSecrets (shellJoin $ "curl" :| ["-H", "Authorization: token supersecret123"])
          `shouldBe` "curl -H 'Authorization: token ***'"
    describe "nonexistent command" $ do
      let nonExistentCommand = "nonexistent-command-xyz" :| []
      -- default test driver wraps commands in 'env' and/or 'docker' which exist
      it "returns ExitFailure" $ do
        shouldFail $ localDriver $ drvRunOk nonExistentCommand
        shouldFail $ fmap (.exit) $ localDriver $ drvRunOutputExit nonExistentCommand
      it "reports error details" $ do
        localDriver (drvRun nonExistentCommand)
          `shouldThrow` errorCallContains
            [ "Process nonexistent-command-xyz failed with exit code 127"
            , "No such file or directory"
            ]
  it "writes and reads files" $ do
    let testFile = pRoot </> "tmp" </> "test.txt"
    drvWriteFile testFile "Hello World"
    drvReadFile testFile >>= (`shouldBe` "Hello World")
  describe "drvModifyBinaryFile" $
    it "updates exact bytes" $
      drvTempFile $ \path -> do
        drvWriteBinaryFile path " \NUL\255\n"
        drvModifyBinaryFile path ((<> "\NUL") . fromMaybe "")
        drvReadBinaryFile path >>= (`shouldBe` " \NUL\255\n\NUL")
  describe "drvFind" $
    it "finds files" $
      drvTempDir $ \dir -> do
        let touch p = let p' = dir <//> p in drvMkdir p'.dirname >> drvWriteFile p' ""
        let go = fmap (Set.map $ pRelativeTo_ dir) . drvFind dir
        touch "one"
        touch $ pSegment "subdir" </> "one"
        touch "two"
        touch "three"
        go (findOptions{names = Just ["one"]}) >>= (`shouldBe` Set.fromList ["one", "subdir" </> "one"])
        go (findOptions{names = Just ["one", "two"]}) >>= (`shouldBe` Set.fromList ["one", "subdir" </> "one", "two"])
        go findOptions >>= (`shouldBe` Set.fromList ["one", "subdir", "subdir" </> "one", "two", "three"])
        go (findOptions{onlyFiles = True}) >>= (`shouldBe` Set.fromList ["one", "subdir" </> "one", "two", "three"])
        go (findOptions{names = Just ["four"]}) >>= (`shouldBe` Set.empty)
  let isCurlPath p = length p.segments >= 2 && listToMaybe (reverse p.segments) == Just "curl"
  describe "drvExecutablePath" $ do
    it "returns Just path for existing executable" $ do
      drvExecutablePath "curl" >>= (`shouldSatisfy` any isCurlPath)
    it "returns Nothing for non-existing executable" $ do
      drvExecutablePath "nonexistent-command-xyz" >>= (`shouldBe` Nothing)
  describe "drvExecutableExists" $ do
    it "returns True for existing executable" $ do
      drvExecutableExists "curl" >>= (`shouldBe` True)
    it "returns False for non-existing executable" $ do
      drvExecutableExists "nonexistent-command-xyz" >>= (`shouldBe` False)
  describe "drvFindExecutable" $ do
    it "returns executable path" $ do
      drvFindExecutable ["curl"] >>= (`shouldSatisfy` isCurlPath)
      drvFindExecutable ["nonexistent-command", "curl"] >>= (`shouldSatisfy` isCurlPath)
    it "errors when no executable found" $
      drvFindExecutable ["nonexistent-command"]
        `shouldThrow` errorCall "Neither of nonexistent-command found in PATH."
  describe "drvGithubToken" $ do
    let shouldHaveToken = do
          token <- drvGithubToken
          token
            `shouldSatisfy` ( \case
                                Just t -> Text.isPrefixOf "gh" t
                                Nothing -> False
                            )
    it "returns token with an environment variable set" shouldHaveToken
    describe "with no environment variable" $ do
      let unsetEnvToken = modifyDriver $ env [("GITHUB_TOKEN", "")]
      it "returns 'gh auth' result" $ unsetEnvToken $ do
        home <- drvHome
        let fakeGh = home </> ".local" </> "bin" </> "gh"
        drvWriteFile fakeGh "#!/bin/sh\necho gho_fake_token"
        drvMakeExecutable fakeGh
        shouldHaveToken
      it "returns Nothing when 'gh' fails" $ unsetEnvToken $ do
        home <- drvHome
        let fakeGh = home </> ".local" </> "bin" </> "gh"
        drvWriteFile fakeGh "#!/bin/sh\nexit 1"
        drvMakeExecutable fakeGh
        drvGithubToken >>= (`shouldBe` Nothing)
      it "returns Nothing when 'gh' is missing" $ unsetEnvToken $ do
        drvGithubToken >>= (`shouldBe` Nothing)
  describe "drvRedirectLocation" $
    it "reads a single URL property" $ do
      let url = "https://example.com/file"
          target = "https://example.com/redirected"
          respond args = target <$ guard (args == curl ["--head", "-o", "/dev/null", "--write-out", "%{url_effective}"] url)
      runPureEff (pureDriver respond $ drvRedirectLocation url) `shouldBe` target
  describe "drvUrlVersion" $ do
    let url = "https://example.com/file"
        lastModified = "Wed, 21 Oct 2015 07:28:00 GMT"
        modifiedAt = Just $ read "2015-10-21 07:28:00 UTC"
        urlVersion etag modified = runPureEff $ pureDriver respond $ drvUrlVersion url
         where
          respond args =
            (etag <> "\n" <> modified)
              <$ guard (args == curl ["--head", "-o", "/dev/null", "--write-out", "%header{etag}\n%header{last-modified}"] url)
    it "uses ETag and records Last-Modified from the same response" $
      urlVersion "etag-1" lastModified `shouldBe` Just (Version "etag-1" modifiedAt)
    it "falls back to Last-Modified" $
      urlVersion "" lastModified `shouldBe` Just (Version lastModified modifiedAt)
    it "leaves the datetime unset if Last-Modified cannot be parsed" $
      urlVersion "etag-1" "unknown" `shouldBe` Just (mkVersion "etag-1")
    it "returns Nothing when neither validator is present" $
      urlVersion "" "" `shouldBe` Nothing
  describe "drvRepoBranchVersion" $ do
    let repo = "https://example.com/repo.git"
        branch = "main"
        branchVersion output = runPureEff $ pureDriver (respond output) $ drvRepoBranchVersion repo (Just branch)
        respond output args = output <$ guard (args == "git" :| ["ls-remote", repo, branch])
    it "returns the commit hash as the branch version" $
      branchVersion "016c0dec016c0dec016c0dec016c0dec016c0dec\trefs/heads/main"
        `shouldBe` Just (mkVersion "016c0dec016c0dec016c0dec016c0dec016c0dec")
    it "returns Nothing when a successful lookup finds no matching ref" $
      branchVersion "" `shouldBe` Nothing
  describe "drvHttpGet" $ do
    let page = "http://deb.debian.org/"
    let page404 = "http://deb.debian.org/nonexistent"
    let expectedPage contents = Text.isPrefixOf "<!DOCTYPE" contents && Text.isSuffixOf "</HTML>\n" contents
    it "fetches content from a URL" $ do
      result <- drvHttpGet page
      result `shouldSatisfy` expectedPage
    it "errors on non-200 status"
      $ shouldThrow
        (drvHttpGet page404)
      $ errorCallContains ["HTTP URL http://deb.debian.org/nonexistent returned 404: <!DOCTYPE"]
    it "returns status and contents" $ do
      (status, result) <- drvHttpGetStatus page
      status `shouldBe` 200
      result `shouldSatisfy` expectedPage
  describe "drvAtomic" $ do
    it "orders effects atomically" $ do
      counter <- newMVar (0 :: Int)
      concurrently_ 1000 $ drvAtomic "test" $ do
        -- unsafe without outer lock
        val <- readMVar counter
        threadDelay 10
        modifyMVarPure counter $ const $ succ val
      takeMVar counter >>= (`shouldBe` 1000)
