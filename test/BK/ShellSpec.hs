-- | Unit specs for "BK.Shell".
module BK.ShellSpec (spec) where

import Control.Exception  (bracket)
import Data.Text          (Text)
import Data.Text qualified as DT
import System.Directory   (createDirectoryLink, removePathForcibly)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath    ((</>))
import System.IO.Temp     (withSystemTempDirectory)
import System.Process     (callProcess)
import Test.Hspec

import BK.Shell (isBranchNameValid, trackedGitRepo)

spec :: Spec
spec = do
  branchNameSpec
  trackedSpec

branchNameSpec :: Spec
branchNameSpec = describe "isBranchNameValid" $ do
  let valid   = ["dev", "profile-work", "v1.0", "foo_bar", "foo@bar"
                ,"ünïcode", "a.lockx", "mainline", "Main"]
      invalid = ["", "main", "@", "HEAD", "-foo", ".foo", "foo.", "foo.lock"
                ,"foo..bar", "foo@{1}", "foo/bar", "/foo", "foo/", "foo bar"
                ,"foo\tbar", "foo~1", "foo^", "foo:bar", "foo?", "foo*", "foo["
                ,"foo\\bar", "foo\DEL"]
  mapM_ (\n -> it ("accepts " <> show n) $ isBranchNameValid n `shouldBe` True) valid
  mapM_ (\n -> it ("rejects " <> show n) $ isBranchNameValid n `shouldBe` False) invalid

trackedSpec :: Spec
trackedSpec = around_ withPlainShell . describe "trackedGitRepo" . around withRepo $ do
  it "reports a staged file as tracked" $ \repo -> do
    stage repo "a.txt"
    trackedGitRepo repo ["a.txt"] `shouldReturn` Right [True]

  it "reports an unstaged file as untracked" $ \repo -> do
    writeFile (repo </> "b.txt") ""
    trackedGitRepo repo ["b.txt"] `shouldReturn` Right [False]

  it "reports a missing file as untracked" $ \repo ->
    trackedGitRepo repo ["nope.txt"] `shouldReturn` Right [False]

  it "keeps the order of the files" $ \repo -> do
    stage repo "a.txt"
    trackedGitRepo repo ["a.txt", "nope.txt"] `shouldReturn` Right [True, False]

  it "returns no results for no files" $ \repo ->
    trackedGitRepo repo [] `shouldReturn` Right []

  it "fails outside a git repo" $ \repo -> do
    removePathForcibly (repo </> ".git")
    trackedGitRepo repo ["a.txt"] >>= (`shouldSatisfy` isGitError)

  it "fails when the repo doesn't exist" $ \repo ->
    trackedGitRepo (repo </> "missing") ["a.txt"] >>= (`shouldSatisfy` isGitError)

  it "reports an absolute path in the repo" $ \repo -> do
    stage repo "a.txt"
    trackedGitRepo repo [repo </> "a.txt"] `shouldReturn` Right [True]

  it "reports an absolute path outside the repo as untracked" $ \repo ->
    trackedGitRepo repo ["/outside.txt"] `shouldReturn` Right [False]

  it "reports a relative path escaping the repo as untracked" $ \repo ->
    trackedGitRepo repo ["../outside.txt"] `shouldReturn` Right [False]

  it "reports the repo root as untracked" $ \repo -> do
    stage repo "a.txt"
    trackedGitRepo repo ["."] `shouldReturn` Right [False]

  it "keeps checking past out-of-scope files" $ \repo -> do
    stage repo "a.txt"
    trackedGitRepo repo ["/outside.txt", "a.txt", "../x"]
      `shouldReturn` Right [False, True, False]

  it "resolves a symlinked repo path" $ \repo -> do
    stage repo "a.txt"
    withSystemTempDirectory "bk-link" $ \dir -> do
      let link = dir </> "repo"
      createDirectoryLink repo link
      trackedGitRepo link [repo </> "a.txt"] `shouldReturn` Right [True]

-- | A failure carrying Git's @stderr@.
isGitError :: Either Text [Bool] -> Bool
isGitError = either (not . DT.null) (const False)

-- | A fresh, empty git repo.
withRepo :: ActionWith FilePath -> IO ()
withRepo act = withSystemTempDirectory "bk-repo" $ \repo -> do
  callProcess "git" ["-C", repo, "init", "-q"]
  act repo

-- | Writes the file and stages it.
stage :: FilePath -> FilePath -> IO ()
stage repo file = do
  writeFile (repo </> file) ""
  callProcess "git" ["-C", repo, "add", "--", file]

-- | Runs with @SHELL=/bin/sh@, so the user's own rc files can't add output.
withPlainShell :: IO () -> IO ()
withPlainShell act = bracket (lookupEnv "SHELL") (maybe (unsetEnv "SHELL") (setEnv "SHELL"))
                             (const $ setEnv "SHELL" "/bin/sh" >> act)
