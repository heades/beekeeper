-- | Specs for @bk init@.
module BK.InitSpec (spec) where

import Control.Monad    (forM_, unless)
import Data.Text        qualified as DT
import System.Directory (doesFileExist, doesPathExist)
import System.FilePath  ((</>))
import Test.Hspec

import BK.Shell        (Shell (..))
import BK.Test.Harness

spec :: TestShell -> Spec
spec ts = describe "init" $ do
  let fish = tsShell ts == Fish

  around (withHome ts) $ do
    it "uninitialized bk refuses to run" $ \e -> do
      r <- run e "bk list"
      r `shouldExit` 1
      r `errHas` "bk uninitialized, run `bk init`."
      doesPathExist (envHome e </> ".bk") `shouldReturn` False

    it "creates bookmarks file and completions" $ \e -> do
      r <- initBk e
      r `shouldExit` 0
      r `outHas` ("Installed " <> shellLabel e <> " completions to "
                  <> DT.pack (completionFile e))
      r `outHas` "Restart your shell to enable completions."
      countIn (csvFile e) "type,label,target,created-data,last-used" `shouldReturn` 1
      doesFileExist (completionFile e) `shouldReturn` True

    it "sets up rc file" $ \e -> do
      r <- initBk e
      r `outHas` "Profile name [default]: "
      case rcFile e of
        -- Fish autoloads completions, so there's no rc file to ask about.
        Nothing -> do
          r `outLacks` "[Y/n]"
          forM_ [".config/fish/config.fish", ".bashrc", ".zshrc"] $ \f ->
            doesPathExist (envHome e </> f) `shouldReturn` False
          r `outHas` "set -Ux BK_PROFILE default"
        Just rc -> do
          let rcT = DT.pack rc
          r `outHas` ("Add completion setup to " <> rcT <> "? [Y/n]")
          r `outHas` ("Added completion setup to " <> rcT)
          countIn rc "# bk completions start" `shouldReturn` 1
          countIn rc "# bk completions end" `shouldReturn` 1
          if shellOf e == Bash
          then countIn rc "source \"$HOME/.bk/completions/bk.bash\"" `shouldReturn` 1
          else do countIn rc "fpath=(\"$HOME/.bk/completions\" $fpath)" `shouldReturn` 1
                  countIn rc "compdef _bk bk" `shouldReturn` 1
          r `outHas` ("Add BK_PROFILE export to " <> rcT <> "? [Y/n]")
          r `outHas` ("Added BK_PROFILE export to " <> rcT)
          countIn rc "# bk profile start" `shouldReturn` 1
          countIn rc "# bk profile end" `shouldReturn` 1
          countIn rc "export BK_PROFILE=\"default\"" `shouldReturn` 1

    -- Fish has no rc file, so there's no prompt to decline.
    unless fish . it "declined leaves rc file alone" $ \e -> forM_ (rcFile e) $ \rc -> do
      let rcT = DT.pack rc
      -- "maybe" re-prompts and "n" declines; then the default profile is
      -- taken and its export declined too.
      r <- runIn e "maybe\nn\n\nn\n" "bk init"
      r `shouldExit` 0
      DT.count "[Y/n]" (out r) `shouldBe` 3
      r `outHas` ("Left " <> rcT <> " unchanged. To enable completions")
      r `outHas` ("Left " <> rcT <> " unchanged. To set your bk profile")
      -- The lines to add by hand are printed instead.
      r `outHas` "# bk completions start"
      r `outHas` "# bk profile start"
      r `outHas` "export BK_PROFILE=\"default\""
      doesPathExist rc `shouldReturn` False
      doesFileExist (csvFile e) `shouldReturn` True
      doesFileExist (completionFile e) `shouldReturn` True

    it "custom profile" $ \e -> do
      -- An invalid name re-prompts; "work" is accepted.
      r <- runIn e (if fish then "bad name\nwork\n" else "y\nbad name\nwork\ny\n") "bk init"
      r `shouldExit` 0
      r `outHas` "Profile names may only contain letters, digits, '-' and '_'."
      DT.count "Profile name [default]" (out r) `shouldBe` 2
      case rcFile e of
        Nothing -> r `outHas` "set -Ux BK_PROFILE work"
        Just rc -> do
          countIn rc "export BK_PROFILE=\"work\"" `shouldReturn` 1
          runI e "echo \"$BK_PROFILE\"" >>= (`outIs` "work")

    it "profile already in env" $ \e -> do
      r <- runIn e "y\n" "BK_PROFILE=home bk init"
      r `shouldExit` 0
      -- Taken from the environment: no prompt, nothing exported.
      r `outLacks` "Profile name"
      r `outLacks` "BK_PROFILE"
      forM_ (rcFile e) $ \rc -> countIn rc "# bk profile start" `shouldReturn` 0

    it "unsupported shell fails" $ \e -> do
      r <- run e "SHELL=/bin/sh bk init"
      r `shouldExit` 1
      r `errHas` "unable to determine your shell from $SHELL"
      r `errHas` "Supported shells: bash, zsh, and fish."

  around (withInitHome ts) $ do
    it "completions load in shell" $ \e -> do
      case shellOf e of
        Bash -> runI e "complete -p bk" >>= (`outHas` "-F _bk")
        Zsh  -> runI e "print -r -- \"${_comps[bk]}\"" >>= (`outIs` "_bk")
        Fish -> pure ()  -- fish autoloads the file on first use
      r <- complete e ["bk", "bookm"]
      r `outHasLine` (== "bookmark")
      r `outHasLine` (== "bookmarks")

    -- Fish has no rc file for init to export the variable from.
    unless fish . it "profile exported in shell" $ \e ->
      runI e "echo \"$BK_PROFILE\"" >>= (`outIs` "default")

    it "rerun is idempotent" $ \e -> do
      _ <- bookmark e "keepme" "/tmp"
      r <- runIn e "y\n" "bk init"
      r `shouldExit` 0
      r `outLacks` "[Y/n]"
      forM_ (rcFile e) $ \rc -> do
        let rcT = DT.pack rc
        r `outHas` ("Completion setup already present in " <> rcT)
        countIn rc "# bk completions start" `shouldReturn` 1
        -- BK_PROFILE isn't in the cleared environment, so the profile is
        -- read back from the rc file rather than asked for again.
        r `outLacks` "Profile name"
        r `outHas` ("BK_PROFILE export already present in " <> rcT)
        countIn rc "# bk profile start" `shouldReturn` 1
      -- Existing bookmarks survive a re-init.
      run e "bk keepme" >>= (`outIs` "/tmp")
