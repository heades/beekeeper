-- | Specs for @bk --setup init@.
module BK.InitSpec (spec) where

import Control.Monad    (forM_, unless, when)
import Data.Text        qualified as DT
import System.Directory (doesFileExist, doesPathExist)
import System.FilePath  ((</>))
import Test.Hspec

import BK.Shell        (Shell (..), branchConstraintsText)
import BK.Test.Harness

spec :: TestShell -> Spec
spec ts = describe "init" $ do
  let fish = tsShell ts == Fish

  around (withHome ts) $ do
    it "uninitialized bk refuses to run" $ \e -> do
      r <- run e "bk list"
      r `shouldExit` 1
      r `errHas` "bk uninitialized, run `bk --setup init`."
      doesPathExist (envHome e </> ".bk") `shouldReturn` False

    it "creates bookmarks file and completions" $ \e -> do
      r <- initBk e
      r `shouldExit` 0
      r `outHas` ("Installed " <> shellLabel e <> " completions to "
                  <> DT.pack (completionFile e))
      r `outHas` "Restart your shell to enable completions."
      countIn (csvFile e) "type,label,target,created-date,last-used" `shouldReturn` 1
      doesFileExist (completionFile e) `shouldReturn` True

    it "sets up rc file" $ \e -> do
      r <- initBk e
      r `outHas` "Add a profile [default]: "
      case rcFile e of
        -- Fish autoloads completions, so there's no rc file to ask about.
        Nothing -> do
          r `outLacks` "[Y/n]"
          forM_ [".bashrc", ".zshrc"] $ \f ->
            doesPathExist (envHome e </> f) `shouldReturn` False
          -- Fish writes a stub config.fish on its first interactive start;
          -- bk must not add anything to it.
          let cfg = envHome e </> ".config/fish/config.fish"
          doesFileExist cfg >>= flip when (countIn cfg "# bk" `shouldReturn` 0)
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

    -- Fish has no rc file, so there's no prompt to decline.
    unless fish . it "declined leaves rc file alone" $ \e -> forM_ (rcFile e) $ \rc -> do
      let rcT = DT.pack rc
      -- The default profile is taken; then "maybe" re-prompts and "n"
      -- declines.
      r <- runIn e "\nmaybe\nn\n" "bk --setup init"
      r `shouldExit` 0
      DT.count "[Y/n]" (out r) `shouldBe` 2
      r `outHas` ("Left " <> rcT <> " unchanged. To enable completions")
      -- The lines to add by hand are printed instead.
      r `outHas` "# bk completions start"
      doesPathExist rc `shouldReturn` False
      doesFileExist (csvFile e) `shouldReturn` True
      doesFileExist (completionFile e) `shouldReturn` True

    it "custom profile" $ \e -> do
      -- An invalid name re-prompts; "work" is accepted.
      r <- runIn e (if fish then "bad name\nwork\n" else "bad name\nwork\ny\n") "bk --setup init"
      r `shouldExit` 0
      r `outHas` branchConstraintsText
      DT.count "Add a profile [default]" (out r) `shouldBe` 2

    it "unsupported shell fails" $ \e -> do
      r <- run e "SHELL=/bin/sh bk --setup init"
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

    it "rerun is idempotent" $ \e -> do
      _ <- bookmark e "keepme" "/tmp"
      r <- runIn e "\n" "bk --setup init"
      r `shouldExit` 0
      r `outLacks` "[Y/n]"
      forM_ (rcFile e) $ \rc -> do
        let rcT = DT.pack rc
        r `outHas` ("Completion setup already present in " <> rcT)
        countIn rc "# bk completions start" `shouldReturn` 1
      -- Existing bookmarks survive a re-init.
      run e "bk keepme" >>= (`outIs` "/tmp")
