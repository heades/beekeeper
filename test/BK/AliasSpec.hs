{-|
Specs for aliases. @bk@ runs an alias as @$SHELL -i -c '\<target\> "$\@"' bk
ARGS...@ (fish: @\$argv@), so these check that targets run in the user's own
shell, see its rc file and environment, and get their arguments intact.
-}
module BK.AliasSpec (spec) where

import Data.Text        qualified as DT
import System.Directory (createDirectoryIfMissing)
import System.FilePath  (takeDirectory)
import Test.Hspec

import BK.Shell        (Shell (..))
import BK.Test.Harness

spec :: TestShell -> Spec
spec ts = describe "alias" . around (withInitHome ts) $ do
  it "add and run" $ \e -> do
    r <- alias e "hello" "echo hello world"
    r `shouldExit` 0
    r `outIs` "created alias \"hello\""
    r' <- run e "bk hello"
    r' `shouldExit` 0
    r' `outIs` "hello world"

  it "run subcommand" $ \e -> do
    _ <- alias e "hello" "echo hello world"
    r <- run e "bk run hello"
    r `shouldExit` 0
    r `outIs` "hello world"

  it "passes arguments" $ \e -> do
    _ <- alias e "say" "echo said:"
    r <- run e "bk say one two"
    r `shouldExit` 0
    r `outIs` "said: one two"

  it "preserves argument quoting" $ \e -> do
    _ <- alias e "say" "echo said:"
    -- Repeated spaces survive and the glob isn't expanded.
    r <- run e "bk say 'two  spaces' '*'"
    r `shouldExit` 0
    r `outIs` "said: two  spaces *"

  it "with pipeline target" $ \e -> do
    _ <- alias e "upper" "echo abc | tr a-z A-Z"
    run e "bk upper" >>= (`outIs` "ABC")

  it "reads stdin" $ \e -> do
    _ <- alias e "shout" "tr a-z A-Z"
    run e "echo quiet | bk shout" >>= (`outIs` "QUIET")

  it "exit code propagates" $ \e -> do
    _ <- alias e "fail-three" "sh -c \"exit 3\""
    run e "bk fail-three" >>= (`shouldExit` 3)

  it "inherits environment" $ \e -> do
    _ <- alias e "showvar" "echo \"$BK_TEST_VAR\""
    run e "BK_TEST_VAR=from-env bk showvar" >>= (`outIs` "from-env")

  it "runs in users shell" $ \e -> do
    let var = case shellOf e of
          Bash -> "$BASH_VERSION"
          Zsh  -> "$ZSH_VERSION"
          Fish -> "$FISH_VERSION"
        echo = "echo \"" <> var <> "\""
    expected <- out <$> run e echo
    expected `shouldNotBe` ""
    _ <- alias e "shell-version" echo
    run e "bk shell-version" >>= (`outIs` expected)

  it "sees rc file functions" $ \e -> do
    let startup = startupFile e
    createDirectoryIfMissing True (takeDirectory startup)
    appendFile startup $ case shellOf e of
      Fish -> "\nfunction bk_rc_greet; echo \"hi from rc\"; end\n"
      _    -> "\nbk_rc_greet() { echo \"hi from rc\"; }\n"
    _ <- alias e "rc-greet" "bk_rc_greet"
    run e "bk rc-greet" >>= (`outIs` "hi from rc")

  it "is saved to csv" $ \e -> do
    _ <- alias e "hello" "echo hello world"
    _ <- alias e "upper" "echo abc | tr a-z A-Z"
    csvRows e "alias" "hello" `shouldReturn` 1
    -- Targets are stored verbatim (no path handling).
    countIn (csvFile e) "alias,upper,echo abc | tr a-z A-Z," `shouldReturn` 1

  it "find" $ \e -> do
    _ <- alias e "hello" "echo hello world"
    r <- run e "bk find hello"
    r `shouldExit` 0
    r `outIs` "alias hello=\"echo hello world\""

  it "listing" $ \e -> do
    _ <- alias e "hello" "echo hello world"
    _ <- alias e "say" "echo said:"
    -- A bookmark, which `bk aliases` filters out.
    _ <- bookmark e "scratch" "/tmp"
    r <- run e "bk aliases"
    r `shouldExit` 0
    r `outHasLine` isListing "alias" "hello" "echo hello world"
    r `outHasLine` isListing "alias" "say" "echo said:"
    r `outAllLines` DT.isPrefixOf "alias "

  it "rename" $ \e -> do
    _ <- alias e "say" "echo said:"
    r <- run e "bk rename say speak"
    r `shouldExit` 0
    r `outIs` "renamed \"say\" to \"speak\""
    run e "bk speak renamed" >>= (`outIs` "said: renamed")
    r' <- run e "bk say"
    r' `outIs` ""
    r' `errHas` "bookmark not found \"say\""

  it "remove" $ \e -> do
    _ <- alias e "hello" "echo hello world"
    r <- run e "bk remove hello"
    r `shouldExit` 0
    r `outIs` "removed bookmark \"hello\""
    r' <- run e "bk hello"
    r' `outIs` ""
    r' `errHas` "bookmark not found \"hello\""
    csvRows e "alias" "hello" `shouldReturn` 0
