-- | Specs for bookmarks.
module BK.BookmarkSpec (spec) where

import Data.Text        qualified as DT
import System.Directory (createDirectoryIfMissing)
import System.FilePath  ((</>))
import Test.Hspec

import BK.Test.Harness

spec :: TestShell -> Spec
spec ts = describe "bookmark" . around (withInitHome ts) $ do
  it "add and run" $ \e -> do
    createDirectoryIfMissing True (envHome e </> "projects/math")
    r <- run e "bk bookmark math=\"$HOME/projects/math\""
    r `shouldExit` 0
    r `outIs` "created bookmark \"math\""
    r' <- run e "bk math"
    r' `shouldExit` 0
    r' `outIs` home e "projects/math"

  it "run subcommand" $ \e -> do
    addMath e
    r <- run e "bk run math"
    r `shouldExit` 0
    r `outIs` home e "projects/math"

  it "cd into target with spaces" $ \e -> do
    createDirectoryIfMissing True (envHome e </> "my docs")
    bookmark e "docs" (home e "my docs") >>= (`shouldExit` 0)
    r <- run e "cd \"$(bk docs)\" && pwd"
    r `shouldExit` 0
    r `outIs` home e "my docs"

  it "tilde is expanded" $ \e -> do
    bookmark e "proj-root" "~/projects" >>= (`shouldExit` 0)
    run e "bk proj-root" >>= (`outIs` home e "projects")

  it "path is normalised" $ \e -> do
    bookmark e "logs" "/var/./log//" >>= (`shouldExit` 0)
    run e "bk logs" >>= (`outIs` "/var/log")

  it "is saved to csv" $ \e -> do
    addMath e
    csvRows e "bookmark" "math" `shouldReturn` 1
    countIn (csvFile e) ("bookmark,math," <> home e "projects/math" <> ",") `shouldReturn` 1

  it "find" $ \e -> do
    addMath e
    r <- run e "bk find math"
    r `shouldExit` 0
    r `outIs` ("bookmark math=\"" <> home e "projects/math" <> "\"")
    r' <- run e "bk find nowhere"
    r' `outIs` ""
    r' `errHas` "bookmark not found \"nowhere\""

  it "readd overwrites target" $ \e -> do
    _ <- bookmark e "scratch" "/tmp"
    bookmark e "scratch" "/var/tmp" >>= (`shouldExit` 0)
    run e "bk scratch" >>= (`outIs` "/var/tmp")
    csvRows e "bookmark" "scratch" `shouldReturn` 1

  it "rename" $ \e -> do
    _ <- bookmark e "scratch" "/var/tmp"
    r <- run e "bk rename scratch tmpdir"
    r `shouldExit` 0
    r `outIs` "renamed \"scratch\" to \"tmpdir\""
    run e "bk tmpdir" >>= (`outIs` "/var/tmp")
    notFound e "scratch"
    csvRows e "bookmark" "scratch" `shouldReturn` 0

  it "rename missing label fails" $ \e -> do
    r <- run e "bk rename nosuch other"
    r `outIs` ""
    r `errHas` "error: bookmark \"nosuch\" couldn't be found."
    csvRows e "bookmark" "other" `shouldReturn` 0

  it "remove" $ \e -> do
    _ <- bookmark e "tmpdir" "/var/tmp"
    r <- run e "bk remove tmpdir"
    r `shouldExit` 0
    r `outIs` "removed bookmark \"tmpdir\""
    notFound e "tmpdir"
    csvRows e "bookmark" "tmpdir" `shouldReturn` 0

  it "invalid label rejected" $ \e -> do
    r <- bookmark e "9lives" "/tmp"
    r `shouldExit` 1
    r `errHas` "bookmark labels must start with a letter"
    csvRows e "bookmark" "9lives" `shouldReturn` 0

  it "empty target rejected" $ \e -> do
    run e "bk bookmark blank=" >>= (`errHas` "empty target for label \"blank\"")
    csvRows e "bookmark" "blank" `shouldReturn` 0

  it "listings" $ \e -> do
    addMath e
    _ <- bookmark e "logs" "/var/log"
    -- An alias, which `bk bookmarks` filters out.
    _ <- alias e "listed-alias" "true"
    let math     = isListing "bookmark" "math" (home e "projects/math")
        anAlias  = isListing "alias" "listed-alias" "true"
    r <- run e "bk bookmarks"
    r `shouldExit` 0
    r `outHasLine` math
    r `outHasLine` isListing "bookmark" "logs" "/var/log"
    r `outAllLines` DT.isPrefixOf "bookmark "
    -- `bk list`, and `bk` alone (what was added in the last 10 days).
    mapM_ (\c -> do r' <- run e c
                    r' `shouldExit` 0
                    r' `outHasLine` math
                    r' `outHasLine` anAlias)
          ["bk list", "bk"]

  it "label completion" $ \e -> do
    addMath e
    _ <- bookmark e "proj-root" "~/projects"
    complete e ["bk", "ma"] >>= (`outHasLine` (== "math"))
    complete e ["bk", "run", "proj"] >>= (`outHasLine` (== "proj-root"))

-- | Bookmarks @~/projects/math@ as @math@.
addMath :: Env -> IO ()
addMath e = do
  createDirectoryIfMissing True (envHome e </> "projects/math")
  bookmark e "math" (home e "projects/math") >>= (`shouldExit` 0)

-- | Running the label prints nothing and reports it missing.
notFound :: Env -> DT.Text -> Expectation
notFound e label = do
  r <- run e ("bk " <> label)
  r `outIs` ""
  r `errHas` ("bookmark not found \"" <> label <> "\"")
