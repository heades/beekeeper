module Main (main) where

import Test.Hspec

import BK.AliasSpec    qualified as Alias
import BK.BookmarkSpec qualified as Bookmark
import BK.InitSpec     qualified as Init
import BK.ShellSpec    qualified as Shell
import BK.Test.Harness (forShells)

main :: IO ()
main = hspec $ do
  Shell.spec
  forShells $ \sh -> Init.spec sh >> Bookmark.spec sh >> Alias.spec sh
