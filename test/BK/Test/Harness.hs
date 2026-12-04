{-|
Module      : BK.Test.Harness
Description : Running @bk@ inside real shells for the integration specs.

Each spec runs against a fresh @$HOME@, in a cleared environment, through the
shell under test (bash, zsh or fish).
-}
module BK.Test.Harness
  ( -- * Shells and environments
    TestShell (..)
  , Env (..)
  , shellOf
  , forShells
  , withHome
  , withInitHome
    -- * Running commands
  , Result (..)
  , run
  , runI
  , runIn
  , initBk
  , bookmark
  , alias
  , complete
    -- * Where @bk@ puts things
  , rcFile
  , startupFile
  , completionFile
  , csvFile
  , shellLabel
  , home
    -- * Expectations
  , shouldExit
  , outIs
  , outHas
  , outLacks
  , errHas
  , outHasLine
  , outAllLines
  , isListing
  , countIn
  , csvRows
  ) where

import Control.Monad      (forM_, unless)
import Data.Char          (toLower)
import Data.List          (intercalate)
import Data.Maybe         (fromMaybe, maybeToList)
import Data.Text          (Text)
import Data.Text          qualified as DT
import Data.Text.IO       qualified as DT
import System.Directory   (canonicalizePath, doesFileExist, findExecutable)
import System.Environment (lookupEnv)
import System.Exit        (ExitCode (..))
import System.FilePath    (takeDirectory, (</>))
import System.Info        (os)
import System.IO.Temp     (withSystemTempDirectory)
import System.Process     (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.Hspec

import BK.Shell (Shell (..))

-- * Shells and environments

-- | A shell found on the @PATH@, and the @PATH@ given to commands run in it.
data TestShell = TestShell
  { tsShell :: Shell
  , tsBin   :: FilePath
  , tsPath  :: String
  }

-- | A spec's environment: the shell under test and its own @$HOME@.
data Env = Env
  { envShell :: TestShell
  , envHome  :: FilePath
  }

shellOf :: Env -> Shell
shellOf = tsShell . envShell

-- | Runs the spec once per shell; a shell that isn't installed is pending.
forShells :: (TestShell -> Spec) -> Spec
forShells spec = do
  path <- runIO searchPath
  forM_ [Bash, Zsh, Fish] $ \sh -> do
    let name = map toLower (show sh)
    describe name $ runIO (findExecutable name) >>= \case
      Just bin -> spec (TestShell sh bin path)
      Nothing  -> it "is installed" $ pendingWith (name <> " not found on PATH")

-- | The directories of @bk@ (put on the @PATH@ by @cabal test@) and @git@,
-- followed by the system directories.
searchPath :: IO String
searchPath = do
  bk  <- findExecutable "bk"
     >>= maybe (fail "bk not found on PATH; run the suite with `cabal test`") pure
  git <- findExecutable "git"
  pure . intercalate ":" $ map takeDirectory (bk : maybeToList git)
                        <> ["/usr/local/bin", "/usr/bin", "/bin"]

-- | Gives the spec a fresh, empty @$HOME@.
withHome :: TestShell -> ActionWith Env -> IO ()
withHome ts act = withSystemTempDirectory "bk-home" $ \d ->
  canonicalizePath d >>= act . Env ts

-- | 'withHome', after a @bk --setup init@ that accepts every prompt.
withInitHome :: TestShell -> ActionWith Env -> IO ()
withInitHome ts act = withHome ts $ \e -> do
  initBk e >>= (`shouldExit` 0)
  act e

-- * Running commands

-- | A finished command.
data Result = Result
  { cmd  :: Text
  , out  :: Text     -- ^ @stdout@, without trailing newlines.
  , err  :: Text     -- ^ @stderr@, without trailing newlines.
  , code :: ExitCode
  }

-- | Runs a command, written in the shell's own syntax, from @$HOME@.
run :: Env -> Text -> IO Result
run = runWith False ""

-- | Like 'run', but in an interactive shell, which loads the rc file. On
-- macOS bash is also a login shell, as in a new Terminal tab.
runI :: Env -> Text -> IO Result
runI = runWith True ""

-- | Like 'run', with the given @stdin@.
runIn :: Env -> Text -> Text -> IO Result
runIn e input = runWith False input e

runWith :: Bool -> Text -> Env -> Text -> IO Result
runWith interactive input e c = do
  user <- fromMaybe "bk" <$> lookupEnv "USER"
  let TestShell sh bin path = envShell e
      flags | not interactive              = []
            | sh == Bash && os == "darwin" = ["-l", "-i"]
            | otherwise                    = ["-i"]
      vars = [ ("HOME", envHome e), ("SHELL", bin), ("PATH", path)
             , ("LANG", "C.UTF-8"), ("TERM", "dumb"), ("USER", user) ]
          <> [ ("GIT_" <> who <> "_" <> k, v)
             | who <- ["AUTHOR", "COMMITTER"]
             , (k, v) <- [("NAME", "bk test"), ("EMAIL", "bk@test.invalid")] ]
      p = (proc bin (flags <> ["-c", DT.unpack c]))
            { cwd = Just (envHome e), env = Just vars }
  (ec, o, er) <- readCreateProcessWithExitCode p (DT.unpack input)
  pure $ Result c (chomp o) (chomp er) ec
  where
    chomp = DT.dropWhileEnd (== '\n') . DT.pack

-- | @bk --setup init@, accepting every prompt: the rc file blocks (not for
-- fish, which has none) and the default profile.
initBk :: Env -> IO Result
initBk e = runIn e answers "bk --setup init"
  where
    answers | shellOf e == Fish = "\n"
            | otherwise         = "y\n\ny\n"

-- | @bk bookmark label='target'@.
bookmark :: Env -> Text -> Text -> IO Result
bookmark = add "bookmark"

-- | @bk alias label='target'@.
alias :: Env -> Text -> Text -> IO Result
alias = add "alias"

add :: Text -> Env -> Text -> Text -> IO Result
add kind e label target = run e $ "bk " <> kind <> " " <> label <> "='" <> target <> "'"

-- | Asks the shell to complete the command line; 'out' holds the candidates,
-- one per line. Zsh can't complete outside a terminal, so for zsh this
-- queries the protocol its @_bk@ uses.
complete :: Env -> [Text] -> IO Result
complete e ws = case shellOf e of
  Bash -> runI e $ "COMP_WORDS=(" <> DT.unwords ws <> "); COMP_CWORD=" <> cword
               <> "; _bk; printf '%s\\n' \"${COMPREPLY[@]}\""
  Fish -> dropDescs <$> run e ("complete -C '" <> DT.unwords ws <> "'")
  Zsh  -> run e $ "bk --bash-completion-index " <> cword
               <> foldMap (" --bash-completion-word " <>) ws
  where
    cword = DT.pack . show $ length ws - 1
    dropDescs r = r { out = DT.unlines . map (DT.takeWhile (/= '\t')) . DT.lines $ out r }

-- * Where @bk@ puts things

-- | The rc file @bk --setup init@ updates; fish has none.
rcFile :: Env -> Maybe FilePath
rcFile e = (envHome e </>) <$> case shellOf e of
  Bash | os == "darwin" -> Just ".bash_profile"
       | otherwise      -> Just ".bashrc"
  Zsh                   -> Just ".zshrc"
  Fish                  -> Nothing

-- | The file a (non-login) interactive shell reads, as when @bk@ runs an alias.
startupFile :: Env -> FilePath
startupFile e = envHome e </> case shellOf e of
  Bash -> ".bashrc"
  Zsh  -> ".zshrc"
  Fish -> ".config/fish/config.fish"

-- | Where @bk --setup init@ writes the completion script.
completionFile :: Env -> FilePath
completionFile e = envHome e </> case shellOf e of
  Bash -> ".bk/completions/bk.bash"
  Zsh  -> ".bk/completions/_bk"
  Fish -> ".config/fish/completions/bk.fish"

csvFile :: Env -> FilePath
csvFile e = envHome e </> ".bk" </> "bookmarks.csv"

-- | The shell's name in @bk@'s messages.
shellLabel :: Env -> Text
shellLabel = DT.pack . show . shellOf

-- | A path under @$HOME@, as 'Text'.
home :: Env -> FilePath -> Text
home e p = DT.pack (envHome e </> p)

-- * Expectations
--
-- A failure shows the whole 'Result'.

shouldExit :: Result -> Int -> Expectation
shouldExit r n = check r ("exit code " <> show n) (code r == ec)
  where ec = if n == 0 then ExitSuccess else ExitFailure n

-- | @stdout@ is exactly the text.
outIs :: Result -> Text -> Expectation
outIs r t = check r ("stdout to be " <> show t) (out r == t)

outHas, outLacks, errHas :: Result -> Text -> Expectation
outHas   r t = check r ("stdout to contain " <> show t)     (t `DT.isInfixOf` out r)
outLacks r t = check r ("stdout not to contain " <> show t) (not $ t `DT.isInfixOf` out r)
errHas   r t = check r ("stderr to contain " <> show t)     (t `DT.isInfixOf` err r)

-- | Some line of @stdout@ satisfies the predicate.
outHasLine :: Result -> (Text -> Bool) -> Expectation
outHasLine r p = check r "a matching stdout line" (any p . DT.lines $ out r)

-- | Every non-empty line of @stdout@ satisfies the predicate.
outAllLines :: Result -> (Text -> Bool) -> Expectation
outAllLines r p = check r "every stdout line to match"
                        (all p . filter (not . DT.null) . DT.lines $ out r)

-- | A listing line: @kind  label  = "target"@, with any padding.
isListing :: Text -> Text -> Text -> Text -> Bool
isListing kind label target line =
  DT.words lhs == [kind, label] && rhs == "= \"" <> target <> "\""
  where (lhs, rhs) = DT.breakOn "= \"" line

check :: Result -> String -> Bool -> Expectation
check r what ok = unless ok . expectationFailure $ unlines
  [ "expected " <> what
  , "  command: " <> DT.unpack (cmd r)
  , "  exit:    " <> show (code r)
  , "  stdout:  " <> DT.unpack (out r)
  , "  stderr:  " <> DT.unpack (err r) ]

-- | The number of lines in the file containing the text (0 if it's missing).
countIn :: FilePath -> Text -> IO Int
countIn f t = doesFileExist f >>= \case
  False -> pure 0
  True  -> length . filter (t `DT.isInfixOf`) . DT.lines <$> DT.readFile f

-- | The number of CSV rows for the given type and label.
csvRows :: Env -> Text -> Text -> IO Int
csvRows e kind label = doesFileExist (csvFile e) >>= \case
  False -> pure 0
  True  -> length . filter ((kind <> "," <> label <> ",") `DT.isPrefixOf`) . DT.lines
       <$> DT.readFile (csvFile e)
