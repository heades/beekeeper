{-|
Module      : Shell
Description : Library for interacting with the users shell.
Copyright   : (c) Harley Eades, 2026
Maintainer  : harley@harleyeades.com

-}
module BK.Shell (Shell(..)
                ,userShell
                ,runVoidCmdInShell
                ,runCmdInShell
                ,detectShell
                ,readEnvVar
                ,envOr
                ,rcFilePath
                ,isGitInstalled
                ,initGitRepo
                ,commitGitRepo
                ,addGitRepo
                ,pushGitRepo
                ,cloneGitRepo
                ,branchGitRepo
                ,currentBranchGitRepo
                ,switchGitRepo
                ,doesBranchExistGitRepo
                ,isBranchGitRepo
                ,isGitRepo
                ,ignoreGitRepo
                ,trackedGitRepo
                ,isBranchNameValid
                ,seqCmd
                ,chainCmd
                ,branchConstraintsText) where

import Data.Text          (Text)
import Data.Text          qualified as DT
import GHC.IO.Exception   (ExitCode (..))
import System.Process     (delegate_ctlc
                          ,CreateProcess (..)
                          ,proc
                          ,createProcess
                          ,waitForProcess, readCreateProcessWithExitCode)
import System.FilePath    (takeFileName, (</>))
import System.Environment (lookupEnv
                          ,getEnvironment)
import System.Info (os)
import Data.Functor.Identity (Identity(..))
import qualified BK.Lib as Lib
import Data.Functor ((<&>))

-- | * Shells

-- | Shells that @bk@ can install completions for.
data Shell = Bash
           | Zsh
           | Fish
  deriving (Eq, Show)

-- | Determines the user's shell from the @SHELL@ environment variable.
detectShell :: IO (Maybe Shell)
detectShell = parseShell . maybe "" takeFileName <$> lookupEnv "SHELL"
  where
    parseShell :: String -> Maybe Shell
    parseShell "bash" = Just Bash
    parseShell "zsh"  = Just Zsh
    parseShell "fish" = Just Fish
    parseShell _      = Nothing

-- | Runs a command in the users shell.
runVoidCmdInShell
    :: Text         -- ^ Command
    -> [Text]       -- ^ Command's arguments
    -> IO ExitCode
runVoidCmdInShell cmd inArgs
    = do sh     <- userShell
         curEnv <- getEnvironment
         -- The target is run as shell source; the extra
         -- arguments are passed as positional parameters so
         -- that their quoting is preserved.
         --
         -- POSIX-style shells: @"$@"@, with @$0@ set to "bk".
         -- fish: @$argv@, which holds every argument after the
         -- script (there is no @$0@ slot, and fish rejects
         -- @$@@). Fish doesn't word-split or glob variable
         -- values, so @$argv@ needs no quoting.
         let isFish = takeFileName sh == "fish"
             (argRef, zeroArg)
                 | isFish    = (" $argv",  [])
                 | otherwise = (" \"$@\"", ["bk"])
             script = DT.unpack cmd <> argRef
             -- macOS Terminal's session save/restore would print
             -- to stdout and share the parent tab's history file.
             childEnv = ("SHELL_SESSIONS_DISABLE","1")
                         : filter ((/= "SHELL_SESSIONS_DISABLE") . fst) curEnv
             args = (["-i", "-c", script]
               <> zeroArg
               <> map DT.unpack inArgs)
             cp = (proc sh args)
                        {delegate_ctlc = True
                        ,env           = Just childEnv }
         (_,_,_,ph) <- createProcess cp
         waitForProcess ph

-- | The output of a command executed in the users shell.
data CMDOutput
  = Return Text
  -- ^ Execution successful with the contents of @stdout@.
  | Failure Text
  -- ^ Execution unsuccessful with the contents of @stderr@.

-- | Runs a command in the users shell.
runCmdInShell
    :: Text         -- ^ Command
    -> [Text]       -- ^ Command's arguments
    -> IO CMDOutput
runCmdInShell cmd inArgs
    = do sh     <- userShell
         curEnv <- getEnvironment
         -- The target is run as shell source; the extra
         -- arguments are passed as positional parameters so
         -- that their quoting is preserved.
         --
         -- POSIX-style shells: @"$@"@, with @$0@ set to "bk".
         -- fish: @$argv@, which holds every argument after the
         -- script (there is no @$0@ slot, and fish rejects
         -- @$@@). Fish doesn't word-split or glob variable
         -- values, so @$argv@ needs no quoting.
         let isFish = takeFileName sh == "fish"
             (argRef, zeroArg)
                 | isFish    = (" $argv",  [])
                 | otherwise = (" \"$@\"", ["bk"])
             script = DT.unpack cmd <> argRef
             -- macOS Terminal's session save/restore would print
             -- to stdout and share the parent tab's history file.
             childEnv = ("SHELL_SESSIONS_DISABLE","1")
                         : filter ((/= "SHELL_SESSIONS_DISABLE") . fst) curEnv
             args = (["-i", "-c", script]
               <> zeroArg
               <> map DT.unpack inArgs)
             cp = (proc sh args)
                        {delegate_ctlc = True
                        ,env           = Just childEnv }
         (exitCode, out, err) <- readCreateProcessWithExitCode cp ""
         pure $ case exitCode of
           ExitSuccess   -> Return  (DT.strip . DT.pack $ out)
           ExitFailure _ -> Failure (DT.strip . DT.pack $ err)

-- | Chain commands that don't return any output and call 'exitFailureWithMsg'
-- on 'ExitFailure', but continues on 'ExitSuccess'.
seqCmd
  :: IO ExitCode -- ^ Command to run
  -> Text        -- ^ Error message on failure
  -> IO ()       -- ^ Continuation on success
  -> IO ()
seqCmd cmd errMsg cont
  = cmd
  >>= \case
      ExitSuccess -> cont
      ExitFailure _ -> Lib.exitFailureWithMsg errMsg

-- | Chain commands feeding the output of the first into the second, but fail
-- out right with @Left errMsg@ as soon as an error occurs.
chainCmd
  :: IO (Either Text a)        -- ^ Command to run
  -> (a -> IO b)               -- ^ Continuation on success
  -> IO (Either Text b)
chainCmd cmd cont
  = cmd
  >>= \case
      Right a -> cont a <&> Right
      Left errMsg -> pure $ Left errMsg

-- | The user's shell, taken from @$SHELL@, falling back to @/bin/sh@.
userShell :: IO FilePath
userShell = do
    mShell <- lookupEnv "SHELL"
    pure $ case mShell of
        Just sh | not (null sh) -> sh
        _                       -> "/bin/sh"

-- | Read an environment variable from the users shell environment.
readEnvVar :: Text -> IO (Maybe Text)
readEnvVar envVar = envOr envVar Nothing

-- | Looks up an environment variable, falling back to a default when it is
-- unset or empty.
envOr :: Applicative f => Text -> f Text -> IO (f Text)
envOr (DT.unpack->var) def = do
  valM <- lookupEnv var <&> fmap DT.pack
  pure $ case valM of
    Just val | not (DT.null val) -> pure val
    _                            -> def

-- | The rc file to update, if the shell needs one.
-- On macOS, Terminal starts bash as a login shell, which reads
-- @~/.bash_profile@ instead of @~/.bashrc@.
rcFilePath :: FilePath -> Shell -> IO (Maybe FilePath)
rcFilePath homedir Bash
  | os == "darwin" = pure . Just $ homedir </> ".bash_profile"
  | otherwise      = pure . Just $ homedir </> ".bashrc"
rcFilePath homedir Zsh = do
  Identity zdotdir <- (envOr "ZDOTDIR" $ pure . DT.pack $ homedir)
                  <&> fmap DT.unpack
  pure . Just $ zdotdir </> ".zshrc"
rcFilePath _ Fish = pure Nothing

--------------------------------------------------------------------------------
-- Git Repos

-- | Determine if Git is installed in the users shell.
isGitInstalled :: IO Bool
isGitInstalled
    = do ec <- runVoidCmdInShell "which git >/dev/null 2>&1" []
         pure $ case ec of
                    ExitSuccess -> True
                    _ -> False

-- | Create a shell command whose stdout + stderr is piped to @\/dev\/null@.
mkVoidCmd :: Text -> Text
mkVoidCmd cmd
  = "("<>cmd<>") >/dev/null 2>&1"

-- | Create a shell command for changing into the given directory, running the
-- command in the given directory, and piping stdout and stderr to
-- @\/dev\/null@.
mkScopedVoidCmd :: FilePath -> Text -> Text
mkScopedVoidCmd (DT.pack->repoPath) cmd
  = mkVoidCmd $ "cd "<>repoPath<>" && "<>cmd

-- | Create a shell command for changing into the given directory and running
-- the command in the given directory.
mkScopedCmd :: FilePath -> Text -> Text
mkScopedCmd (DT.pack->repoPath) cmd
  = "cd "<>repoPath<>" && "<>cmd

-- | Initialize a Git repository at the given directory. If the given directory
-- doesn't exist then Git will create it on initialize.
initGitRepo :: FilePath -> IO ExitCode
initGitRepo
  (DT.pack->repoPath) = flip runVoidCmdInShell []
            $ "git init "<>repoPath<>" >/dev/null 2>&1"

-- | Stage the changes of the given files in the given repo.
addGitRepo
  :: FilePath    -- ^ Path to repo
  -> [FilePath]  -- ^ List of files to stage
  -> IO ExitCode
addGitRepo repoPath unstagedFiles
  = do let unstagedFilesT = foldr (\x r -> DT.pack x <> " " <> r)
                                  ""
                                  unstagedFiles
       flip runVoidCmdInShell []
        . mkScopedVoidCmd repoPath
        $ "git add "<>unstagedFilesT

-- | Commit **staged** changes at the given Git repo. No changes are applied if
-- there are no staged changes.
commitGitRepo
  :: FilePath -- ^ Path to repo
  -> Text     -- ^ Commit message
  -> IO ExitCode
commitGitRepo repoPath message
  = flip runVoidCmdInShell []
      $ mkScopedVoidCmd repoPath $ "git commit -m \""<>message<>"\""

-- | Push to remote @origin@ in the given repository.
pushGitRepo
  :: FilePath    -- ^ Path to repo.
  -> IO ExitCode
pushGitRepo repoPath
  = flip runVoidCmdInShell []
      $ mkScopedVoidCmd repoPath $ "git push"

-- | Clone a Git repository into the given directory.
cloneGitRepo :: FilePath -> Text -> IO ExitCode
cloneGitRepo (DT.pack->repoPath) remoteUrl
  = flip runVoidCmdInShell []
      $ "git clone -- "<>remoteUrl<>" "<>repoPath<>" >/dev/null 2>&1"

-- | Create a branch in the given repo. Returns @ExitCode 1@ if git fails or the
-- given name is an invalid branch name based on 'isBranchNameValid'.
branchGitRepo
  :: FilePath -- ^ Path to the repo
  -> Text     -- ^ Branch name
  -> IO ExitCode
branchGitRepo repoPath name
  | isBranchNameValid name
    = flip runVoidCmdInShell []
        $ mkScopedVoidCmd repoPath
        $ "git branch "<>name
  | otherwise = pure $ ExitFailure 1

-- | Switch to a branch in the given repo.
switchGitRepo
  :: FilePath -- ^ Path to the repo
  -> Text     -- ^ Branch name
  -> IO ExitCode
switchGitRepo repoPath name
  = flip runVoidCmdInShell []
      $ mkScopedVoidCmd repoPath
      $ "git switch "<>name

-- | Get the current checked out branch in the given repo.
currentBranchGitRepo
  :: FilePath          -- ^ Path to the repo
  -> IO CMDOutput
currentBranchGitRepo repoPath
  = flip runCmdInShell []
      $ mkScopedCmd repoPath "git branch --show-current"

-- | Does the given branch exist in the repo.
doesBranchExistGitRepo
  :: FilePath          -- ^ Path to the repo
  -> Text
  -> IO Bool
doesBranchExistGitRepo repoPath name
  = do let cmd = mkScopedCmd repoPath
               $ "git --no-pager branch --list "<>name
       o <- flip runCmdInShell [] cmd
       pure $ case o of
        Return t -> t == ("* "<>name)
        Failure _ -> False

-- | Is the current checked out branch the given name.
isBranchGitRepo
  :: FilePath -- ^ Path to the repo
  -> Text     -- ^ Name of the branch
  -> IO Bool
isBranchGitRepo repoPath name
  = do o <- currentBranchGitRepo repoPath
       pure $ case o of
        Return t -> t == name
        Failure _ -> False

-- | Is the given directory a git repo?
isGitRepo
  :: FilePath
  -> IO Bool
isGitRepo repoPath
  = do let cmd = "cd "<>(DT.pack repoPath)<>" && git"
       let args = ["rev-parse"
                  ,"--is-inside-work-tree"]
       o <- runCmdInShell cmd args
       pure $ case o of
        Return _ -> True
        Failure _ -> False

-- | Ignore the patterns in the input list in the given git repo.
ignoreGitRepo
  :: FilePath -- ^ Path to the repo
  -> [Text]   -- ^ Patterns to ignore
  -> IO ExitCode
ignoreGitRepo repoPath ignores
  = do let contents = foldr (\i r -> i<>"\n"<>r) "" ignores
       let cmd = mkScopedVoidCmd repoPath
               $ "echo '"<>contents<>"' > .gitignore"
       runVoidCmdInShell cmd []

-- | Determine if a list of files are tracked by the given git repo. Each file
-- must be either relative to the repo or an absolute path ending inside it.
-- Returns @Right@ with one 'Bool' per file, in the same order: 'True' (tracked)
-- or 'False' (untracked, missing, or outside the repo). Files outside the repo,
-- including the repo root itself, are reported 'False' without running Git.
-- Stops at the first file where Git fails (non-zero exit code) and returns
-- @Left@ with the contents of @stderr@.
trackedGitRepo
  :: FilePath   -- ^ Path to the repo
  -> [FilePath] -- ^ List of files to check
  -> IO (Either Text [Bool])
trackedGitRepo repoPath checks
  = foldl (\acc f -> acc >>= isTracked f) (pure $ Right []) checks
  where
    isTracked _ (Left err)
      = pure . Left $ err
    isTracked file (Right acc)
      = do inRepo <- Lib.relativeWithin repoPath file
           case inRepo of
             Nothing  -> pure . Right $ acc ++ [False]
             Just rel ->
               do let cmd = mkScopedCmd repoPath "git ls-files --"
                  o <- runCmdInShell cmd [DT.pack rel]
                  pure $ case o of
                    Return out  -> Right $ acc ++ [not (DT.null out)]
                    Failure err -> Left err

branchConstraintsText :: Text
branchConstraintsText
   = "A valid  name:\n"
  <> "\t* is not empty, and is not 'main', 'HEAD', or '@';\n"
  <> "\t* contains no '/', no ASCII control characters, no space, "
      <>"and none of ['~', '^','\t',':','?','*','[','\',';']\n"
  <> "\t* does not contain '..' or '{';\n"
  <> "\t* does not begin with '-' or '.';\n"
  <> "\t* does not end with '.' or '.lock'"

-- | 'True' when the given name is a valid branch name for @bk@, but 'False'
-- otherwise. Follows Git's branch naming rules (see
-- @git check-ref-format -- --branch@), with two @bk@-specific restrictions:
-- the name must be a single level (no @/@), and it cannot be @main@.
isBranchNameValid
  :: Text
  -> Bool
isBranchNameValid name
  =  not (DT.null name)
  && name `notElem` ["@", "HEAD", "main"]
  && not (any (`DT.isPrefixOf` name) ["-", "."])
  && not (any (`DT.isSuffixOf` name) [".", ".lock"])
  && not (any (`DT.isInfixOf` name) ["..", "@{"])
  && DT.all validChar name
  where
    validChar c = c > ' '
               && c /= '\DEL'
               && c `notElem` ("/~^:?*[\\" :: String)
