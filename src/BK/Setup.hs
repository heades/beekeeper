module BK.Setup
    (initBK
    ,initializeWorkDir) where

-- | * External Imports

import Data.Text                          (Text)
import System.IO                          (hFlush
                                          ,hIsEOF
                                          ,stdin
                                          ,stdout)
import System.FilePath                    ((</>)
                                          ,takeDirectory
                                          )
import Options.Applicative.BashCompletion (bashCompletionScript
                                          ,zshCompletionScript
                                          ,fishCompletionScript)

import Data.Text    qualified as DT
import Data.Text.IO qualified as DT

-- | * Internal Imports

import BK.Lib   qualified as Lib
import BK.BKMap (emptyBKMap)
import Control.Monad (when)
import BK.Config (bkHomeDir, progName, Profile (..), parseProfile)
import BK.CSV (bookmarkCSVFilePath, writeCSVFile)
import BK.Shell (Shell (..)
                ,detectShell
                ,rcFilePath
                ,envOr
                ,isGitInstalled
                ,isGitRepo
                ,initGitRepo
                ,ignoreGitRepo
                ,commitGitRepo
                ,seqCmd
                ,addGitRepo
                ,chainCmd
                ,trackedGitRepo
                ,isBranchNameValid
                ,branchConstraintsText
                ,branchGitRepo)
import Data.Functor.Identity (Identity (Identity))
import Data.Bool (bool)
import qualified BK.Config as Lib
import Data.Functor ((<&>))

-- | * Initialization

-- | Sets up @bk@:
--
-- 0. Detects if Git is installed and creates a Git repository in @~/.bk@.
-- 1. Creates @~/.bk/bookmarks.csv@ if it doesn't already exist.
-- 2. Detects the user's shell and installs the completion script where that
--    shell will load it. When the shell's rc file needs updating, the user is
--    asked first; if they decline, the lines to add manually are printed.
-- 3. Sets up the users profile.
--
-- Safe to run more than once: the completion script is regenerated, and the
-- rc file is only modified (and the user only asked) the first time.
initBK :: IO ()
initBK = isGitInstalled
     >>= (bool gitNotFound
          -- ^ Git not installed
         $ do -- ⌄ Git is installed
              wdir <- bkHomeDir
              initializeWorkDir wdir
              sh_ <- detectShell
              maybe unsupportedShell (setupShell wdir) sh_)
  where
    unsupportedShell = Lib.exitFailureWithMsg $
         "error: unable to determine your shell from $SHELL.\n"
      <> "Supported shells: bash, zsh, and fish."
    gitNotFound = Lib.exitFailureWithMsg
      "error: Git not found, but is required for setup."

-- | Creates an empty @~/.bk@ directory and initializes it as a git repo.
createBKDir
  :: FilePath -- ^ Path to the BK home directory.
  -> IO ()
createBKDir wdir
  = Lib.doesDirectoryExist wdir
  >>= (flip bool
       (isGitRepo wdir >>= flip when (initWDir wdir) . not)
       $ do Lib.createDirectory wdir
            initWDir wdir)
  where
    initWDir _wdir
      = do let err = "error: failed to initialize "
                <> DT.pack _wdir
                <> " as a git repo."
           seqCmd
             (initGitRepo _wdir)
             err
             $ do -- Create .gitignore
                  let ignores = ["completions/"]
                  let err' = "error: failed to create"
                          <> " .gitignore file."
                  seqCmd (ignoreGitRepo _wdir ignores)
                          err'
                  $ -- Stage .gitignore file.
                    seqCmd (addGitRepo _wdir [".gitignore"])
                           "error: failed to stage .gitignore file."
                  $ -- Commit .gitignore file.
                    do let msg  = "Adding .gitignore file."
                       let err'' = "error: failed to "
                                <> "commit .gitignore "
                                <> "file."
                       seqCmd
                         (commitGitRepo _wdir msg)
                         err''
                       $ pure ()

initializeWorkDir :: FilePath -> IO ()
initializeWorkDir wdir = do
    bookmarkCSVFile <- bookmarkCSVFilePath
    let bookmarkCSVFileText = DT.pack bookmarkCSVFile
    createBKDir wdir
    bookmarkCSVFileExists <- Lib.doesFileExist bookmarkCSVFile
    if (not bookmarkCSVFileExists)
    then do writeCSVFile bookmarkCSVFile emptyBKMap
            stageCommitBookmarksCSVFile wdir bookmarkCSVFile
    else do -- Bookmarks file exists.
            (trackedGitRepo wdir [bookmarkCSVFile])
            -- ^ Check that the file is tracked by the git repo.
              `chainCmd`  (pure . \case [True] -> True
                                        _      -> False)
              >>= \case
                    Right True
                    -- ^ File is tracked.
                      -> pure ()
                    Right False
                    -- ^ File is not tracked.
                      -> stageCommitBookmarksCSVFile wdir bookmarkCSVFile
                    Left err
                    -- ^ Git failed with non-zero exit code.
                      -> Lib.exitFailureWithMsg
                              $ "error: failed to check if '"
                              <> bookmarkCSVFileText
                              <> "' is tracked by the git repo.\n\n"
                              <> "Error obtained from git: '"
                              <> err
                              <> "'"

-- | Stages and commits the given file into the given repo.
stageCommitBookmarksCSVFile
  :: FilePath
  -- ^ Repo path
  -> FilePath
  -- ^ File to commit.
  -> IO ()
stageCommitBookmarksCSVFile repoPath bookmarkCSVFile
  = do let bookmarkCSVFileText = DT.pack bookmarkCSVFile
       seqCmd
         (addGitRepo repoPath [bookmarkCSVFile])
         -- ^ Add it to the git repo
         ("error: failed to add to the git repo: "
             <> bookmarkCSVFileText)
         $ seqCmd
             (commitGitRepo repoPath $ "Adding " <> bookmarkCSVFileText)
             -- ^ Commit it to the git repo
             ("error: failed to commit " <> bookmarkCSVFileText)
             $ pure ()

-- | Sets up the users shell to run BK. 1. sets up an optional profile, and 2.
-- sets up a user profile.
setupShell
  ::FilePath
  -> Shell
  -> IO ()
setupShell repoPath sh
  = do setupProfile repoPath
       -- ^ Setup the users profile.
       setupShellCompletions sh
       -- ^ Setup shell completions.

-- | Writes the completion script for the given shell and, for bash and zsh,
-- adds blocks to the shell's rc file that load it.
setupShellCompletions :: Shell -> IO ()
setupShellCompletions sh = do
  homedir    <- Lib.getHomeDirectory
  scriptPath <- completionScriptPath homedir sh
  Lib.createDirectoryIfMissing True (takeDirectory scriptPath)
  writeFile scriptPath (completionScript sh)
  Lib.putStrLnStdOut $ "Installed "
                    <> DT.pack (show sh)
                    <> " completions to "
                    <> DT.pack scriptPath
  rcFileM <- rcFilePath homedir sh
  maybe (pure ()) (setupRcFile (completionsBlock sh)) rcFileM
  Lib.putStrLnStdOut "Restart your shell to enable completions."

setupProfile :: FilePath -> IO ()
setupProfile repoPath = do
        askProfile
        -- ^ Prompt the user for their profile.
          >>= \case
                DefaultProfile -> pure ()
                CustomProfile n
                  -> seqCmd (branchGitRepo repoPath n)
                            ("error: failed to create the profile branch "<>n)
                            $ putStrLn
                              $ "Profile '"<>DT.unpack n<>"' created.\n"
                              <> "After setup completes use "
                              <> "`bk --profile switch "
                              <> DT.unpack n<>"` to switch to your new profile."

-- | Asks the user for a profile name. An empty answer or end of input selects
-- the default profile. Re-prompts on an invalid name.
askProfile :: IO Profile
askProfile = loop
  where
    loop = do
      DT.putStrLn
         $ "Profiles allow you to have distinct bookmark databases that "
        <> "you can switch between, and even sync between machines.\n"
        <> "See BK's documentation for more info on using Profiles.\n"
        <> "If you do not need this, then simply choose the default option.\n"
        <> "Enter the name of an additional profile below."
      DT.putStr "Add a profile [default]: "
      hFlush stdout
      hIsEOF stdin
        >>= flip bool
              (Lib.putStrLnStdOut "" >> pure DefaultProfile)
              (do name <- DT.strip <$> DT.getLine
                  case name of
                    _ | DT.null name           -> pure DefaultProfile
                      | isBranchNameValid name -> pure (parseProfile name)
                      | otherwise              -> do
                          Lib.putStrLnStdOut
                            $ branchConstraintsText
                          loop)

-- | Asks a yes/no question on stdout. An empty answer means yes; end of input
-- means no. Re-prompts on anything else.
confirm :: Text -> IO Bool
confirm question = loop
  where
    loop = do
      DT.putStr $ question <> " [Y/n] "
      hFlush stdout
      eof <- hIsEOF stdin
      if eof
      then Lib.putStrLnStdOut "" >> pure False
      else do
        answer <- DT.toLower . DT.strip <$> DT.getLine
        case answer of
          ""    -> pure True
          "y"   -> pure True
          "yes" -> pure True
          "n"   -> pure False
          "no"  -> pure False
          _     -> loop

-- | The completion script generated by optparse-applicative.
completionScript :: Shell -> String
completionScript Bash = bashCompletionScript progName progName
completionScript Zsh  = zshCompletionScript  progName progName
completionScript Fish = fishCompletionScript progName progName

-- | Where the completion script is written.
-- Bash and zsh scripts live in @~/.bk/completions@ and are loaded by the rc
-- file; fish autoloads anything in its user completions directory.
completionScriptPath :: FilePath -> Shell -> IO FilePath
completionScriptPath _ Bash
  = bkCompletionsDir <&> (</> "bk.bash")
completionScriptPath _ Zsh
  = bkCompletionsDir <&> (</> "_bk")
completionScriptPath homedir Fish
  = do Identity configDir <- envOr "XDG_CONFIG_HOME" <&> fmap (fmap DT.unpack)
                           $ pure . DT.pack $ (homedir </> ".config")
       pure $ configDir </> "fish" </> "completions" </> "bk.fish"

bkCompletionsDir :: IO FilePath
bkCompletionsDir = Lib.bkHomeDir <&> (</>"completions")

-- | * Rc File Blocks

-- | A block of lines @bk@ manages in a shell's rc file. Each block is wrapped
-- in markers carrying its tag, so it can be detected on later runs.
data RcBlock = RcBlock
  { rcBlockTag     :: Text   -- ^ Marker tag, as in @# bk \<tag\> start@.
  , rcBlockDesc    :: Text   -- ^ What the block is, for messages.
  , rcBlockPurpose :: Text   -- ^ What the block is for, for messages.
  , rcBlockLines   :: [Text] -- ^ The lines themselves.
  }

-- | Lines added to the rc file to load the completion script.
completionsBlock :: Shell -> RcBlock
completionsBlock sh = RcBlock
  { rcBlockTag     = "completions"
  , rcBlockDesc    = "completion setup"
  , rcBlockPurpose = "enable completions"
  , rcBlockLines   = completionLines sh
  }
  where
    completionLines Bash =
      [ "[ -f \"$HOME/.bk/completions/bk.bash\" ] && "
        <> "source \"$HOME/.bk/completions/bk.bash\"" ]
    completionLines Zsh =
      [ "fpath=(\"$HOME/.bk/completions\" $fpath)"
        -- Run compinit only if the user's config hasn't already.
      , "(( $+functions[compdef] )) || { autoload -Uz compinit && compinit }"
        -- Register explicitly in case compinit ran before fpath was updated.
      , "autoload -Uz _bk && compdef _bk bk"
      ]
    completionLines Fish = []

-- | Adds the block to the shell's rc file after asking the user for
-- confirmation. If they decline, the lines are printed so they can add them
-- manually. Does nothing if the block is already present.
setupRcFile :: RcBlock -> FilePath -> IO ()
setupRcFile block rcFile
  = rcBlockPresent (rcBlockTag block) rcFile
  >>= flip bool
        (Lib.putStrLnStdOut
          $ capitalize desc <> " already present in " <> rcFileT)
        ((confirm $ "Add " <> desc <> " to " <> rcFileT <> "?")
          >>= bool
            (Lib.putStrLnStdOut
                 $ "Left " <> rcFileT
                           <> " unchanged. To " <> rcBlockPurpose block
                 <> ", add the following lines to it:\n\n"
                 <> rcBlockText block)
            (appendRcBlock rcFile block
                >> (Lib.putStrLnStdOut
                      $ "Added " <> desc <> " to " <> rcFileT)))
  where
    rcFileT      = DT.pack rcFile
    desc         = rcBlockDesc block
    capitalize t = DT.toUpper (DT.take 1 t) <> DT.drop 1 t

rcBlockStart, rcBlockEnd :: Text -> Text
rcBlockStart tag = "# bk " <> tag <> " start"
rcBlockEnd   tag = "# bk " <> tag <> " end"

-- | The block's lines wrapped in its markers.
rcBlockText :: RcBlock -> Text
rcBlockText block = DT.unlines $
  [rcBlockStart tag] <> rcBlockLines block <> [rcBlockEnd tag]
  where
    tag = rcBlockTag block

-- | Whether the rc file already contains the block with the given tag.
rcBlockPresent :: Text -> FilePath -> IO Bool
rcBlockPresent tag rcFile = do
  bool (pure False)
       (DT.isInfixOf (rcBlockStart tag) <$> Lib.readFile rcFile)
  =<< Lib.doesFileExist rcFile

-- | Appends the block, wrapped in its markers, to the rc file.
-- Creates the rc file if it doesn't exist.
appendRcBlock :: FilePath -> RcBlock -> IO ()
appendRcBlock rcFile block = DT.appendFile rcFile $ "\n" <> rcBlockText block

