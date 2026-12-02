{-|
Module      : Profile
Description : Configuration and management of BK profiles.
Copyright   : (c) Harley Eades, 2026
Maintainer  : harley@harleyeades.com

- Profiles do have to be unique and non-overlapping (not be a subword of an
  existing branch name)
-}
module BK.Profile 
    (setup
    ,switchToProfile) where

import Data.Text        (Text)
import BK.Config        (bkHomeDir)
import BK.Shell         (isGitRepo
                        ,doesBranchExistGitRepo
                        ,switchGitRepo
                        ,branchGitRepo)
import BK.Lib           (exitFailureWithMsg)
import Data.Text        qualified as DT
import Control.Monad    (when)
import GHC.IO.Exception (ExitCode(..))

setup :: Text
      -> Bool
      -> IO ()
setup name switch
    = do hdir <- bkHomeDir
         -- 1. Make sure that ~/.bk is a git repo.
         i <- isGitRepo hdir
         if i
         then do -- 2. Check if name is an existing branch or is a subword of an
                 --    existing branch.
                 n <- doesBranchExistGitRepo hdir name
                 if n
                 then -- Profile exists, optionally switch to it.
                      when switch $ switchToProfile name
                 else do -- 3. If not, create the branch and optionally switch
                         --    to it. 
                         branchGitRepo hdir name 
                            >>= \case
                                ExitSuccess 
                                    -> when switch $ switchToProfile name
                                ExitFailure _ 
                                    -> exitFailureWithMsg 
                                        $ "error: unable to create "
                                        <> "the profile branch " 
                                        <> name
         else exitFailureWithMsg $ "error: "
                                <> (DT.pack hdir)
                                <> " should be a git repo."

-- | Switches the bk home directory to the given profile. Calls
-- 'exitFailureWithMsg' if any error occurs.
switchToProfile
    :: Text
    -> IO ()
switchToProfile name 
    = do hdir <- bkHomeDir
         switchGitRepo hdir name 
            >>= \case
                ExitSuccess   -> pure ()
                ExitFailure _ 
                  -> exitFailureWithMsg 
                   $ "error: unable to switch to profile branch "
                   <> name