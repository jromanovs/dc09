{-# LANGUAGE LambdaCase #-}

-- | The exit codes of the program, in one place (SPECIFICATION.md, CLI-07).
module DC09.ExitCodes (Outcome (..), exitCode) where

import System.Exit (ExitCode (..))

-- | What a command came to, worst last: the code of a run is that of its
-- worst outcome.
data Outcome
  = Success
  | -- | No answer or no connection, when nothing was refused.
    Silence
  | -- | A refused frame, a negative or unable acknowledgement, a failed case.
    Refused
  | -- | A key is needed and none is found.
    KeyMissing
  | -- | Wrong arguments, or a port that cannot be opened.
    Arguments
  | -- | A fault of the program itself.
    Internal
  deriving (Eq, Ord, Show)

exitCode :: Outcome -> ExitCode
exitCode = \case
  Success -> ExitSuccess
  Internal -> ExitFailure 1
  Arguments -> ExitFailure 2
  Refused -> ExitFailure 3
  Silence -> ExitFailure 4
  KeyMissing -> ExitFailure 5
