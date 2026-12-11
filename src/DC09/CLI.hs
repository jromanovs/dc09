-- | The command line: parses the arguments and hands the work to the
-- library (decision 0003).
module DC09.CLI (main, programInfo) where

import Data.Version (showVersion)
import Options.Applicative
import Paths_dc09 (version)

main :: IO ()
main = execParser programInfo

-- | Arguments, help text and version of the program (CLI-09).
programInfo :: ParserInfo ()
programInfo =
  info
    (pure () <**> helper <**> simpleVersioner ("dc09 " <> showVersion version))
    (fullDesc <> progDesc "Decode, send, receive and check SIA DC-09 frames")
