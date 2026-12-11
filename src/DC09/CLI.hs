module DC09.CLI (main, programInfo) where

import Options.Applicative

main :: IO ()
main = execParser programInfo

programInfo :: ParserInfo ()
programInfo = info (pure () <**> helper) fullDesc
