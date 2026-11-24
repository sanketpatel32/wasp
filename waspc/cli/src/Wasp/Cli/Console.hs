module Wasp.Cli.Console
  ( Console (..),
    initConsole,
    isOutputShownInTerminal,
    isPromptInputEOF,
  )
where

import Data.Maybe (isJust)
import qualified Data.Text as T
import System.Environment (lookupEnv)
import Wasp.Cli.Console.Capabilities (Capabilities (..), Surroundings (..), decideCapabilities)
import Wasp.Cli.Console.Internal.Terminal (InteractiveTerminal, Terminal, isPromptInputEOF)
import qualified Wasp.Cli.Console.Internal.Terminal as Terminal
import Wasp.Cli.Console.Internal.TerminalPrompter (makeTerminalPrompter)
import Wasp.Cli.Console.Internal.TerminalReporter (makeTerminalReporter)
import Wasp.Cli.Console.Prompter (Prompter)
import Wasp.Cli.Console.Reporter (Reporter (..))
import qualified Wasp.Job as Job
import Wasp.Util (checkIfOnCi)
import Wasp.Util.IO.Process (OutputStream (..), WriteOutput)
import qualified Wasp.Util.TextStyle as TextStyle

-- | Everything the CLI uses to talk to the user. There is a single one, created
-- at startup and handed down to the code that needs it.
data Console = Console
  { reporter :: Reporter,
    -- | Writes text out as it is: the output of the jobs, and what Wasp says
    -- that has a look of its own (e.g. the usage text).
    writeRawOutput :: WriteOutput,
    -- | Writes a command's result (e.g. the Dockerfile), which a program might
    -- read. Unlike everything else, it is written exactly as given, whatever
    -- the output is.
    writeData :: String -> IO (),
    -- | Missing when there is nobody to answer the questions. The code that
    -- wants to ask one decides what to do then.
    prompter :: Maybe Prompter
  }

initConsole :: IO Console
initConsole = do
  Terminal.setLineBufferingForOutput
  terminal <- Terminal.newTerminal
  interactiveTerminal <- Terminal.getInteractiveTerminal terminal
  capabilities <- decideCapabilities <$> getSurroundings interactiveTerminal
  return
    Console
      { reporter = (if capabilities.canStyleOutput then interactiveReporter else plainReporter) terminal,
        writeRawOutput = (if capabilities.canStyleOutput then writeRawOutputWithStyles else writeRawOutputWithoutStyles) terminal,
        writeData = Terminal.writeToStdout terminal,
        prompter =
          if capabilities.canPrompt
            then (if capabilities.canStyleOutput then interactivePrompter else plainPrompter) <$> interactiveTerminal
            else Nothing
      }

-- | This is the only place that looks at where Wasp runs to decide how to talk
-- to the user.
getSurroundings :: Maybe InteractiveTerminal -> IO Surroundings
getSurroundings interactiveTerminal = do
  let isInputTerminal = isJust interactiveTerminal
  isOutputTerminal <- Terminal.isOutputTerminal
  isOnCi <- checkIfOnCi
  terminalType <- lookupEnv "TERM"
  noColor <- lookupEnv "NO_COLOR"
  return Surroundings {isInputTerminal, isOutputTerminal, isOnCi, terminalType, noColor}

-- | For a terminal that a user is looking at.
interactiveReporter :: Terminal -> Reporter
interactiveReporter terminal = makeTerminalReporter terminal keepStyles

-- | For output that ends up in a file, a pipe, or a terminal that can't show
-- styles. Everything is the same as in the interactive one, minus the styles.
plainReporter :: Terminal -> Reporter
plainReporter terminal = makeTerminalReporter terminal TextStyle.stripStyles

writeRawOutputWithStyles :: Terminal -> WriteOutput
writeRawOutputWithStyles = Terminal.writeRawOutput

writeRawOutputWithoutStyles :: Terminal -> WriteOutput
writeRawOutputWithoutStyles terminal outputStream = Terminal.writeRawOutput terminal outputStream . T.pack . TextStyle.stripStyles . T.unpack

interactivePrompter :: InteractiveTerminal -> Prompter
interactivePrompter = makeTerminalPrompter keepStyles

plainPrompter :: InteractiveTerminal -> Prompter
plainPrompter = makeTerminalPrompter TextStyle.stripStyles

type TextFilter = String -> String

keepStyles :: TextFilter
keepStyles = id

-- | Whether what Wasp writes ends up in a terminal.
isOutputShownInTerminal :: IO Bool
isOutputShownInTerminal = Terminal.isOutputTerminal
