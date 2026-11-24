module Wasp.Cli.Console.Internal.TerminalPrompter
  ( makeTerminalPrompter,
  )
where

import Control.Applicative ((<|>))
import Data.Char (toLower)
import Data.Foldable (find)
import Data.Function ((&))
import Data.List (intercalate)
import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.List.NonEmpty as NE
import qualified Data.Text as T
import Text.Read (readMaybe)
import Wasp.Cli.Console.Internal.Terminal (InteractiveTerminal, putLine, putStrFlush, putString, readLine)
import Wasp.Cli.Console.Prompter (IsOption (..), Prompter (Prompter))
import qualified Wasp.Cli.Console.Prompter as Prompter
import qualified Wasp.Util.TextStyle as TextStyle

makeTerminalPrompter :: (String -> String) -> InteractiveTerminal -> Prompter
makeTerminalPrompter filterText interactiveTerminal =
  Prompter
    { Prompter.askForInput = askForInput filterText interactiveTerminal,
      Prompter.askForRequiredInput = askForRequiredInput filterText interactiveTerminal,
      Prompter.askForConfirmation = askForConfirmation filterText interactiveTerminal,
      Prompter.askToChoose = askToChoose filterText interactiveTerminal
    }

askForRequiredInput :: (String -> String) -> InteractiveTerminal -> String -> IO String
askForRequiredInput filterText terminal question = repeatIfNull filterText terminal $ askForInput filterText terminal question

-- | Asks a yes/no question. Only "y" or "yes" (case-insensitive) count as yes.
askForConfirmation :: (String -> String) -> InteractiveTerminal -> String -> IO Bool
askForConfirmation filterText terminal question = do
  answer <- askForInput filterText terminal (question <> " [y/N]")
  return $ map toLower answer `elem` ["y", "yes"]

askToChoose :: forall o. (IsOption o) => (String -> String) -> InteractiveTerminal -> String -> NonEmpty o -> IO o
askToChoose _ _ _ (singleOption :| []) = return singleOption
askToChoose filterText terminal question options = do
  putLine terminal $ filterText $ TextStyle.applyStyles [TextStyle.Bold] question
  putLine terminal $ filterText showIndexedOptions
  answer <- prompt filterText terminal
  getOptionMatchingAnswer answer & maybe printErrorAndAskAgain return
  where
    getOptionMatchingAnswer :: String -> Maybe o
    getOptionMatchingAnswer "" = Just defaultOption
    getOptionMatchingAnswer answer =
      getOptionByIndex answer <|> getOptionByName answer

    getOptionByIndex :: String -> Maybe o
    getOptionByIndex idxStr =
      case readMaybe idxStr of
        Just idx | idx >= 1 && idx <= length options -> Just $ options NE.!! (idx - 1)
        _invalidIndex -> Nothing

    getOptionByName :: String -> Maybe o
    getOptionByName name = find ((== name) . showOption) options

    printErrorAndAskAgain :: IO o
    printErrorAndAskAgain = do
      putLine terminal $ filterText $ TextStyle.styleError "Invalid selection. Type the name or the index of the option."
      askToChoose filterText terminal question options

    showIndexedOptions :: String
    showIndexedOptions = intercalate "\n" $ showIndexedOption <$> zip [1 ..] (NE.toList options)
      where
        showIndexedOption (idx, option) =
          concat
            [ indexPrefix,
              optionName,
              tags,
              optionDescription
            ]
          where
            indexPrefix = TextStyle.styleAccent (showIndex idx) <> " "
            optionName = TextStyle.applyStyles [TextStyle.Bold] (showOption option)
            tags = whenDefault (TextStyle.styleAccent " (default)")
            optionDescription = showDescription (idx, option)
            whenDefault xs = if isDefaultOption option then xs else mempty

        showIndex idx = "[" ++ show (idx :: Int) ++ "]"

        showDescription (idx, option) = case showOptionDescription option of
          Just description -> "\n" <> replicate indentLength ' ' <> description
          Nothing -> ""
          where
            indentLength = length (showIndex idx) + 1

    defaultOption :: o
    defaultOption = NE.head options

    isDefaultOption :: o -> Bool
    isDefaultOption option = showOption option == showOption defaultOption

askForInput :: (String -> String) -> InteractiveTerminal -> String -> IO String
askForInput filterText terminal question = do
  putString terminal $ filterText $ TextStyle.applyStyles [TextStyle.Bold] question
  prompt filterText terminal

repeatIfNull :: (Foldable t) => (String -> String) -> InteractiveTerminal -> IO (t a) -> IO (t a)
repeatIfNull filterText terminal action = repeatUntil filterText terminal null "This field cannot be empty." action

repeatUntil :: (String -> String) -> InteractiveTerminal -> (a -> Bool) -> String -> IO a -> IO a
repeatUntil filterText terminal predicate errorMessage action = do
  result <- action
  if predicate result
    then do
      putLine terminal $ filterText $ TextStyle.styleError errorMessage
      repeatUntil filterText terminal predicate errorMessage action
    else return result

-- | Prompts for the user's answer and reads it.. Reaching the end of input
-- while waiting for an answer (Ctrl+D) throws an error 'isPromptInputEOF'
-- recognizes.
prompt :: (String -> String) -> InteractiveTerminal -> IO String
prompt filterText terminal = do
  putStrFlush terminal $ filterText $ TextStyle.styleAccent " ▸ "
  T.unpack . T.strip . T.pack <$> readLine terminal
