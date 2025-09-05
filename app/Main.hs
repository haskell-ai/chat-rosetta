module Main where

import ChatRosetta.AIStudio
import ChatRosetta.OpenWebUI
import ChatRosetta.Types
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Options.Applicative
import System.Exit
import System.IO (stderr)

data Cmd
  = AISToOW { inFile :: FilePath, outFile :: FilePath, titleOpt :: Maybe Text }
  | OWToAIS { inFile :: FilePath, outFile :: FilePath }
  deriving (Show)

parseCmd :: Parser Cmd
parseCmd = hsubparser
  (  command "aistudio-to-openwebui" (info pA2OW (progDesc "Convert AI Studio JSON to Open WebUI export JSON (single session array)"))
  <> command "openwebui-to-aistudio" (info pOW2A (progDesc "Convert Open WebUI export JSON (single session array) to AI Studio JSON"))
  )
  where
    pA2OW = AISToOW
      <$> strOption (long "in" <> short 'i' <> metavar "FILE" <> help "Input AI Studio JSON file")
      <*> strOption (long "out" <> short 'o' <> metavar "FILE" <> help "Output Open WebUI JSON file")
      <*> optional (T.pack <$> strOption (long "title" <> metavar "TITLE" <> help "Optional chat title"))
    pOW2A = OWToAIS
      <$> strOption (long "in" <> short 'i' <> metavar "FILE" <> help "Input Open WebUI JSON file (single session array)")
      <*> strOption (long "out" <> short 'o' <> metavar "FILE" <> help "Output AI Studio JSON file")

run :: Cmd -> IO ()
run (AISToOW i o titleM) = do
  bs <- BL.readFile i
  case parseAIStudio bs of
    Left e -> do
      TIO.hPutStrLn stderr $ T.pack ("Parse AI Studio failed: " <> e)
      exitFailure
    Right conv0 -> do
      let conv = conv0 { convTitle = convTitle conv0 <|> titleM }
      out <- exportOpenWebUI conv
      BL.writeFile o out
run (OWToAIS i o) = do
  bs <- BL.readFile i
  case parseOpenWebUI bs of
    Left e -> do
      TIO.hPutStrLn stderr $ T.pack ("Parse Open WebUI failed: " <> e)
      exitFailure
    Right conv -> do
      let out = exportAIStudio conv
      BL.writeFile o out

main :: IO ()
main = execParser opts >>= run
  where
    opts = info (parseCmd <**> helper)
      ( fullDesc
     <> progDesc "Convert between AI Studio and Open WebUI chat formats (single session)."
     <> header "chat-rosetta - chat format converter" )
