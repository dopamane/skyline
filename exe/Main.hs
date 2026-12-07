module Main (main) where

import Data.Binary.Get
import qualified Data.ByteString.Lazy as BS
import Data.Rap
import Data.Version
import Data.Wav
import Options.Applicative
import Paths_skyline
import Sound.Skyline

main :: IO ()
main = do
  (w,h,iM) <- customExecParser (prefs $ showHelpOnError <> showHelpOnEmpty) $
    info (parser <**> simpleVersioner (showVersion version) <**> helper) $
    progDesc "audio visualizer"
  rap <- runGet getRap <$> maybe BS.getContents BS.readFile iM
  wav <- either fail return $ toWav rap
  sound <- case wav of
    Wav [Fmt _, Aud io] -> return io
    _ -> fail "malformed wav file"
  putStrLn $ skyline w h sound

parser :: Parser (Int, Int, Maybe FilePath)
parser = (,,)
  <$> option auto (long "width" <> metavar "INT" <> value 80 <> showDefault <>
      help "char width")
  <*> option auto (long "height" <> metavar "INT" <> value 24 <> showDefault <>
      help "char height")
  <*> optional (strArgument $ metavar "FILE" <>
      completer (bashCompleter "file") <> help "input file otherwise STDIN")
