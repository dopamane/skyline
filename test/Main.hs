module Main (main) where

import Data.Binary.Get
import qualified Data.ByteString.Lazy as BS
import qualified Data.ByteString.Lazy.Char8 as BSC
import Data.Rap
import Data.Wav
import Paths_skyline
import Sound.Skyline
import System.FilePath
import Test.Tasty
import Test.Tasty.Golden

main :: IO ()
main = getDataDir >>= \ddir -> defaultMain $ testGroup "Skyline"
  [ goldenVsString "hello" (ddir </> "hello" <.> "md") $ do
    bs <- BS.readFile $ ddir </> "hello" <.> "wav"
    wv <- either fail return $ toWav $ runGet getRap bs
    case wv of
      Wav [_, Aud io] -> return $ BSC.pack $ unlines ["```", skyline 80 24 io, "```"]
      _ -> fail "malformed wav file"
  ]
