-- | audio visualizer
module Sound.Skyline (skyline) where

import Data.List

-- | render audio skyline
skyline
  :: Int -- ^ width
  -> Int -- ^ height
  -> [Double] -- ^ [-1,1] audio signal
  -> String
skyline w h s = unlines $ transpose $ columns (delta h) $ minmax (bucketSize w s) s

columns
  :: Double -- ^ delta
  -> [(Double, Double)] -- ^ minmax
  -> [String]
columns d = map $ go 1
  where
    go acc (mini, maxi)
      | acc < -1 = []
      | mini <= acc && acc <= maxi = '*' : go (acc - d) (mini, maxi)
      | otherwise = ' ' : go (acc - d) (mini, maxi)

delta
  :: Int -- ^ height
  -> Double
delta h = 2 / fromIntegral h

minmax
  :: Int -- ^ bucket size
  -> [Double] -> [(Double, Double)]
minmax bsz = go
  where
    go s = let (pfx, sfx) = splitAt bsz s
           in case pfx of
             [] -> []
             _  -> (minimum pfx, maximum pfx) : go sfx

bucketSize
  :: Int -- ^ total width
  -> [Double] -> Int
bucketSize w s = length s `div` w
