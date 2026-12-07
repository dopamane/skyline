-- | audio visualizer
module Sound.Skyline (skyline) where

import Data.List

-- | render audio skyline
skyline
  :: Int -- ^ width
  -> Int -- ^ height
  -> [Double] -- ^ [-1,1] audio signal
  -> String
skyline w h s = unlines $ transpose $ blocks $ cols (delta h) $ minmax (bucketSize w s) s

blocks :: [[Bool]] -> [String]
blocks bs = case bs of
  [] -> []
  [a] -> [go a $ False <$ a]
  (a:b:cs) -> go a b : blocks cs
  where
    go (a1:a2:an) (b1:b2:bn) = block a1 a2 b1 b2 : go an bn
    go (a1:a2:an) [b1] = block a1 a2 b1 False : go an []
    go (a1:a2:an) [] = block a1 a2 False False : go an []
    go [a1] (b1:b2:bn) = block a1 False b1 b2 : go [] bn
    go [a1] [b1] = [block a1 False b1 False]
    go [a1] [] = [block a1 False False False]
    go [] (b1:b2:bn) = block False False b1 b2 : go [] bn
    go [] [b1] = [block False False b1 False]
    go [] [] = []

block
  :: Bool -- ^ top left
  -> Bool -- ^ bot left
  -> Bool -- ^ top right
  -> Bool -- ^ bot right
  -> Char
block tl bl tr br = case (tl, bl, tr, br) of
  (False, False, False, False) -> ' '
  (False, False, False, True)  -> '▗'
  (False, False, True,  False) -> '▝'
  (False, False, True,  True)  -> '▐'
  (False, True,  False, False) -> '▖'
  (False, True,  False, True)  -> '▄'
  (False, True,  True,  False) -> '▞'
  (False, True,  True,  True)  -> '▟'
  (True,  False, False, False) -> '▘'
  (True,  False, False, True)  -> '▚'
  (True,  False, True,  False) -> '▀'
  (True,  False, True,  True)  -> '▜'
  (True,  True,  False, False) -> '▌'
  (True,  True,  False, True)  -> '▙'
  (True,  True,  True,  False) -> '▛'
  (True,  True,  True,  True)  -> '█'

cols
  :: Double -- ^ delta
  -> [(Double, Double)] -- ^ minmax
  -> [[Bool]]
cols d = map $ go 1
  where
    go acc (mini, maxi)
      | acc < -1  = []
      | otherwise = (mini <= acc && acc <= maxi) : go (acc - d) (mini, maxi)

delta
  :: Int -- ^ height
  -> Double
delta h = 2 / (2 * fromIntegral h)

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
bucketSize w s = length s `div` (2 * w)
