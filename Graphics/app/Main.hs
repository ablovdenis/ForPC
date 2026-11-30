{-# LANGUAGE OverloadedStrings #-}

import qualified Graphics.Vega.VegaLite as VL


integral :: Double -> Double -> (Double -> Double)
         -> Int -> Double
integral left right func steps =
  helpFunc 0 0
  where
    dx = (right - left) / fromIntegral steps
    helpFunc i accum
      | i >= steps = accum
      | otherwise =
        helpFunc (i + 1)
          (accum + (dx) * func (left + dx * fromIntegral i))

_X :: Floating a => Int -> a
_X n = 3 * (1 - (-1) ^ n) / (pi * fromIntegral n) ^ 2

_S :: Floating a => Int -> a
_S n = 2 * (_X n) ^ 2

x :: Real a => a -> a
x t
  | -1 <= t && t < 0 = 3 + 3 * t
  | otherwise = 3 - 3 * t

a_0 :: Floating a => a
a_0 = 3

a :: (Integral a2, Floating a1) => a2 -> a1
a n = 6 * (1 - (-1) ^ n) / (pi * fromIntegral n) ^ 2

f :: (Integral p, Floating a) => p -> a -> a
f n t = helpFunc 1 (a_0 / 2)
  where
    helpFunc i accum
      | i > n = accum
      | otherwise = helpFunc (i + 1) (accum + val)
      where
        val = a i * cos (pi * fromIntegral i * t)

main :: IO ()
main = do
    let dat = VL.dataFromColumns []
                . VL.dataColumn "t" (VL.Numbers ((id) <$> [1 .. 10]))
                . VL.dataColumn "x(t)" (VL.Numbers (_S <$> (id) <$> [1 .. 10]))
                $ []

        -- markOpts = VL.mark VL.Line [VL.MTooltip VL.TTEncoding]
        markOpts = VL.mark VL.Bar [VL.MWidth 2]
        enc = VL.encoding
                . VL.position VL.X [VL.PName "t", VL.PmType VL.Quantitative]
                . VL.position VL.Y [VL.PName "x(t)", VL.PmType VL.Quantitative]
    VL.toHtmlFile "myplot.html" $ VL.toVegaLite [dat, markOpts, enc []]