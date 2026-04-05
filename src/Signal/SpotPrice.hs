module Signal.SpotPrice
  ( wholesalePrice
  , withNoise
  , SpotPrice
  ) where

import RIO
import FRP.Yampa
import Data.Fixed (mod')

type SpotPrice  = Double -- $/kWh

-- | Spot price signal function.
timeOfDayPrice :: SF () SpotPrice
timeOfDayPrice = proc _ -> do 
  t <- time -< ()
  let hourOfDay = (t / 3600) `mod'` 24
      -- Base pattern in $/kWh
      base = case hourOfDay of
        h | h < 6          -> 0.05  -- overnight baseload
          | h < 9          -> 0.08 + (h - 6) * 0.02  -- morning ramp
          | h < 14         -> 0.06 - (h - 9) * 0.01  -- solar suppression
          | h < 20         -> 0.06 + (h - 14) * 0.03  -- evening peak
          | otherwise      -> 0.05 + (20 - h) * 0.01  -- evening decay
  returnA -< base

-- Add daily variation (some days are higher/lower)
dailyVariation :: SF Time Double
dailyVariation = arr $ \t ->
  let dayOfYear = (t / 86400) `mod'` 365
      -- Sinusoidal pattern: higher in summer/winter, lower in shoulder seasons
      seasonal = 0.8 + 0.2 * sin (2 * pi * dayOfYear / 365)
  in seasonal

-- Add realistic noise/volatility
priceNoise :: RandomGen g => g -> SF Time Double
priceNoise gen = noiseR (0.9, 1.1) gen  -- ±10% variation

-- Combine them
wholesalePrice :: SF () SpotPrice
wholesalePrice = proc t -> do
  basePrice <- timeOfDayPrice -< ()
  t <- time -< ()
  dailyFactor <- dailyVariation -< t
  returnA -< basePrice * dailyFactor 

withNoise :: RandomGen g => g -> SF Time SpotPrice -> SF Time SpotPrice
withNoise gen wholesalePrice = proc t -> do
  noiseFactor <- priceNoise gen -< t
  basePrice <- wholesalePrice -< t
  returnA -< basePrice * noiseFactor

