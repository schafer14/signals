module Signal.Solar
  ( SolarPanelSpec(..)
  , Season(..)
  , Weather(..)
  , solarGeneration
  , Power
  , typicalNSWSystem
  ) where

import RIO
import FRP.Yampa
import Prelude (sin, cos, exp)
import Data.Fixed (mod')

type Power = Double  -- kW
type Irradiance = Double  -- kW/m²

data SolarPanelSpec = SolarPanelSpec
  { panelCapacity :: Power        -- Peak capacity in kW (e.g., 6.6 kW)
  , systemEfficiency :: Double    -- Overall system efficiency (0.8-0.85 typical)
  } deriving (Show, Eq)

data Season 
  = Summer  -- Dec-Feb: Long days, high sun
  | Autumn  -- Mar-May: Moderate
  | Winter  -- Jun-Aug: Short days, low sun
  | Spring  -- Sep-Nov: Moderate
  deriving (Show, Eq)

-- | Typical NSW residential solar system (Sydney-optimized)
typicalNSWSystem :: SolarPanelSpec
typicalNSWSystem = SolarPanelSpec
  { panelCapacity = 6.6      -- 6.6 kW (common size for residential)
  , systemEfficiency = 0.82  -- 18% losses
  }

-- | Solar generation 
solarGeneration :: SolarPanelSpec -> Season -> SF a Power
solarGeneration spec season = proc a -> do
  t <- time -< ()
  let hourOfDay = (t / 3600) `mod'` 24
      generation = calculateSolarOutput spec season hourOfDay
  returnA -< generation

-- | Core calculation: realistic solar output for NSW
calculateSolarOutput :: SolarPanelSpec -> Season -> Double -> Power
calculateSolarOutput spec season hourOfDay =
  let -- Seasonal parameters for NSW
      (sunrise, sunset, peakIrradiance) = case season of
        Summer -> (5.5, 20.0, 1.0)    -- ~14.5 hour days, high sun
        Autumn -> (6.5, 18.5, 0.85)   -- ~12 hour days
        Winter -> (7.0, 17.0, 0.70)   -- ~10 hour days, low sun angle
        Spring -> (6.0, 19.0, 0.90)   -- ~13 hour days
      
      -- Solar elevation curve (sine wave between sunrise/sunset)
      dayLength = sunset - sunrise
      solarNoon = (sunrise + sunset) / 2
      
      -- Check if sun is up
      sunIsUp = hourOfDay >= sunrise && hourOfDay <= sunset
      
      -- Peaks at solar noon
      hourFromNoon = abs (hourOfDay - solarNoon)
      dayPosition = (hourOfDay - sunrise) / dayLength  -- 0 at sunrise, 1 at sunset
      elevationFactor = if sunIsUp
                        then sin (pi * dayPosition)
                        else 0
      
      -- Irradiance (accounting for atmospheric effects near horizon)
      -- Air mass increases near sunrise/sunset, reducing output
      atmosphericLoss = if elevationFactor > 0.2
                        then 1.0  -- High sun, minimal loss
                        else 0.3 + 0.7 * (elevationFactor / 0.2)  -- Low sun, more loss
      
      baseIrradiance = peakIrradiance * elevationFactor * atmosphericLoss
      
      -- Temperature derating (panels lose efficiency when hot)
      -- Sydney summer: panels can be 20-30°C above ambient
      tempDeratingFactor = case season of
        Summer -> 0.92  -- 8% loss from heat
        Autumn -> 0.96
        Winter -> 1.0   -- No temperature loss
        Spring -> 0.96
      
      -- Final output
      outputPower = spec.panelCapacity 
                    * baseIrradiance 
                    * spec.systemEfficiency 
                    * tempDeratingFactor
  
  in max 0 outputPower

data Weather
  = Clear      -- 100% of expected output
  | PartlyCloudy  -- 60-80% output
  | Cloudy     -- 30-50% output
  | Overcast   -- 10-20% output
  deriving (Show, Eq)

-- Weather factor
weatherFactor :: Weather -> Double
weatherFactor weather = case weather of
  Clear -> 1.0
  PartlyCloudy -> 0.70  -- 30% reduction
  Cloudy -> 0.40        -- 60% reduction
  Overcast -> 0.15      -- 85% reduction
