module Signal.EV.Physics
  ( EVSpec (..)
  , defaultEVSpec
  , chargingPower
  , drivingConsumption

  , Power
  ) where

import RIO
import FRP.Yampa
import Signal.Battery.Physics 

type Power        = Double  -- kW
type Speed        = Double  -- km/h

-- | Complete EV specifications
data EVSpec = EVSpec
  { battery             :: BatterySpec          
  , driveConsumption    :: Double          -- ^ Wh/km efficiency at standard conditions
  } 

defaultEVSpec :: EVSpec
defaultEVSpec = EVSpec
  { battery = BatterySpec
      { capacity          = 75       -- kWh
      , maxChargePower    = 250      -- kW
      , maxDischargePower = 200      -- kW
      , efficiency        = 0.92     -- 92% round-trip
      }
  , driveConsumption     = 14
  }

chargingPower :: EVSpec -> Power -> BatteryState -> SF (PowerRequest) BatteryState
chargingPower spec availablePowerFromCharger batteryState = proc powerRequest -> do
  requestPower <- arr (clamp 0 (spec.battery.maxChargePower)) -< powerRequest
  batteryState <- batteryPhysics spec.battery batteryState -< requestPower
  returnA -< batteryState

drivingConsumption :: EVSpec -> BatteryState -> SF Speed BatteryState
drivingConsumption spec initialState = proc speed -> do
  power <- arr (\speed -> spec.driveConsumption * speed / 1000) -< speed
  batteryState <- batteryPhysics spec.battery initialState -< power
  returnA -< batteryState

clamp :: Ord a => a -> a -> a -> a
clamp lo hi = max lo . min hi
