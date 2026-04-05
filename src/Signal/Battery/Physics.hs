module Signal.Battery.Physics 
  ( BatterySpec(..)
  , BatteryState(..)
  , batteryPhysics
  , PowerRequest
  ) where

import RIO
import FRP.Yampa

type PowerRequest  = Double -- kW
type Power  = Double -- kW
type Energy = Double -- kWh

-- Physics: What the battery CAN do
data BatterySpec = BatterySpec
  { capacity          :: Energy      -- kWh
  , maxChargePower    :: Power       -- kW
  , maxDischargePower :: Power
  , efficiency        :: Double      -- 0.0 to 1.0
  }

data BatteryState = BatteryState
  { soc   :: Double    -- 0.0 to 1.0
  , power :: Power     -- Current power (for telemetry)
  } deriving (Show, Eq)

batteryPhysics :: BatterySpec -> BatteryState -> SF PowerRequest BatteryState
batteryPhysics spec initalState = proc powerInput -> do
  let actualPower = clamp 
        (negate (maxDischargePower spec))
        (maxChargePower spec)
        powerInput
  
  -- Integrate power to get energy change since this SF started
  deltaEnergy <- integral -< (actualPower * efficiency spec) / 3600
  
  -- Add change to initial state
  let currentSoC = clamp 0 1 
        (initalState.soc + deltaEnergy / capacity spec)
  
  returnA -< BatteryState currentSoC actualPower

clamp :: Ord a => a -> a -> a -> a
clamp lo hi x = max lo (min hi x)
