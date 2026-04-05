module Signal.Battery.Control 
  ( SiteLoad
  , ChargeRequest
  , MaxChargePower
  , Power

  , Control(..)
  , ControlMode

  , solarSoakControl
  , loadFollowingControl

  ) where

import RIO
import FRP.Yampa
import Signal.Battery.Physics

type SiteLoad       = Double -- kW
type ChargeRequest  = Double -- kW
type MaxChargePower = Double -- kW
type Power          = Double -- kW

-- Control Modes for the battery
data Control
  = Charging Power
  | Discharging Power
  | LoadFollowing
  | SolarSoak
  | Idle
  deriving (Eq, Show)

-- Control mode is a signal that outputs a power request that is then fed into the battery physics.
-- This separates the control logic from the battery physics.
-- The control logics input is the current battery state and the site load.
type ControlMode = SF (BatteryState, SiteLoad) ChargeRequest

-- Control strategy that uses excess solar power to charge the battery.
-- This mode makes no attempt to discharge to meet load.
solarSoakControl :: BatterySpec -> ControlMode
solarSoakControl spec = proc (batteryState, siteLoad) -> do

  let chargePower = 
        case (siteLoad < 0, batteryState.soc < 1.0) of
              (True, True)  -> min (- siteLoad) spec.maxChargePower
              _             -> 0.0

  returnA -< chargePower

-- | Load following control: charges on excess solar, discharges to meet load
loadFollowingControl :: BatterySpec -> ControlMode
loadFollowingControl spec = proc (batteryState, siteLoad) -> do
  let maxCharge = spec.maxChargePower 
      maxDischarge = spec.maxDischargePower
      currentSoc = batteryState.soc
      
      power
        -- Excess solar: charge (up to max charge power)
        | siteLoad < 0 && currentSoc < 1.0 
            = min (negate siteLoad) maxCharge
        
        -- Deficit: discharge (up to max discharge power)
        | siteLoad > 0 && currentSoc > 0.0 
            = max (negate siteLoad) (negate maxDischarge)
        
        -- Otherwise: idle
        | otherwise 
            = 0.0

  returnA -< power
