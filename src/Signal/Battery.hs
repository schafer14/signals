module Signal.Battery 
  ( battery
  ) where

import RIO
import FRP.Yampa
import Signal.Battery.Physics
import Signal.Battery.Control


-- A battery couples local control modes (such as solar soak or load following) with the battery physics.
-- The battery can be set to either of these modes, or to direct charging/discharging/idle modes.
battery :: BatterySpec 
        -> BatteryState 
        -> Control
        -> SF (SiteLoad, Event Control) BatteryState
battery spec initialState initialControl = dkSwitch initialBattery switchDetector continuation
  where
    initialBattery :: SF (SiteLoad, Event Control) BatteryState
    initialBattery = proc (load, _) -> do
      newState <- batteryWithControl (controlFor initialControl) -< load
      returnA -< newState
    
    switchDetector :: SF ((SiteLoad, Event Control), BatteryState) (Event (Control, BatteryState))
    switchDetector = (arr $ \((_, eMode), state) -> fmap (, state) eMode) >>> notYet
    
    continuation  :: SF (SiteLoad, Event Control) BatteryState -> (Control, BatteryState) -> SF (SiteLoad, Event Control) BatteryState
    continuation  _ (newMode, currentState) = battery spec currentState newMode
    
    -- Map Control to ControlMode SF
    controlFor :: Control -> ControlMode
    controlFor SolarSoak = solarSoakControl spec
    controlFor LoadFollowing = loadFollowingControl spec
    controlFor (Charging p) = arr (const p)
    controlFor (Discharging p) = arr (const $ negate p)
    controlFor Idle = arr (const 0)

    -- Battery wraps a control mode signal into a signal that is easier to use with battery physics
    batteryWithControl :: ControlMode -> SF SiteLoad BatteryState
    batteryWithControl controlSF = loop $ proc (load, prevState) -> do
      powerRequest <- controlSF -< (prevState, load)
      newState <- batteryPhysics spec initialState -< powerRequest
      delayedState <- iPre initialState -< newState
      returnA -< (newState, delayedState)
