module Signal.Battery.ControlSpec where

import SignalTest
import Signal.Battery.Physics
import Signal.Battery.Control

testBattery :: BatterySpec
testBattery = BatterySpec
  { capacity = 10
  , maxChargePower = 5
  , maxDischargePower = 5
  , efficiency = 1.0
  }

solarSoak :: ControlMode
solarSoak = solarSoakControl testBattery

loadFollowing :: ControlMode
loadFollowing = loadFollowingControl testBattery

load :: ((BatteryState, SiteLoad), [(DTime, Maybe (BatteryState, SiteLoad))])
load = ((BatteryState 0.5 0, 3),
    [ (600, Just (BatteryState 0.5 0, -4))  
    , (600, Just (BatteryState 0.5 0, -6))
    , (600, Just (BatteryState 0.5 0, 6))
    , (600, Just (BatteryState 0.7 0, -6))
    , (600, Just (BatteryState 1 0, -6))
    , (600, Just (BatteryState 0 0, 5))
    ])

tasty_solarSoak :: SignalTest (BatteryState, SiteLoad) ChargeRequest
tasty_solarSoak = 
  st "matches excess site load" solarSoak load $ \result -> do
    it "when there is excess solar it matches up to it's max charge capacity otherwise nothing" $ do
      result `shouldStartWithApprox` [0.0, 4.0, 5.0, 0.0, 5.0, 0.0, 0.0]

tasty_loadFollowing :: SignalTest (BatteryState, SiteLoad) ChargeRequest
tasty_loadFollowing = 
  st "matches excess site load" loadFollowing load $ \result -> do
    it "meets load by either charging or discharing upto it's min and max power" $ do
      result `shouldStartWithApprox` [-3.0,4.0,5.0,-5.0,5.0,0.0,0.0]
