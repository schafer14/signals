module Signal.Battery.PhysicsSpec where

import SignalTest
import Signal.Battery.Physics

testBattery :: BatterySpec
testBattery = BatterySpec
  { capacity = 10
  , maxChargePower = 5
  , maxDischargePower = 5
  , efficiency = 1.0
  }

testBatteryState :: BatteryState
testBatteryState = BatteryState
  { soc = 0.5
  , power = 0
  }

testSF :: SF PowerRequest BatteryState
testSF = batteryAtXPercentSF 0.5

batteryAtXPercentSF :: Double -> SF PowerRequest BatteryState
batteryAtXPercentSF x = batteryPhysics testBattery testBatteryState
  { soc = x }

tasty_batteryPhysics :: SignalTest PowerRequest BatteryState
tasty_batteryPhysics = 
  st "charging at 2 kW" testSF (onceAnHourForADay 2.0) $ \result -> do
    it "charges at 2 kW for 4 hours to reach 100% state of charge" $ do
      map soc result `shouldStartWithApprox` [0.5, 0.7, 0.9, 1.0, 1.0]

tasty_dischargeBatteryPhysics :: SignalTest PowerRequest BatteryState
tasty_dischargeBatteryPhysics = 
  st "dishcharging at 2 kW" testSF (onceAnHourForADay $ -2.0) $ \result -> do
    it "discharges at 2 kW for 4 hours to reach 0% state of charge" $ do
      map soc result `shouldStartWithApprox` [0.5, 0.3, 0.1, 0.0, 0.0]

tasty_overCharge :: SignalTest PowerRequest BatteryState
tasty_overCharge = 
  st "requesting a charge at 7 kW" (batteryAtXPercentSF 0) (onceAnHourForADay $ 7) $ \result -> do
    it "charges at the max charge rate" $ do
      map soc result `shouldStartWithApprox` [0.0, 0.5, 1.0]
