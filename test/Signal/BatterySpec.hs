module Signal.BatterySpec where

import SignalTest
import Signal.Battery.Physics
import Signal.Battery.Control
import Signal.Battery

testBattery :: BatterySpec
testBattery = BatterySpec
  { capacity = 10
  , maxChargePower = 5
  , maxDischargePower = 5
  , efficiency = 1.0  -- Perfect efficiency for easier testing
  }

initialState :: BatteryState
initialState = BatteryState 0.5 0  -- Start at 50%

-- Solar soak scenario: excess solar then consuming
solarSoakScenario :: ((SiteLoad, Event Control), [(DTime, Maybe (SiteLoad, Event Control))])
solarSoakScenario = ((-6.0, noEvent),  -- Start with 6kW excess
  [ (600, Just (-6.0, noEvent))   -- 10 min at 6kW excess (charges at 5kW max)
  , (600, Just (-6.0, noEvent))
  , (600, Just (-6.0, noEvent))
  , (600, Just (-6.0, noEvent))
  , (600, Just (-6.0, noEvent))
  , (600, Just (-6.0, noEvent))   -- 1 hour total: +5kWh
  , (600, Just (5.0, noEvent))    -- Switch to consuming
  , (600, Just (5.0, noEvent))    -- Should NOT discharge
  ])

tasty_solarSoakSimulator :: SignalTest (SiteLoad, Event Control) BatteryState
tasty_solarSoakSimulator = 
  st "solar soak mode" (battery testBattery initialState SolarSoak) solarSoakScenario $ \result -> do
    it "charges during excess solar but doesn't discharge during consumption" $ do
      let socs = map soc result
      socs `shouldStartWithApprox`
        [ 0.50   -- Start
        , 0.58   -- After 10min charging
        , 0.67
        , 0.75
        , 0.83
        , 0.92
        , 1.00   -- After 1hr charging
        , 1.00   -- Consuming but not discharging
        , 1.00   -- Still not discharging
        ]

-- Load following scenario
loadFollowingScenario :: ((SiteLoad, Event Control), [(DTime, Maybe (SiteLoad, Event Control))])
loadFollowingScenario = ((5.0, noEvent),  -- Start consuming 5kW
  [ (600, Just (5.0, noEvent))    -- Discharge at 5kW
  , (600, Just (5.0, noEvent))
  , (600, Just (-6.0, noEvent))   -- Switch to excess solar
  , (600, Just (-6.0, noEvent))   -- Charge at 5kW
  , (600, Just (-6.0, noEvent))   -- 30min: +2.5kWh
  ])

tasty_loadFollowingSimulator :: SignalTest (SiteLoad, Event Control) BatteryState
tasty_loadFollowingSimulator = 
  st "load following mode" (battery testBattery initialState LoadFollowing) loadFollowingScenario $ \result -> do
    it "charges on excess and discharges on consumption" $ do
      let socs = map soc result
      socs `shouldStartWithApprox`
        [ 0.50   -- Start
        , 0.42   -- After 10min discharge
        , 0.33   -- After 20min
        , 0.25   -- After 30min
        , 0.33   -- After 10min charge
        , 0.42   -- After 20min charge  
        , 0.50   -- Back to starting point (30min discharge, 30min charge)
        ]

-- Mode switching scenario
modeSwitchScenario :: ((SiteLoad, Event Control), [(DTime, Maybe (SiteLoad, Event Control))])
modeSwitchScenario = ((-6.0, noEvent),  
  [ (600, Just (-6.0, noEvent))        
  , (600, Just (-6.0, noEvent))
  , (600, Just (5.0, Event LoadFollowing))                      
  , (600, Just (5.0, noEvent))           
  , (600, Just (5.0, noEvent))          
  , (600, Just (5.0, noEvent))
  , (600, Just (5.0, noEvent))
  ])

tasty_modeSwitching :: SignalTest (SiteLoad, Event Control) BatteryState
tasty_modeSwitching = 
  st "mode switching" (battery testBattery initialState SolarSoak) modeSwitchScenario $ \result -> do
    it "switches between modes while maintaining state continuity" $ do
      let socs = map soc result
      socs `shouldStartWithApprox`
        [ 0.50   -- Start (SolarSoak)
        , 0.58   -- Charging
        , 0.67   
        , 0.75   -- After 30min charge
        , 0.67   -- Switched to LoadFollowing, starts discharging
        , 0.58   -- Continuing discharge
        , 0.50   -- Back to start (symmetrical)
        ]
    
    it "power output changes with mode" $ do
      let powers = map power result
      powers `shouldStartWithApprox`
        [ 5.0    -- Charging at max
        , 5.0
        , 5.0
        , 0
        , -5.0   -- After mode switch: discharging
        , -5.0
        , -5.0
        , -5.0
        ]

-- Edge case: switching modes when battery is full
fullBatterySwitchScenario :: ((SiteLoad, Event Control), [(DTime, Maybe (SiteLoad, Event Control))])
fullBatterySwitchScenario = ((-6.0, noEvent),
  [ (3600, Just (-6.0, noEvent))                  -- Charge for 1hr to full
  , (600, Just (-6.0, Event LoadFollowing))       -- Switch to LoadFollowing while full
  , (600, Just (-6.0, noEvent))                   -- Still excess solar
  , (600, Just (5.0, noEvent))                    -- Now consuming
  , (600, Just (5.0, noEvent))                    -- Now consuming
  , (600, Just (5.0, noEvent))                    -- Now consuming
  ])

tasty_fullBatteryModeSwitch :: SignalTest (SiteLoad, Event Control) BatteryState
tasty_fullBatteryModeSwitch = 
  st "mode switch when battery full" (battery testBattery initialState SolarSoak) fullBatterySwitchScenario $ \result -> do
    it "maintains full charge across mode switch" $ do
      let socs = map soc result
      socs `shouldStartWithApprox`
        [ 0.50
        , 1.00   -- Full after 1 hour
        , 1.00   -- Mode switch, still full
        , 1.00   -- Excess solar but already full
        , 1.00   -- Now discharging
        , 0.92   -- Now discharging
        , 0.83   -- Now discharging
        ]
