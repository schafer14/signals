module Signal.Battery.Arbitrage 
  ( arbitrageControl
  , arbitrage
  , ArbitrageConfig(..)
  )
  where

import RIO
import FRP.Yampa
import Signal.Battery.Physics
import Signal.SpotPrice
import Signal.Battery.Control
import Signal.Battery

data ArbitrageConfig = ArbitrageConfig
  { lowThreshold    :: Double -- $/kWh when to charge
  , highThreshold   :: Double -- $/kWh when to discharge
  , notBelow        :: Double -- minimum SoC to maintain 0 .. 1
  , notAbove        :: Double -- maximum SoC to maintain 0 .. 1
  , defaultControl  :: Control -- default control mode when not arbitraging
  } deriving (Show, Eq)

arbitrage :: ArbitrageConfig -> BatterySpec -> BatteryState -> SF (SiteLoad, SpotPrice) BatteryState
arbitrage conf spec initialState = 
  let batteryController = battery spec initialState conf.defaultControl
  in loop $ proc ((load, price), bs) -> do
    controlEvent <- arbitrageControl spec conf -< (bs, price)

    newState <- batteryController -< (load, controlEvent)
    delayedState <- iPre initialState -< newState

    returnA -< (newState, delayedState)

-- | Simple arbitrage control strategy: creates a event stream of control changes
-- based on spot price thresholds and battery state of charge.
arbitrageControl :: BatterySpec -> ArbitrageConfig -> SF (BatteryState, SpotPrice) (Event Control)
arbitrageControl spec conf = proc (state, price) -> do
  let newControl = decideControl state price
  
  controlChange <- edgeBy (\old new -> if old /= new then Just new else Nothing) conf.defaultControl -< newControl
  
  returnA -< controlChange
  where
    decideControl state price
      | price < conf.lowThreshold && state.soc < conf.notAbove  = Charging spec.maxChargePower
      | price > conf.highThreshold && state.soc > conf.notBelow = Discharging spec.maxDischargePower
      | otherwise                                               = conf.defaultControl
