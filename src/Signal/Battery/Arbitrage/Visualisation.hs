{-# LANGUAGE QuasiQuotes #-}

module Signal.Battery.Arbitrage.Visualisation
  ( plot
  ) where

import RIO
import FRP.Yampa
import qualified RIO.Text as T
import Plot
import Signal.SpotPrice
import Signal.Battery.Arbitrage
import Signal.Battery.Physics
import Signal.Battery.Control
import Signal.Load
import Text.RawString.QQ (r)
import Signal.Solar hiding (Power)


plot :: IO ()
plot = quickPlot
  plotConfig
  sf
  asCsv
  (fiveMinuteBlocks ())

sf :: SF () (SiteLoad, SpotPrice, BatteryState, Power, SiteLoad)
sf = proc nothing -> do
  price <- wholesalePrice >>> arr (* 2) -< nothing
  solar <- solarGeneration typicalNSWSystem Summer >>> arr (* 1.5) -< nothing
  load <- siteLoad -< nothing
  totalLoad <- arr (\(l, s) -> l - s) -< (load, solar)
  state <- arbitrage conf spec initialState -< (totalLoad, price)
  returnA -< (load, price, state, solar, totalLoad)
  where
    spec = BatterySpec
      { capacity        = 50
      , maxChargePower     = 5
      , maxDischargePower  = 5
      , efficiency   = 0.95
      }
    initialState = BatteryState
      { soc = 0.5
      , power = 5
      }
    conf = ArbitrageConfig
      { lowThreshold    = 0.10
      , highThreshold   = 0.25
      , notBelow        = 0.20
      , notAbove        = 0.80
      , defaultControl  = SolarSoak
      }

asCsv :: [(SiteLoad, SpotPrice, BatteryState, Power, SiteLoad)] -> Text
asCsv points = T.unlines $
  "SoC,Power,Load,Price,Solar,LoadAfterSolar" : 
  [  (T.pack $ show state.soc) <> "," 
  <> (T.pack $ show state.power) <> ","
  <> (T.pack $ show load) <> ","
  <> (T.pack $ show price) <> ","
  <> (T.pack $ show solar) <> ","
  <> (T.pack $ show loadAferSolar) <> ","
   | (load, price, state, solar, loadAferSolar) <- points]

plotConfig :: FilePath -> Text
plotConfig csvPath = [r|

set datafile separator ","
set multiplot layout 3,1 title "Battery Arbitrage Behavior" font "Arial,14"

# Common settings
set grid ytics xtics

# Plot 1: Spot Price
set xlabel "Hour of Day"
set ylabel "Price ($/kWh)"
set yrange [0:*]
set format y "$%.3f"

plot 'results.csv' using 0:4 with lines lw 2 lc rgb '#0060ad' title 'Spot Price'

# Solar & Load
set xlabel "Hour of Day"
set ylabel "Load"
set yrange [0:*]
set format y "%.1f kW"

plot 'results.csv' using 0:3 with lines lw 2 lc rgb '#0060ad' title 'Load', \
     '' using 0:5 with lines lw 2 lc rgb '#FFA500' title 'Solar Generation', \
     '' using 0:6 with lines lw 2 lc rgb '#32CD32' title 'Net Load'

# Plot 2: State of Charge
set ylabel "State of Charge (%)"
set yrange [0:100]
set format y "%.0f%%"

plot 'results.csv' using 0:($1*100) with lines lw 2 lc rgb '#8B4513' title 'Battery SoC', \
      '' using 0:2 with lines lw 2 lc rgb '#2E8B57' title 'Power'

unset multiplot

pause -1 'Press Enter to close'


|]
