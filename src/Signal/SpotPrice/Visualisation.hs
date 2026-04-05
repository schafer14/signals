module Signal.SpotPrice.Visualisation
  ( plot 
  )
  where

import RIO
import qualified RIO.Text as T
import Plot
import Signal.SpotPrice

plot :: IO ()
plot = quickPlot
  plotConfig
  wholesalePrice
  asCsv
  (fiveMinuteBlocks () )
  

asCsv :: [Double] -> Text
asCsv points = T.unlines $
  "Price" : 
  [T.pack $ show p <> "," 
   | p <- points]

plotConfig :: FilePath -> Text
plotConfig csvPath =
  T.pack $ unlines
        [ "set datafile separator ','"
        , "set title 'Price Simulation - 24 Hour Cycle'"
        , "set xlabel 'Hour of Day'"
        , "set ylabel 'Spot Price'"
        , "set grid"
        , "set key outside right"
        -- , "set xrange [0:23]"
        -- , "set xtics 0,2,23"
        , ""
        , "set ylabel '$/kWh'"
        , ""
        , "plot '" <> csvPath <> "' using 0:1 with lines ls 1 title 'Price'"
        , ""
        , "pause -1 'Press Enter to close'"
        ]
  
