module Plot 
  ( quickPlot
  , onceAnHourForADay
  , fiveMinuteBlocks
  ) 
  where

import RIO
import FRP.Yampa
import RIO.Process (exec, execSpawn)

-- Take a signal function and a CSV header and a function to convert outputs to Text,
-- and a set of input samples, and produce a quick plot using gnuplot.
quickPlot :: forall a b. (FilePath -> Text) -> SF a b -> ([b] -> Text) -> (a, [(DTime, Maybe a)]) -> IO ()
quickPlot configFn signal toCsv samples = runSimpleApp $ do
  logInfo "Writing data to results.csv ..."
  let result = embed signal samples
  writeFileUtf8 "results.csv" (toCsv result)
  logInfo "Saving plot configuration to plog.gnu ..."
  writeFileUtf8 "plot.gnu" (configFn "results.csv")
  logInfo "Launching gnuplot visualization..."
  execSpawn "gnuplot" ["plot.gnu"]

eventEvery :: Int -> Int -> a -> (a, [(DTime, Maybe a)]) 
eventEvery interval count value =
  (value, replicate count (fromIntegral interval, Just value))

onceAnHourForADay :: a -> (a, [(DTime, Maybe a)]) 
onceAnHourForADay = eventEvery 3600 24

fiveMinuteBlocks :: a -> (a, [(DTime, Maybe a)]) 
fiveMinuteBlocks = eventEvery 300 (24 * 12)
