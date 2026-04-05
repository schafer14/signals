module Signal.Load 
  ( siteLoad )
  where

import RIO
import FRP.Yampa
import Data.Fixed (mod')

type SiteLoad = Double -- kW

siteLoad :: SF () SiteLoad
siteLoad = proc _ -> do
  t <- time -< ()
  let hourOfDay = (t / 3600) `mod'` 24
      load = case hourOfDay of
        h | h < 6          -> 2.0  -- low overnight load
          | h < 9          -> 2.0 + (h - 6) * 1.0  -- morning ramp
          | h < 17         -> 5.0  -- daytime load
          | h < 22         -> 5.0 + (h - 17) * 1.5  -- evening peak
          | otherwise      -> 3.0 + (22 - h) * 0.5  -- evening decay
  returnA -< load
