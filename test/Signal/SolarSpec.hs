module Signal.SolarSpec where

import SignalTest
import Signal.Solar

tasty_solarGeneration :: SignalTest Double Power
tasty_solarGeneration = 
  st "solar generation" (solarGeneration typicalNSWSystem Summer) (onceAnHourForADay 0.0) $ \result -> do
    it "produces no power at night" $ do
      result `shouldStartWithApprox`
        [ 0.0  -- Midnight
        , 0.0  -- 1am
        , 0.0  -- 2am
        , 0.0  -- 3am
        , 0.0  -- 4am
        , 0.0  -- 5am (pre-dawn)
        ]
    
    it "ramps up after sunrise" $ do
      let morning = drop 6 $ take 10 result
      morning `shouldStartWithApprox`
        [ 0.36521125476825034,1.5898150906082495,2.5669632770386785,3.424083113609549,4.121096629383084
        ]
    
    it "reaches peak around solar noon" $ do
      let midday = drop 11 $ take 14 result
      midday `shouldStartWithApprox`
        [ 4.625412247036597,4.91344872879516,4.971737808901299
        ]
    
    it "ramps down before sunset" $ do
      let evening = drop 17 $ take 21 result
      evening `shouldStartWithApprox`
        [ 3.013186624418364,2.090644632232621,1.0703464206282982,1.8292696196479937e-16
        ]
