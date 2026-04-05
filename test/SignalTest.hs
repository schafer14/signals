module SignalTest
  ( SignalTest(..)
  , st
  , eventEvery
  , onceAnHourForADay
  , shouldStartWithApprox

  , module Test.Hspec
  , module FRP.Yampa
  , module RIO
  ) where

import RIO
import FRP.Yampa hiding (after, first, second)
import Test.Tasty.Discover
import Test.Tasty.Hspec
import Test.Hspec

st :: forall a b. String -> SF a b -> (a, [(DTime, Maybe a)]) -> ([b] -> Spec) -> SignalTest a b 
st name signal events tests = SignalTest
  { test = tests
  , samples = events
  , signal = signal
  , name = name
  } 

data SignalTest a b = 
  SignalTest 
    { test    :: [b] -> Spec
    , samples :: (a, [(DTime, Maybe a)])
    , signal  :: SF a b
    , name    :: String
    }

instance Tasty (SignalTest a b) where
   tasty info SignalTest{..} = testSpec name $
      test $ embed signal samples

eventEvery :: Int -> Int -> a -> (a, [(DTime, Maybe a)]) 
eventEvery interval count value =
  (value, replicate count (fromIntegral interval, Just value))

onceAnHourForADay :: a -> (a, [(DTime, Maybe a)]) 
onceAnHourForADay = eventEvery 3600 24

approxEqual :: Double -> Double -> Double -> Bool
approxEqual tolerance x y = abs (x - y) < tolerance

-- Custom matcher for approximate list prefix
shouldStartWithApprox :: (HasCallStack) 
                      => [Double] 
                      -> [Double] 
                      -> Expectation
shouldStartWithApprox actual expected = 
  let actualPrefix = take (length expected) actual
      result = all checkValue $ zip expected actualPrefix
  in if result
     then pure ()
     else expectationFailure $ showMismatch expected actualPrefix
  where
    epsilon = 0.01  -- 1% tolerance
    checkValue (expected, actual) = 
      epsilon > abs (expected - actual)
    showMismatch  expected actual =
      "  "   ++ "expected: " ++ show expected ++
      "\n  " ++ " but got: " ++ show actual 
