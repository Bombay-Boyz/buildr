module Demo.Analytics
  ( summarizeMetrics
  , calculateAverage
  ) where

import Demo.Types (Metric (..))

summarizeMetrics :: [Metric] -> (Double, Double)
summarizeMetrics ms = (calculateTotal ms, calculateAverage ms)

calculateTotal :: [Metric] -> Double
calculateTotal = sum . map metricValue

calculateAverage :: [Metric] -> Double
calculateAverage [] = 0.0
calculateAverage ms = calculateTotal ms / fromIntegral (length ms)
