module Main where

import Relude
import Vikunja (defaultOptions, nextWeekBucket, rollover, todayBucket, tomorrowBucket, weekBucket)

main ∷ IO ()
main = do
  opts ← defaultOptions
  getArgs >>= \case
    ["day"] → rollover opts todayBucket tomorrowBucket
    ["week"] → rollover opts weekBucket nextWeekBucket
    _ → die "Usage: vikunja-rollover day|week"
