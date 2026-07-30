{-# LANGUAGE RequiredTypeArguments #-}

module Main (main) where

import Data.Either (isRight)
import Data.Text qualified as T
import Data.Time
  ( TimeOfDay (..)
  , UTCTime (..)
  , fromGregorian
  , timeOfDayToTime
  )
import System.Cron (nextMatch, scheduleMatches)
import Test.Tasty
import Test.Tasty.HUnit

import Corpus (values, verdicts)
import Cronic
import Cronic.Indexed

main :: IO ()
main = defaultMain (testGroup "cronic" [differential, corpusValues, validity, smoke, indexed])

-------------------------------------------------------------------------------

-- | @cron@'s own parser, the oracle every test here compares against.
oracle :: String -> Either String CronSchedule
oracle = parseCronAtRuntime . T.pack

-- | Every expression in the corpus is accepted by cronic exactly when @cron@
-- accepts it.
differential :: TestTree
differential =
  testCase ("differential corpus (" <> show (length verdicts) <> " expressions)") $
    mapM_ one verdicts
  where
    one (expr, cronicAccepts) =
      assertEqual
        ("verdict for " <> show expr)
        (isRight (oracle expr))
        cronicAccepts

-- | And where both accept, they build the same schedule.
corpusValues :: TestTree
corpusValues =
  testCase ("corpus values (" <> show (length values) <> " expressions)") $
    mapM_ one values
  where
    one (expr, sched) =
      assertEqual
        ("value for " <> show expr)
        (oracle expr)
        (Right sched)

-- | The corpus only ever rejects, so the accepting branch is decided here.
validity :: TestTree
validity =
  testCase "isValidCron decides both ways" $ do
    assertBool "0 3 * * *" (isValidCron "0 3 * * *")
    assertBool "@daily" (isValidCron "@daily")
    assertBool "jan-mar/2" (isValidCron "0 0 * jan-mar/2 *")
    assertBool "not 99 * * * *" (not (isValidCron "99 * * * *"))
    assertBool "not @reboot" (not (isValidCron "@reboot"))

-------------------------------------------------------------------------------

smoke :: TestTree
smoke =
  testGroup
    "against System.Cron"
    [ testCase "scheduleMatches" $ do
        assertBool
          "03:00 matches 0 3 * * *"
          (scheduleMatches (cron "0 3 * * *") (at 3 0))
        assertBool
          "03:01 does not match 0 3 * * *"
          (not (scheduleMatches (cron "0 3 * * *") (at 3 1)))
        assertBool
          "00:15 matches */5 * * * *"
          (scheduleMatches (cron "*/5 * * * *") (at 0 15))
    , testCase "nextMatch agrees with the runtime parse" $
        mapM_
          sameNext
          [ ("0 3 * * *", cron "0 3 * * *")
          , ("*/5 * * * *", cron "*/5 * * * *")
          , ("0 0 1 1 *", cron "0 0 1 1 *")
          , ("@daily", cron "@daily")
          , ("15,45 * * * *", cron "15,45 * * * *")
          ]
    ]
  where
    at h m = UTCTime (fromGregorian 2026 7 29) (timeOfDayToTime (TimeOfDay h m 0))
    sameNext (expr, compiled) = do
      parsed <-
        either
          (assertFailure . show)
          pure
          (oracle expr)
      assertEqual
        ("nextMatch for " <> expr)
        (nextMatch parsed (at 0 0))
        (nextMatch compiled (at 0 0))

indexed :: TestTree
indexed =
  testCase "Cronic.Indexed carries the schedule in the index" $
    assertEqual "" (cron "*/5 * * * *") (toCronSchedule everyFiveMin)
  where
    everyFiveMin :: Cron (SchedOf "*/5 * * * *")
    everyFiveMin = cronI "*/5 * * * *"
