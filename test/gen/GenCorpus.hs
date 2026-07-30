-- | Emits @test/Corpus.hs@ and its parts under @test/Corpus@. Run with
-- @cabal run cronic-gen-corpus@ from the project root. Commit the result so the
-- test suite is deterministic.
--
-- The output conforms to @fourmolu.yaml@, so a formatting pass over it is a
-- no-op.
module Main (main) where

import Control.Concurrent.Async (mapConcurrently_)
import Data.Char (toUpper)
import Data.Containers.ListUtils (nubOrd)
import Data.Either (isRight)
import Data.List (intercalate)
import Data.Text qualified as T
import System.Cron.Parser (parseCronSchedule)
import System.Directory (createDirectoryIfMissing)
import Test.QuickCheck (Gen, choose, elements, frequency, listOf1, oneof, vectorOf)
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)

corpusSize :: Int
corpusSize = 500

seed :: Int
seed = 20260729

-- | How many modules to spread the corpus over.
--
-- Residency scales with how many expressions share a module. Four parts peak
-- near 0.6 GB each, and @cabal.project@ passes @-j@ so they build in parallel.
partCount :: Int
partCount = 4

main :: IO ()
main = do
  createDirectoryIfMissing True "test/Corpus"
  mapConcurrently_ (uncurry writeFile) (render (sample corpusSize))

-- | Oversample so that @n@ distinct expressions survive deduplication.
-- 'nubOrd' keeps first-occurrence order, which the corpus depends on.
sample :: Int -> [String]
sample n = take n (nubOrd (unGen (vectorOf (n * 2) exprG) (mkQCGen seed) 30))

-------------------------------------------------------------------------------
-- generators

boundsFor :: Int -> (Int, Int)
boundsFor 0 = (0, 59)
boundsFor 1 = (0, 23)
boundsFor 2 = (1, 31)
boundsFor 3 = (1, 12)
boundsFor _ = (0, 7)

exprG :: Gen String
exprG =
  frequency
    [ (10, validG)
    , (1, aliasG)
    , (8, mutatedG)
    ]

aliasG :: Gen String
aliasG = casing =<< elements ["@yearly", "@monthly", "@weekly", "@daily", "@hourly"]

validG :: Gen String
validG = casing . unwords =<< mapM fieldG [0 .. 4]

fieldG :: Int -> Gen String
fieldG i =
  frequency
    [ (4, baseG i)
    , (2, listG i)
    , (2, stepG i)
    ]

baseG :: Int -> Gen String
baseG i =
  frequency
    [ (2, pure "*")
    , (3, numG i)
    , (2, rangeG i)
    ]

numG :: Int -> Gen String
numG i = case namesFor i of
  [] -> num
  ns -> oneof [num, elements (map snd ns)]
  where
    (lo, hi) = boundsFor i
    num = show <$> choose (lo, hi)

rangeG :: Int -> Gen String
rangeG i = do
  a <- choose (lo, hi)
  b <- choose (a, hi)
  (\x y -> x <> "-" <> y) <$> nameOrNum i a <*> nameOrNum i b
  where
    (lo, hi) = boundsFor i

nameOrNum :: Int -> Int -> Gen String
nameOrNum i n
  | Just nm <- lookup n (namesFor i) = elements [show n, nm]
  | otherwise = pure (show n)

listG :: Int -> Gen String
listG i = do
  n <- choose (2, 4 :: Int)
  xs <- vectorOf n (baseG i)
  pure (intercalate "," xs)

stepG :: Int -> Gen String
stepG i = do
  b <- oneof [pure "*", rangeG i, numG i]
  n <- choose (max 1 lo, hi)
  pure (b <> "/" <> show n)
  where
    (lo, hi) = boundsFor i

months :: [String]
months = ["jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sep", "oct", "nov", "dec"]

days :: [String]
days = ["mon", "tue", "wed", "thu", "fri", "sat", "sun"]

namesFor :: Int -> [(Int, String)]
namesFor 3 = zip [1 ..] months
namesFor 4 = zip [1 ..] days
namesFor _ = []

casing :: String -> Gen String
casing s = frequency [(6, pure s), (1, pure (map toUpper s))]

-------------------------------------------------------------------------------
-- mutations

mutatedG :: Gen String
mutatedG =
  oneof
    [ outOfRangeG
    , fieldCountG
    , separatorG
    , badStepG
    , invertedRangeG
    , junkG
    ]

outOfRangeG :: Gen String
outOfRangeG = do
  i <- choose (0, 4)
  n <- choose (hiOf i + 1, hiOf i + 200)
  fs <- mapM fieldG [0 .. 4]
  pure (unwords (replaceAt i (show (n :: Int)) fs))
  where
    hiOf = snd . boundsFor

fieldCountG :: Gen String
fieldCountG = do
  n <- elements [1, 2, 3, 4, 6, 7]
  fs <- mapM (fieldG . min 4) [0 .. n - 1]
  pure (unwords fs)

separatorG :: Gen String
separatorG = do
  fs <- mapM fieldG [0 .. 4]
  sep <- elements ["  ", "\t", "", ";", " , "]
  i <- choose (0, 3 :: Int)
  -- The four separators sit between the five fields, so only the last field
  -- is not followed by one.
  let (front, end) = splitAt 4 fs
      seps = replaceAt i sep (replicate 4 " ")
  pure (concat (zipWith (<>) front seps <> end))

badStepG :: Gen String
badStepG = do
  i <- choose (0, 4)
  b <- baseG i
  n <- elements [0, 90, 100, 61]
  fs <- mapM fieldG [0 .. 4]
  pure (unwords (replaceAt i (b <> "/" <> show (n :: Int)) fs))

invertedRangeG :: Gen String
invertedRangeG = do
  i <- choose (0, 4)
  let (lo, hi) = boundsFor i
  a <- choose (lo + 1, hi)
  b <- choose (lo, a - 1)
  fs <- mapM fieldG [0 .. 4]
  pure (unwords (replaceAt i (show a <> "-" <> show b) fs))

junkG :: Gen String
junkG =
  oneof
    [ pure ""
    , (<> " ") <$> validG
    , (" " <>) <$> validG
    , (<> "x") <$> validG
    , elements ["@reboot", "@annually", "@", "* * * *  *", "*,", "-", "/"]
    , listOf1 (elements "*/,-0123456789abc @")
    ]

replaceAt :: Int -> a -> [a] -> [a]
replaceAt i x xs = [if j == i then x else y | (j, y) <- zip [0 ..] xs]

-------------------------------------------------------------------------------
-- rendering

-- | The aggregate module and one part per chunk, as @(path, contents)@.
render :: [String] -> [(FilePath, String)]
render exprs =
  ("test/Corpus.hs", aggregate names)
    : [ ("test/Corpus/" <> name <> ".hs", part name chunk)
      | (name, chunk) <- zip names chunks
      ]
  where
    chunks = chunksOf (ceilDiv (length exprs) partCount) exprs
    names = ["Part" <> show i | i <- [1 .. length chunks]]

aggregate :: [String] -> String
aggregate names =
  unlines $
    [ generatedBy
    , "module Corpus (verdicts, values) where"
    , ""
    ]
      <> ["import Corpus." <> n <> " qualified as " <> n | n <- names]
      <> [ "import Cronic (CronSchedule)"
         , ""
         , "-- | @(expression, does cronic accept it)@, decided at compile time."
         , "verdicts :: [(String, Bool)]"
         , "verdicts = " <> joinOf "verdicts"
         , ""
         , "-- | Every expression @cron@ accepts, reified by cronic."
         , "values :: [(String, CronSchedule)]"
         , "values = " <> joinOf "values"
         ]
  where
    joinOf field = intercalate " <> " [n <> "." <> field | n <- names]

part :: String -> [String] -> String
part name exprs =
  unlines $
    [ "{-# LANGUAGE RequiredTypeArguments #-}"
    , ""
    , generatedBy
    , "module Corpus." <> name <> " (verdicts, values) where"
    , ""
    , "import Cronic"
    , ""
    , "verdicts :: [(String, Bool)]"
    , "verdicts ="
    ]
      <> listLit [(lit e, verdict e ok) | (e, ok) <- tagged]
      <> [ ""
         , "values :: [(String, CronSchedule)]"
         , "values ="
         ]
      <> listLit [(lit e, "cron " <> lit e) | (e, True) <- tagged]
  where
    -- The oracle runs once per expression, and both lists read its verdict.
    tagged = [(e, isRight (parseCronSchedule (T.pack e))) | e <- exprs]

    {- Each type-level parse is expensive, so ask for one per expression. An
    accepted expression is already parsed by its @values@ entry, so only the
    rejected ones need @isValidCron@. -}
    verdict _ True = "True"
    verdict e False = "isValidCron " <> lit e

generatedBy :: String
generatedBy = "-- | Generated by @cabal run cronic-gen-corpus@. Do not edit."

ceilDiv :: Int -> Int -> Int
ceilDiv a b = (a + b - 1) `div` b

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = case splitAt n xs of
  (chunk, rest) -> chunk : chunksOf n rest

-- | @column-limit@ from @fourmolu.yaml@.
columnLimit :: Int
columnLimit = 120

-- | A list of pairs, laid out the way fourmolu would: one element per line,
-- except that an element overrunning the column limit is broken across three,
-- leaving its separating comma alone on the preceding line.
listLit :: [(String, String)] -> [String]
listLit [] = ["  []"]
listLit (e : es) = first e <> concatMap rest es <> ["  ]"]
  where
    first (a, b)
      | fits a b = ["  [ " <> pair a b]
      | otherwise = ["  [ ( " <> a, "    , " <> b, "    )"]

    rest (a, b)
      | fits a b = ["  , " <> pair a b]
      | otherwise = ["  ,", "    ( " <> a, "    , " <> b, "    )"]

    pair a b = "(" <> a <> ", " <> b <> ")"
    fits a b = length ("  , " <> pair a b) <= columnLimit

lit :: String -> String
lit = show
