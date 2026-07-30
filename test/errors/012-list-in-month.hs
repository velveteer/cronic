{-# LANGUAGE DataKinds #-}
{-# LANGUAGE RequiredTypeArguments #-}

module Main (main) where

import Cronic

main :: IO ()
main = print (cron "0 0 * jan,smarch *")
