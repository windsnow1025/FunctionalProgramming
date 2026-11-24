module Main (main) where

import Control.Monad (forM_)
import System.Environment (getArgs)
import System.Random (mkStdGen)

import BinomialTree
import BlackScholes
import ChunkLSM
import LSM
import Option

main :: IO ()
main = do
  args <- getArgs
  let (chunks, nameArgs) = case args of
        "--chunks" : chunksArg : rest -> (read chunksArg, rest)
        _ -> (16, args)
  let names = if null nameArgs then ["blackScholes", "binomialTree", "lsm", "chunkLsm"] else nameArgs
  forM_ names (\name -> putStrLn (name ++ ": " ++ price chunks name))
  where
    price _ "blackScholes" = show (blackScholes Put params)
    price _ "binomialTree" = show (binomialTree Put params exerciseDates stepsPerDate)
    price _ "lsm" = show (lsm Put params exerciseDates paths (mkStdGen seed))
    price chunks "chunkLsm" = show (chunkLsm Put params exerciseDates chunks paths (mkStdGen seed))
    price _ name = error ("unknown algorithm: " ++ name)

    params = Params 36 40 0.06 0.2 1
    exerciseDates = 50
    stepsPerDate = 40
    paths = 100000
    seed = 1
