module Main (main) where

import Control.Monad (forM_)
import Control.Parallel.Strategies (parList, r0, rdeepseq)
import qualified Data.Vector.Unboxed as V
import System.Environment (getArgs)
import System.Random (mkStdGen)

import BinomialTree
import BlackScholes
import ChunkLSM
import LSM
import Option
import ParallelLSM

main :: IO ()
main = do
  args <- getArgs
  let (chunks, nameArgs) = case args of
        "--chunks" : chunksArg : rest -> (read chunksArg, rest)
        _ -> (16, args)
  let names = if null nameArgs then ["blackScholes", "binomialTree", "lsm", "chunkLsm", "parallelLsm"] else nameArgs
  forM_ names (\name -> putStrLn (name ++ ": " ++ price chunks name))
  where
    price _ "blackScholes" = show (blackScholes Put params)
    price _ "binomialTree" = show (binomialTree Put params exerciseDates stepsPerDate)
    price _ "lsm" = show (lsm Put params exerciseDates paths (mkStdGen seed))
    price chunks "chunkLsm" = show (chunkLsm r0 r0 r0 Put params exerciseDates chunks paths (mkStdGen seed))
    price chunks "parallelStockPrices" = show (chunkLsm (parList rdeepseq) r0 r0 Put params exerciseDates chunks paths (mkStdGen seed))
    price chunks "parallelNormalEquations" = show (chunkLsm r0 (parList rdeepseq) r0 Put params exerciseDates chunks paths (mkStdGen seed))
    price chunks "parallelValues" = show (chunkLsm r0 r0 (parList rdeepseq) Put params exerciseDates chunks paths (mkStdGen seed))
    price chunks "parallelStockPricesNormalEquations" = show (chunkLsm (parList rdeepseq) (parList rdeepseq) r0 Put params exerciseDates chunks paths (mkStdGen seed))
    price chunks "parallelStockPricesValues" = show (chunkLsm (parList rdeepseq) r0 (parList rdeepseq) Put params exerciseDates chunks paths (mkStdGen seed))
    price chunks "parallelNormalEquationsValues" = show (chunkLsm r0 (parList rdeepseq) (parList rdeepseq) Put params exerciseDates chunks paths (mkStdGen seed))
    price chunks "parallelLsm" = show (parallelLsm Put params exerciseDates chunks paths (mkStdGen seed))
    price _ "forwardSimulation" = show (stockPricesSum (stockPrices params dt paths (standardNormalRows exerciseDates paths (mkStdGen seed))))
    price chunks "chunkForwardSimulation" = show (allChunkStockPricesSum (allChunkStockPrices r0 params dt exerciseDates chunks paths (mkStdGen seed)))
    price chunks "parallelForwardSimulation" = show (allChunkStockPricesSum (allChunkStockPrices (parList rdeepseq) params dt exerciseDates chunks paths (mkStdGen seed)))
    price _ name = error ("unknown algorithm: " ++ name)

    stockPricesSum sRows = sum (map (\sRow -> V.sum sRow) sRows)
    allChunkStockPricesSum sRowsPerChunk = sum (map (\sRows -> stockPricesSum sRows) sRowsPerChunk)
    dt = maturity params / fromIntegral exerciseDates

    params = Params 36 40 0.06 0.2 1
    exerciseDates = 50
    stepsPerDate = 40
    paths = 100000
    seed = 1
