-- | Parallel least-squares Monte Carlo method of Longstaff and Schwartz.
module ParallelLSM (parallelLsm) where

import Control.Parallel.Strategies (parList, rdeepseq)
import System.Random (StdGen)

import ChunkLSM
import Option

parallelLsm :: OptionType -> Params -> Int -> Int -> Int -> StdGen -> (Double, Double)
parallelLsm optionType params exerciseDates chunks paths gen = chunkLsm (parList rdeepseq) (parList rdeepseq) (parList rdeepseq) optionType params exerciseDates chunks paths gen
