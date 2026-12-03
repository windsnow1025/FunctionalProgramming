-- | Least-squares Monte Carlo method of Longstaff and Schwartz over chunks of paths.
module ChunkLSM
  ( chunkGens
  , pathsPerChunk
  , chunkStockPrices
  , allChunkStockPrices
  , chunkNormalEquations
  , allChunkStepBack
  , allChunkEstimatedOptionPrice
  , chunkLsm
  ) where

import Control.Parallel.Strategies (Strategy, withStrategy)
import Data.List (transpose, unfoldr)
import qualified Data.Vector.Unboxed as V
import Linear (M33, V3)
import System.Random (StdGen, split)

import LSM
import Option

chunkGens :: Int -> StdGen -> [StdGen]
chunkGens chunks gen = take chunks (unfoldr (\g -> Just (split g)) gen)

pathsPerChunk :: Int -> Int -> [Int]
pathsPerChunk chunks paths = largerChunks ++ smallerChunks
  where
    (quotient, remainder) = paths `divMod` chunks
    largerChunks = replicate remainder (quotient + 1)
    smallerChunks = replicate (chunks - remainder) quotient

chunkStockPrices :: Params -> Double -> Int -> Int -> StdGen -> [V.Vector Double]
chunkStockPrices params dt n chunkPaths chunkGen = stockPrices params dt chunkPaths zRows
  where
    zRows = standardNormalRows n chunkPaths chunkGen

allChunkStockPrices :: Strategy [[V.Vector Double]] -> Params -> Double -> Int -> Int -> Int -> StdGen -> [[V.Vector Double]]
allChunkStockPrices strategy params dt n chunks paths gen = withStrategy strategy sRowsPerChunk
  where
    sRowsPerChunk = zipWith (\chunkPaths chunkGen -> chunkStockPrices params dt n chunkPaths chunkGen) (pathsPerChunk chunks paths) (chunkGens chunks gen)

chunkNormalEquations :: OptionType -> Params -> V.Vector Double -> V.Vector Double -> (Int, M33 Double, V3 Double)
chunkNormalEquations optionType params sRow vRow = (V.length xs, matrix, rightSide)
  where
    (xs, ys) = inTheMoneyPaths optionType params sRow vRow
    (matrix, rightSide) = normalEquations xs ys

allChunkStepBack :: Strategy [(Int, M33 Double, V3 Double)] -> Strategy [V.Vector Double] -> OptionType -> Params -> Double -> [V.Vector Double] -> [V.Vector Double] -> [V.Vector Double]
allChunkStepBack normalEquationsStrategy valuesStrategy optionType params dt sRowPerChunk vRowPerChunk
  | inTheMoneyCount < 3 = withStrategy valuesStrategy discountedVRowPerChunk
  | otherwise = withStrategy valuesStrategy decidedVRowPerChunk
  where
    normalEquationsPerChunk = zipWith (\sRow vRow -> chunkNormalEquations optionType params sRow vRow) sRowPerChunk vRowPerChunk
    (inTheMoneyCounts, matrices, rightSides) = unzip3 (withStrategy normalEquationsStrategy normalEquationsPerChunk)
    -- |I|
    inTheMoneyCount = sum inTheMoneyCounts
    coefficients = regressionCoefficients (sum matrices) (sum rightSides)
    discountedVRowPerChunk = map (\vRow -> discountRow params dt vRow) vRowPerChunk
    decidedVRowPerChunk = zipWith (\sRow vRow -> decideRow optionType params dt coefficients sRow vRow) sRowPerChunk vRowPerChunk

allChunkEstimatedOptionPrice :: Strategy [(Int, M33 Double, V3 Double)] -> Strategy [V.Vector Double] -> OptionType -> Params -> Double -> Int -> [[V.Vector Double]] -> (Double, Double)
allChunkEstimatedOptionPrice normalEquationsStrategy valuesStrategy optionType params dt paths sRowsPerChunk = priceAndStandardError paths (V.concat timeZeroVRowPerChunk)
  where
    sRowPerChunkByTime = transpose sRowsPerChunk
    maturityStepBackPerChunk = map (\sRow -> maturityStepBack optionType params dt sRow) (last sRowPerChunkByTime)
    lastVRowPerChunk = withStrategy valuesStrategy maturityStepBackPerChunk
    -- Vᵢ(0)
    timeZeroVRowPerChunk = foldl' (\vRowPerChunk sRowPerChunk -> allChunkStepBack normalEquationsStrategy valuesStrategy optionType params dt sRowPerChunk vRowPerChunk) lastVRowPerChunk (reverse (init sRowPerChunkByTime))

chunkLsm :: Strategy [[V.Vector Double]] -> Strategy [(Int, M33 Double, V3 Double)] -> Strategy [V.Vector Double] -> OptionType -> Params -> Int -> Int -> Int -> StdGen -> (Double, Double)
chunkLsm stockPricesStrategy normalEquationsStrategy valuesStrategy optionType params exerciseDates chunks paths gen = allChunkEstimatedOptionPrice normalEquationsStrategy valuesStrategy optionType params dt paths sRowsPerChunk
  where
    -- n = M
    n = exerciseDates
    -- Δt = T / n
    dt = maturity params / fromIntegral n
    sRowsPerChunk = allChunkStockPrices stockPricesStrategy params dt n chunks paths gen
