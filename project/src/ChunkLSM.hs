-- | Least-squares Monte Carlo method of Longstaff and Schwartz over chunks of paths.
module ChunkLSM
  ( chunkGens
  , pathsPerChunk
  , chunkStockPrices
  , allChunkStockPrices
  , summedNormalEquations
  , allChunkStepBack
  , allChunkEstimatedOptionPrice
  , chunkLsm
  ) where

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

allChunkStockPrices :: Params -> Double -> Int -> Int -> Int -> StdGen -> [[V.Vector Double]]
allChunkStockPrices params dt n chunks paths gen = zipWith (\chunkPaths chunkGen -> chunkStockPrices params dt n chunkPaths chunkGen) (pathsPerChunk chunks paths) (chunkGens chunks gen)

summedNormalEquations :: [V.Vector Double] -> [V.Vector Double] -> (M33 Double, V3 Double)
summedNormalEquations xsPerChunk ysPerChunk = (sum matrices, sum rightSides)
  where
    (matrices, rightSides) = unzip (zipWith (\xs ys -> normalEquations xs ys) xsPerChunk ysPerChunk)

allChunkStepBack :: OptionType -> Params -> Double -> [V.Vector Double] -> [V.Vector Double] -> [V.Vector Double]
allChunkStepBack optionType params dt sRowPerChunk vRowPerChunk
  | inTheMoneyCount < 3 = map (\vRow -> discountRow params dt vRow) vRowPerChunk
  | otherwise = zipWith (\sRow vRow -> decideRow optionType params dt coefficients sRow vRow) sRowPerChunk vRowPerChunk
  where
    (xsPerChunk, ysPerChunk) = unzip (zipWith (\sRow vRow -> inTheMoneyPaths optionType params sRow vRow) sRowPerChunk vRowPerChunk)
    -- |I|
    inTheMoneyCount = sum (map (\xs -> V.length xs) xsPerChunk)
    (matrix, rightSide) = summedNormalEquations xsPerChunk ysPerChunk
    coefficients = regressionCoefficients matrix rightSide

allChunkEstimatedOptionPrice :: OptionType -> Params -> Double -> Int -> [[V.Vector Double]] -> (Double, Double)
allChunkEstimatedOptionPrice optionType params dt paths sRowsPerChunk = priceAndStandardError paths (V.concat timeZeroVRowPerChunk)
  where
    sRowPerChunkByTime = transpose sRowsPerChunk
    lastVRowPerChunk = map (\sRow -> maturityStepBack optionType params dt sRow) (last sRowPerChunkByTime)
    -- Vᵢ(0)
    timeZeroVRowPerChunk = foldl' (\vRowPerChunk sRowPerChunk -> allChunkStepBack optionType params dt sRowPerChunk vRowPerChunk) lastVRowPerChunk (reverse (init sRowPerChunkByTime))

chunkLsm :: OptionType -> Params -> Int -> Int -> Int -> StdGen -> (Double, Double)
chunkLsm optionType params exerciseDates chunks paths gen = allChunkEstimatedOptionPrice optionType params dt paths sRowsPerChunk
  where
    -- n = M
    n = exerciseDates
    -- Δt = T / n
    dt = maturity params / fromIntegral n
    sRowsPerChunk = allChunkStockPrices params dt n chunks paths gen
