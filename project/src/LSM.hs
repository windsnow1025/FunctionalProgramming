-- | Least-squares Monte Carlo method of Longstaff and Schwartz.
module LSM
  ( nextStockPrice
  , standardNormalRows
  , stockPrices
  , discountRow
  , inTheMoneyPaths
  , normalEquations
  , regressionCoefficients
  , estimatedContinuationValue
  , decide
  , decideRow
  , maturityStepBack
  , stepBack
  , priceAndStandardError
  , estimatedOptionPrice
  , lsm
  ) where

import Control.Monad (replicateM)
import Data.List (scanl')
import qualified Data.Vector.Unboxed as V
import Linear (M33, V3 (..), inv33, (!*))
import System.Random (StdGen)
import System.Random.MWC.Distributions (standard)
import System.Random.Stateful (runStateGen_)

import Option

nextStockPrice :: Params -> Double -> Double -> Double -> Double
-- S(t + Δt) = S(t) e^((r - σ² / 2) Δt + σ √Δt Z)
nextStockPrice (Params _ _ r sigma _) dt s z = s * exp ((r - sigma * sigma / 2) * dt + sigma * sqrt dt * z)

standardNormalRows :: Int -> Int -> StdGen -> [V.Vector Double]
-- Z
standardNormalRows steps paths gen = runStateGen_ gen (\stateGen -> replicateM steps (V.replicateM paths (standard stateGen)))

stockPrices :: Params -> Double -> Int -> [V.Vector Double] -> [V.Vector Double]
-- Sᵢ(t) for t = Δt, ..., T
stockPrices params dt paths zRows = drop 1 (scanl' nextStockPrices initialStockPrices zRows)
  where
    -- Sᵢ(0) = S(0)
    initialStockPrices = V.replicate paths (spot params)
    -- Sᵢ(t + Δt) from Sᵢ(t)
    nextStockPrices sRow zRow = V.zipWith (\s z -> nextStockPrice params dt s z) sRow zRow

discountRow :: Params -> Double -> V.Vector Double -> V.Vector Double
-- e^(-rΔt) Vᵢ(t)
discountRow params dt vRow = V.map (\v -> exp (-rate params * dt) * v) vRow

inTheMoneyPaths :: OptionType -> Params -> V.Vector Double -> V.Vector Double -> (V.Vector Double, V.Vector Double)
-- (x⁽ⁱ⁾, y⁽ⁱ⁾) for i ∈ I
inTheMoneyPaths optionType params sRow vRow = (xs, ys)
  where
    -- I = {i : g(Sᵢ(t)) > 0}
    inTheMoney = V.filter (\(s, _) -> payoff optionType params s > 0) (V.zip sRow vRow)
    -- x⁽ⁱ⁾ = Sᵢ(t) / K
    xs = V.map (\(s, _) -> s / strike params) inTheMoney
    -- y⁽ⁱ⁾ = Vᵢ(t)
    ys = V.map (\(_, v) -> v) inTheMoney

normalEquations :: V.Vector Double -> V.Vector Double -> (M33 Double, V3 Double)
-- [ |I|     Σx⁽ⁱ⁾   Σx⁽ⁱ⁾² ] [ θ̂₀ ]   [ Σy⁽ⁱ⁾       ]
-- [ Σx⁽ⁱ⁾   Σx⁽ⁱ⁾²  Σx⁽ⁱ⁾³ ] [ θ̂₁ ] = [ Σx⁽ⁱ⁾ y⁽ⁱ⁾  ]
-- [ Σx⁽ⁱ⁾²  Σx⁽ⁱ⁾³  Σx⁽ⁱ⁾⁴ ] [ θ̂₂ ]   [ Σx⁽ⁱ⁾² y⁽ⁱ⁾ ]
normalEquations xs ys = (matrix, rightSide)
  where
    matrix =
      V3
        (V3 (sumX 0) (sumX 1) (sumX 2))
        (V3 (sumX 1) (sumX 2) (sumX 3))
        (V3 (sumX 2) (sumX 3) (sumX 4))
    rightSide = V3 (sumXY 0) (sumXY 1) (sumXY 2)
    sumX :: Int -> Double
    sumX power = V.sum (V.map (\x -> x ^ power) xs)
    sumXY :: Int -> Double
    sumXY power = V.sum (V.zipWith (\x y -> x ^ power * y) xs ys)

regressionCoefficients :: M33 Double -> V3 Double -> V3 Double
-- θ̂₀, θ̂₁, θ̂₂
regressionCoefficients matrix rightSide = inv33 matrix !* rightSide

estimatedContinuationValue :: Params -> V3 Double -> Double -> Double
-- Ĉ(S) = θ̂₀ + θ̂₁ x + θ̂₂ x², x = S / K
estimatedContinuationValue params (V3 theta0 theta1 theta2) s = theta0 + theta1 * x + theta2 * x * x
  where
    x = s / strike params

decide :: OptionType -> Params -> Double -> V3 Double -> Double -> Double -> Double
-- Vᵢ(t - Δt) = e^(-rΔt) g(Sᵢ(t)) if i ∈ I and g(Sᵢ(t)) > Ĉ(Sᵢ(t))
-- Vᵢ(t - Δt) = e^(-rΔt) Vᵢ(t)    otherwise
decide optionType params dt coefficients s v
  | g > 0 && g > estimatedContinuationValue params coefficients s = discount * g
  | otherwise = discount * v
  where
    g = payoff optionType params s
    -- e^(-rΔt)
    discount = exp (-rate params * dt)

decideRow :: OptionType -> Params -> Double -> V3 Double -> V.Vector Double -> V.Vector Double -> V.Vector Double
decideRow optionType params dt coefficients sRow vRow = V.zipWith (\s v -> decide optionType params dt coefficients s v) sRow vRow

maturityStepBack :: OptionType -> Params -> Double -> V.Vector Double -> V.Vector Double
-- Vᵢ(T - Δt) = e^(-rΔt) g(Sᵢ(T))
maturityStepBack optionType params dt sRow = discountRow params dt (V.map (\s -> payoff optionType params s) sRow)

stepBack :: OptionType -> Params -> Double -> V.Vector Double -> V.Vector Double -> V.Vector Double
-- Vᵢ(t - Δt) from Vᵢ(t)
stepBack optionType params dt sRow vRow
  | V.length xs < 3 = discountRow params dt vRow
  | otherwise = decideRow optionType params dt coefficients sRow vRow
  where
    (xs, ys) = inTheMoneyPaths optionType params sRow vRow
    (matrix, rightSide) = normalEquations xs ys
    coefficients = regressionCoefficients matrix rightSide

priceAndStandardError :: Int -> V.Vector Double -> (Double, Double)
-- (Ŵ(S(0)), SE)
priceAndStandardError paths vRow = (price, standardError)
  where
    -- Ŵ(S(0)) = (1 / N) ΣVᵢ(0)
    price = V.sum vRow / fromIntegral paths
    -- SE = (1 / √N) √((1 / (N - 1)) Σ(Vᵢ(0) - Ŵ(S(0)))²)
    standardError = sqrt (V.sum (V.map (\v -> (v - price) * (v - price)) vRow) / fromIntegral (paths - 1)) / sqrt (fromIntegral paths)

estimatedOptionPrice :: OptionType -> Params -> Double -> Int -> [V.Vector Double] -> (Double, Double)
estimatedOptionPrice optionType params dt paths sRows = priceAndStandardError paths timeZeroVRow
  where
    lastVRow = maturityStepBack optionType params dt (last sRows)
    -- Vᵢ(0)
    timeZeroVRow = foldl' (\vRow sRow -> stepBack optionType params dt sRow vRow) lastVRow (reverse (init sRows))

lsm :: OptionType -> Params -> Int -> Int -> StdGen -> (Double, Double)
lsm optionType params exerciseDates paths gen = estimatedOptionPrice optionType params dt paths sRows
  where
    -- n = M
    n = exerciseDates
    -- Δt = T / n
    dt = maturity params / fromIntegral n
    zRows = standardNormalRows n paths gen
    sRows = stockPrices params dt paths zRows
