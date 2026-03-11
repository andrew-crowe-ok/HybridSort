module Main where

import Data.List (insert)
import Criterion.Main      -- benchmarking functions
import Criterion.Types
import Control.DeepSeq     -- provides NFData and 'force' to handle Haskell's laziness
import System.Random       -- generate random test arrays
import Control.Monad       -- for helper functions like replicateM


hybridSort :: [Int] -> Int -> [Int]
hybridSort [] _  = []
hybridSort [x] _ = [x]
hybridSort xs k
    | n <= k    = foldr insert [] xs
    | otherwise = merge (hybridSort left k) (hybridSort right k)
    where
        n     = length xs
        mid   = n `div` 2
        (left, right) = splitAt mid xs


merge :: [Int] -> [Int] -> [Int]
merge xs [] = xs
merge [] ys = ys
merge lf@(x:xs) ri@(y:ys)
    | x <= y    = x : merge xs ri
    | otherwise = y : merge lf ys
    
    
main :: IO ()
main = do

    let sizes = [555, 1337, 9001]
    let ks    = [1, 2, 4, 8, 16, 32, 64]
    
    testData <- forM sizes $ \n -> do
        list <- replicateM n (randomRIO (1, 10000) :: IO Int)
        return (n, list)

    -- to prevent Haskell's laziness from interfering with accurate timing, nf (normal form) forces evaluation 
    defaultMain [
        bgroup (show n) [
            bench (show k) $ nf (\xs -> hybridSort xs k) list
            | k <- ks
        ]
        | (n, list) <- testData
      ]