module Probability
  ( Probability(..)
  , normalize
  , roll
  , twoRolls
  , threeDiceNaive
  , threeDice
  , rollDice
  , mode
  , rollingStonesUpTo
  , rollingStones
  , firstPlayerWinProbability
  , firstPlayerWinTable
  ) where

import Data.Array (Array, (!), listArray)
import Data.List (maximumBy)
import qualified Data.Map.Strict as M
import Data.Ord (comparing)

newtype Probability a = Probability { getProbabilities :: [(a, Double)] }
  deriving (Show)

instance Functor Probability where
  fmap f (Probability xs) = Probability [ (f a, p) | (a, p) <- xs ]

instance Applicative Probability where
  pure x = Probability [(x, 1.0)]

  Probability fs <*> Probability xs =
    Probability
      [ (f x, pf * px)
      | (f, pf) <- fs
      , (x, px) <- xs
      ]

instance Monad Probability where
  Probability xs >>= f =
    Probability
      [ (b, p * q)
      | (a, p) <- xs
      , (b, q) <- getProbabilities (f a)
      ]

normalize :: Ord a => Probability a -> Probability a
normalize (Probability xs) =
  Probability (M.toAscList (M.fromListWith (+) xs))

roll :: Probability Int
roll = Probability [ (i, 1 / 6) | i <- [1 .. 6] ]

twoRolls :: Probability Int
twoRolls = do
  a <- roll
  b <- roll
  pure (a + b)

threeDiceNaive :: Probability Int
threeDiceNaive = do
  a <- roll
  b <- roll
  c <- roll
  return (a + b + c)

threeDice :: Probability Int
threeDice = normalize threeDiceNaive

-- DP algo
rollDice :: Int -> Probability Int
rollDice n
  | n < 0 = error "negative num"
  | otherwise = table ! n
  where
    table :: Array Int (Probability Int)
    table = listArray (0, n) (pure 0 : [step k | k <- [1 .. n]])
    step :: Int -> Probability Int
    step k = normalize $ do
      s <- table ! (k - 1)
      d <- roll
      pure (s + d)

mode :: Ord a => Probability a -> (a, Double)
mode p =
  let xs = getProbabilities (normalize p)
  in maximumBy (comparing snd) xs

-- memoized table
rollingStonesUpTo :: Int -> Array Int (Probability Int)
rollingStonesUpTo maxN
  | maxN < 0 = error "negative bound"
  | otherwise = table
  where
    table :: Array Int (Probability Int)
    table = listArray (0, maxN) [dist n | n <- [0 .. maxN]]

    dist :: Int -> Probability Int
    dist 0 = pure 0
    dist n = normalize $ do
      d <- roll
      if d >= n
        then pure 1
        else (+ 1) <$> (table ! (n - d))

-- n = 1...50
rollingStones :: Array Int (Probability Int)
rollingStones = rollingStonesUpTo 50

firstPlayerWinProbability :: Int -> Double
firstPlayerWinProbability n
  | n < 0 = error "negative n"
  | otherwise =
      let table = rollingStonesUpTo n
       in sum [ p | (k, p) <- getProbabilities (table ! n), odd k ]

firstPlayerWinTable :: Int -> [(Int, Double)]
firstPlayerWinTable maxN
  | maxN < 2 = []
  | otherwise =
      let table = rollingStonesUpTo maxN
       in [ (n, sum [ p | (k, p) <- getProbabilities (table ! n), odd k ])
          | n <- [2 .. maxN]
          ]