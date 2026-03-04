module Main where

import Probability
import Text.Printf (printf)

main :: IO ()
main = do
  putStrLn "normalize twoRolls ="
  print (normalize twoRolls)

  putStrLn "\n(rollDice 100) ="
  print (mode (rollDice 100))

  putStrLn "\nwin probabilities:"
  mapM_ printLine (firstPlayerWinTable 50)
  where
    printLine :: (Int, Double) -> IO ()
    printLine (n, p) = printf "%2d: %.2f%%\n" n (100 * p)