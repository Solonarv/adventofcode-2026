module Day02 where

import AOC.Solution

import ParsingPrelude
import Data.Finite
import Util
import qualified Data.Map.Strict as Map

solution :: Solution [Color] Int Int
solution = Solution
  { decodeInput = many parseColor
  , solveA = defSolver { solve = Just . distanceTraveled }
  , solveB = defSolver { solve = Just . maximalDistance }
  , tests =
    [ "obbvb"
      :=> [(PartA, "16")]
    , "roygbv"
      :=> [(PartA, "11")]
    , "vbgyor"
      :=> [(PartA, "30")]
    , "vvvvvv"
      :=> [(PartA, "35")]
    , "rybryb"
      :=> [(PartB, "32")]
    , "vrvbvg"
      :=> [(PartB, "33")]
    , "groovyyoyo"
      :=> [(PartB, "55")]
    , "roygbvroygbvroygbv"
      :=> [(PartB, "103")]
    ]
  }

type Color = Finite 6

parseColor :: Parser Color
parseColor = asum [e <$ char c | (e,c) <- zip [0..5] "roygbv"]

diff :: Color -> Color -> Int
diff x y = unwrapPositive (y - x) where
  unwrapPositive = \case
    0 -> 6
    n -> fromIntegral n

distanceTraveled :: [Color] -> Int
distanceTraveled = go 0 0 where
  go _ dist [] = dist
  go !cur !dist (x:xs) = go x (dist + diff cur x) xs

maximalDistance :: [Color] -> Int
maximalDistance cs = let
  -- It is optimal to reorder the instructions into blocks all one color
  -- so we only need to know how many copies of each are available.
  available = getFreqs $ toFreqMap cs
  stepsFromBlocks = 6 * sum [b-1 | b <- toList available]
  -- The remaining steps depend only on the order in which the colors are visited,
  -- and there are not so many possibilities.
  stepsFromColorTransitions = maximum
    [ distanceTraveled order
    | order <- permutations [c | c <- [0..5], c `Map.member` available]
    ]
  in stepsFromColorTransitions + stepsFromBlocks