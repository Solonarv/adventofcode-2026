module Day01 where

import AOC.Solution

import ParsingPrelude
import Util
import Data.IntMap.Strict qualified as IntMap

solution :: Solution [Int] Int Int
solution = Solution
  { decodeInput = decimal `sepBy` space1
  , solveA = defSolver
    { solve = Just . product . traceShowId . findMostCommon 3
    }
  , solveB = defSolver
    { solve = Just . product . traceShowId . findLeastCommon 3
    }
  , tests =
    [ "57 57 55 57 76 78 57 45 43 78 43 76 43 78 57 45 57 76 43 43 76"
      :=> [(PartA, "186276"), (PartB, "193050")]
    ]
  }

findMostCommon :: Ord a => Int -> [a] -> [a]
findMostCommon k = take k . concat . fmap snd . IntMap.toDescList . invert . toFreqMap

findLeastCommon :: Ord a => Int -> [a] -> [a]
findLeastCommon k = take k . concat . fmap snd . IntMap.toAscList . invert . toFreqMap