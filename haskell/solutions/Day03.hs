module Day03 where

import AOC.Solution

import ParsingPrelude
import Util
import Data.Set (Set)
import Linear.V2
import qualified Data.Set as Set
import Data.Semigroup (Max(..))


solution :: Solution (Set (V2 Int)) Int Int
solution = Solution
  { decodeInput = lines2Set <$> (some (oneOf ".#") `sepBy1` space1)
  , solveA = defSolver
    { solve = Just . squareCount
    }
  , solveB = defSolver
    { solve = Just . rotatedSquareCount
    }
  , tests =
    [ "#...# ..... ..... ..... #...#"
      :=> [(PartA, "1"), (PartB, "1")]
    , ".#..# ..... ..... .#..# ....."
      :=> [(PartA, "1")]
    , "..... ..... .##.. .##.. ....."
      :=> [(PartA, "1")]
    , "#.### .##.# ##.## .#.#. .##.#"
      :=> [(PartA, "1")]
    , "#..# .##. .##. #..#"
      :=> [(PartA, "2")]
    , "#...# ..... ..#.# ..... #.#.#"
      :=> [(PartA, "2")]
    , "#...#.. ....... ..#...# ....... #...#.. ....... ..#...#"
      :=> [(PartA, "2")]
    , ".##.. .##.# ..... #.##. ..##."
      :=> [(PartA, "2")]
    , "#.#.# ..... #.#.# ..... #.#.#"
      :=> [(PartA, "5")]
    , "##### ##### ##### ##### #####"
      :=> [(PartA, "30")]
    -- part 2 examples from here
    , ".#... ....# ..... #.... ...#."
      :=> [(PartB, "1")]
    , "..#.. ..... #...# ..... ..#.."
      :=> [(PartB, "1")]
    , "....#.. ....... #...... ....... ......# ....... ..#...."
      :=> [(PartB, "1")]
    , "#..#..# ....... ....... #..#..# ....... ....... #..#..#"
      :=> [(PartB, "6")]
    , "..#.... ....#.. .#....# ...#... #....#. ..#.... ....#.."
      :=> [(PartB, "6")]
    , "#.### .##.# ##.## .#.#. .##.#"
      :=> [(PartB, "5")]
    , "####### ####### ####### ####### ####### ####### #######"
      :=> [(PartB, "196")]
    ]
  }

lines2Set :: [[Char]] -> Set (V2 Int)
lines2Set ls = Set.fromList
  [ V2 x y
  | (y, line) <- zip [0..] ls
  , (x, c) <- zip [0..] line
  , c == '#'
  ]

squareCount :: Set (V2 Int) -> Int
squareCount trees = let
    Max dim = uncurry min $ foldMap (\(V2 x y) -> (Max x, Max y)) trees
    isTopleft p d = all (`Set.member` trees) [p + V2 d 0, p + V2 0 d, p + V2 d d]
    squaresFrom p = Sum $ countHits (isTopleft p) [1..dim+1]
  in getSum $ foldMap squaresFrom trees

rotatedSquareCount :: Set (V2 Int) -> Int
rotatedSquareCount trees = let
    Max dim = uncurry min $ foldMap (\(V2 x y) -> (Max x, Max y)) trees
    isTopleft p d = all (`Set.member` trees) [p + d, p + perp d, p + d + perp d]
    directions =
      [V2 x y
      | x <- [0..dim+1]
      , y <- [1..dim+1]
      ]
    squaresFrom p = Sum $ countHits (isTopleft p) directions
  in getSum $ foldMap squaresFrom trees