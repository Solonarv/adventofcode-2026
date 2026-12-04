module Day04 where

import AOC.Solution

import ParsingPrelude
import Util
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap


solution :: Solution [[Maybe Color]] Int Int
solution = Solution
  { decodeInput = some pBar `sepBy` space1
  , solveA = defSolver
    { solve = Just . sum . fmap shortestInstructions
    }
  , solveB = defSolver
    { solve = Just . shortestInstructions . concat
    }
  , tests =
    [ "rgbrgbrgbr"
      :=> [(PartA, "3")]
    , "?rv"
      :=> [(PartA, "2")]
    , "o??v???y"
      :=> [(PartA, "5")]
    , "??bg?v??"
      :=> [(PartA, "4")]
    , "??b?????"
      :=> [(PartA, "1")]
    , "???"
      :=> [(PartA, "1")]
    , "rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r"
      :=> [(PartB, "16")]
    ]
  }

data Color = R | O | Y | G | B | V
  deriving (Eq, Ord, Show, Enum, Bounded)

pColor :: Parser Color
pColor = asum [e <$ char c | (e, c) <- zip [R ..] "roygbv"]

pBar :: Parser (Maybe Color)
pBar = fmap Just pColor <|> (Nothing <$ char '?')

foldPattern :: [Maybe Color] -> Int -> Maybe (IntMap Color)
foldPattern pat stride = go (zip [0..] pat) IntMap.empty where
  go [] m = Just m
  go ((_,Nothing):cs) m = go cs m
  go ((i, Just c):cs) m
    | Just c' <- IntMap.lookup (i `mod` stride) m
    = guard (c' == c) *> go cs m
    | otherwise = go cs (IntMap.insert (i `mod` stride) c m)

shortestInstructions :: [Maybe Color] -> Int
shortestInstructions pat = fromMaybe (error "impossible") $ listToMaybe -- OK because a full-length pattern will always work
  [ stride
  | stride <- [1.. length pat]
  , isJust $ foldPattern pat stride
  ]