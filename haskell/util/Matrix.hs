module Matrix where

import Grid2D
import Util
import Control.Lens
import Data.List.Split qualified as Split
import Data.Vector (Vector)
import qualified Data.Vector as Vector

newtype Matrix a = Matrix { entries :: Grid2D a }
  deriving (Eq, Functor, Foldable, Traversable)

instance Num a => Num (Matrix a) where -- ;)
  negate = fmap negate
  Matrix g1 + Matrix g2
    | width g1 == width g2
    , height g1 == height g2
    = Matrix $ genGrid (width g1) (height g1) \j i -> g1^?!ix(V2 j i) + g2^?!ix(V2 j i)
    | otherwise = error "(+) @(Matrix _): mismatched dimensions"
  Matrix g1 * Matrix g2
    | width g1 == height g2
    = Matrix $ genGrid (width g2) (height g1) \j i -> sum [g1^?!ix(V2 k i) * g2^?!ix(V2 j k) | k <- [0 .. width g1-1]]
    | otherwise = error "(*) @(Matrix _): mismatched dimensions"


  fromInteger = error "fromInteger @(Matrix _): unsupported"
  abs = error "abs @(Matrix _): unsupported"
  signum = error "signum @(Matrix _): unsupported"

displayMat :: Show a => Matrix a -> String
displayMat (Matrix gr) = unlines $ unwords <$> listRows padded
  where
    shown = show <$> gr
    size = maximum (length <$> shown)
    pad s = replicate (size - length s) ' ' ++ s
    padded = pad <$> shown
    listRows = fmap toList . toList . rows

printMat :: Show a => Matrix a -> IO ()
printMat = putStrLn . displayMat

(><) :: Int -> Int -> [a] -> Matrix a
(><) h w xs = let g = fromLines (Split.chunksOf w xs)
  in if height g == h
    then Matrix g
    else error "(><): incorrect dimensions"

diag :: Num a => Int -> a -> Matrix a
diag sz val = Matrix $ genGrid sz sz \j i -> if i==j then val else 0

diags :: Num a => Vector a -> Matrix a
diags vals = Matrix $ genGrid sz sz \j i -> if i==j then vals Vector.! i else 0
  where sz = length vals

trans :: Matrix a -> Matrix a
trans (Matrix g) = Matrix $ genGrid (height g) (width g) \x y -> g ^?!ix(V2 y x)

(#@) :: Matrix a -> (Int, Int) -> a
Matrix g #@ (i, j) = g ^?! ix (V2 j i)

range :: Int -> [Int]
range x = [0..x-1]

-- either a QR or an LQ decomposition, depending on matrix dimensions
data QR a = QR { q, r :: !(Matrix a) } | LQ { l, q :: !(Matrix a)}

transQR :: QR a -> QR a
transQR = \case
  QR{q, r} -> LQ{l=trans r, q=trans q}
  LQ{l, q} -> QR{q=trans q, r=trans l}

-- QR decomposition
qr :: Fractional a => Matrix a -> QR a
qr (Matrix g)
  | width g > height g = transQR . qr . trans $ Matrix g
  | otherwise = error "todo"

proj :: Fractional a => Vector a -> Vector a -> Vector a
proj u a = fmap (((u`dot`a) / (u`dot`u)) *) a

dot :: Num a => Vector a -> Vector a -> a
dot a b = sum $ Vector.zipWith (*) a b