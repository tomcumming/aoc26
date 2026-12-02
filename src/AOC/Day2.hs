module AOC.Day2
  ( Vert (..),
    parse,
    part1,
    part2,
  )
where

import Control.Category ((>>>))
import Control.Monad (guard)
import Data.Char (toUpper)
import Data.Function ((&))
import Data.List qualified as List
import Data.Map qualified as M
import Data.Maybe (listToMaybe)
import Data.Ord (Down (Down))
import Data.Text qualified as T

data Vert
  = Red
  | Orange
  | Yellow
  | Green
  | Blue
  | Violet
  deriving (Eq, Ord, Enum, Bounded, Show)

parse :: forall m. (MonadFail m) => T.Text -> m [Vert]
parse = T.strip >>> T.unpack >>> traverse parseChar
  where
    parseChar :: Char -> m Vert
    parseChar c =
      ( do
          v <- [minBound @Vert .. maxBound]
          T.singleton (toUpper c) `T.isPrefixOf` T.show v & guard
          pure v
      )
        & listToMaybe
        & maybe ("Can't parse: " <> show c & fail) pure

part1 :: [Vert] -> Int
part1 = go Red
  where
    go :: Vert -> [Vert] -> Int
    go x = \case
      [] -> 0
      v : vs -> distance x v + go v vs

part2 :: [Vert] -> Int
part2 =
  fmap (`M.singleton` (1 :: Int))
    >>> M.unionsWith (+)
    >>> M.assocs
    >>> go Red
  where
    go :: Vert -> [(Vert, Int)] -> Int
    go x =
      List.sortOn (fst >>> distance x >>> Down) >>> \case
        [] -> 0
        (y, cnt) : rest -> distance x y + pred cnt * cycleDist + go y rest

cycleDist :: Int
cycleDist = 1 + fromEnum @Vert maxBound

distance :: Vert -> Vert -> Int
distance x y
  | fromEnum x < fromEnum y = fromEnum y - fromEnum x
  | otherwise = cycleDist - (fromEnum x - fromEnum y)
