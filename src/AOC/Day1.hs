module AOC.Day1 (parse, part1, part2) where

import AOC.Utils (readFail)
import Control.Category ((>>>))
import Data.List qualified as List
import Data.Map qualified as M
import Data.Ord (Down (Down))
import Data.Text qualified as T

parse :: (MonadFail m) => T.Text -> m [Int]
parse = T.lines >>> traverse readFail

go :: (Ord a) => (Int -> a) -> [Int] -> Int
go f =
  fmap (`M.singleton` 1)
    >>> M.unionsWith (+)
    >>> M.toList
    >>> List.sortOn (snd >>> f)
    >>> fmap fst
    >>> take 3
    >>> product

part1 :: [Int] -> Int
part1 = go Down

part2 :: [Int] -> Int
part2 = go id
