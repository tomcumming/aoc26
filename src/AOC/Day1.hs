module AOC.Day1 (parse, part1) where

import AOC.Utils (readFail)
import Control.Category ((>>>))
import Data.List qualified as List
import Data.Map qualified as M
import Data.Ord (Down (Down))
import Data.Text qualified as T

parse :: (MonadFail m) => T.Text -> m [Int]
parse = T.lines >>> traverse readFail

part1 :: [Int] -> Int
part1 =
  fmap (`M.singleton` 1)
    >>> M.unionsWith (+)
    >>> M.toList
    >>> List.sortOn (snd >>> Down @Int)
    >>> fmap fst
    >>> take 3
    >>> product
