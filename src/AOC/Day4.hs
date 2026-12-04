module AOC.Day4 (parse, part1, part2) where

import Control.Category ((>>>))
import Data.Bifunctor (first)
import Data.Char (toUpper)
import Data.Foldable (find)
import Data.Function ((&))
import Data.Map qualified as M
import Data.Maybe (fromMaybe)
import Data.Text qualified as T

data Colour
  = Red
  | Orange
  | Yellow
  | Green
  | Blue
  | Violet
  deriving (Eq, Ord, Enum, Bounded, Show)

parse :: forall m. (MonadFail m, Show Colour) => T.Text -> m [[Maybe Colour]]
parse = T.lines >>> traverse (T.unpack >>> traverse parseChar)
  where
    parseChar :: Char -> m (Maybe Colour)
    parseChar = \case
      '?' -> pure Nothing
      c
        | Just col <-
            find
              (T.show >>> T.isPrefixOf (T.singleton (toUpper c)))
              [minBound .. maxBound] ->
            Just col & pure
      c -> "Can't parse: " <> show c & fail

part1 :: [[Maybe Colour]] -> Int
part1 = fmap (index >>> shortestRep) >>> sum
  where
    index :: [Maybe Colour] -> (M.Map Int Colour)
    index = zip [0 ..] >>> foldMap (\(i, mc) -> foldMap (M.singleton i) mc)

    shortestRep :: M.Map Int Colour -> Int
    shortestRep m = find (isRep m) [1 ..] & fromMaybe (error "No rep found!?")

    isRep :: M.Map Int Colour -> Int -> Bool
    isRep m n = M.assocs m & fmap (first (`mod` n)) & go mempty

    -- Short circuit as soon as we see a conflict
    go :: M.Map Int Colour -> [(Int, Colour)] -> Bool
    go visited = \case
      [] -> True
      (i, c) : rest
        | Just c' <- visited M.!? i, c /= c' -> False
        | otherwise -> go (M.insert i c visited) rest

part2 :: [[Maybe Colour]] -> Int
part2 = concat >>> pure >>> part1
