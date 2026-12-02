module AOC.Day2
  ( Vert (..),
    parse,
    part1,
  )
where

import Control.Category ((>>>))
import Control.Monad (guard)
import Data.Char (toUpper)
import Data.Function ((&))
import Data.Maybe (listToMaybe)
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

distance :: Vert -> Vert -> Int
distance x y
  | fromEnum x < fromEnum y = fromEnum y - fromEnum x
  | otherwise = 1 + fromEnum @Vert maxBound - (fromEnum x - fromEnum y)
