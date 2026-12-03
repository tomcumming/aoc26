module AOC.Day3 (parse, part1, part2) where

import Control.Category ((>>>))
import Control.Monad (guard)
import Data.Bifunctor (first)
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.Set qualified as S
import Data.Text qualified as T

data V2 = V2 {v2X :: !Int, v2Y :: !Int}
  deriving (Eq, Ord, Show)

parse :: (MonadFail m) => T.Text -> m (S.Set V2)
parse =
  T.lines
    >>> zip [0 ..]
    >>> concatMap (\(y, l) -> zip [0 ..] (T.unpack l) <&> first (`V2` y))
    >>> traverse (traverse goChar)
    >>> fmap (filter snd >>> fmap fst >>> S.fromList)
  where
    goChar = \case
      '#' -> pure True
      '.' -> pure False
      c -> "Unexpected map tile: " <> show c & fail

part1 :: S.Set V2 -> Int
part1 = squares >>> length
  where
    squares :: S.Set V2 -> [()]
    squares vs = do
      tl <- S.toList vs
      bl <- S.split tl vs & snd & S.toList & takeWhile (v2X >>> (== v2X tl))
      let s = v2Y bl - v2Y tl
      let tr = V2 (v2X tl + s) (v2Y tl)
      let br = V2 (v2X tl + s) (v2Y bl)
      S.member tr vs && S.member br vs & guard
      pure ()

part2 :: S.Set V2 -> Int
part2 = squares >>> length
  where
    squares :: S.Set V2 -> [()]
    squares vs = do
      tl <- S.toList vs
      tr <- do
        tr <- S.split (V2 (v2X tl) maxBound) vs & snd & S.toList
        v2Y tr >= v2Y tl & guard
        pure tr

      let sx = v2X tr - v2X tl
      let sy = v2Y tr - v2Y tl

      let br = V2 (v2X tr - sy) (v2Y tr + sx)
      let bl = V2 (v2X tl - sy) (v2Y tl + sx)

      S.member br vs && S.member bl vs & guard

      pure ()
