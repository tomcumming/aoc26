module AOC.Day6 (parse, part1) where

import AOC.Utils (readTextMaybe)
import Control.Category ((>>>))
import Data.Foldable (fold)
import Data.Foldable1 (minimumBy)
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.List.NonEmpty qualified as NE
import Data.Map qualified as M
import Data.Ord (comparing)
import Data.Set qualified as S
import Data.Text qualified as T

newtype Vert = Vert Int
  deriving (Eq, Ord, Enum)
  deriving newtype (Read, Show)

parse :: forall m. (MonadFail m) => T.Text -> m (M.Map Vert (S.Set Vert))
parse = T.lines >>> traverse parseLine >>> fmap M.fromList
  where
    parseLine :: T.Text -> m (Vert, S.Set Vert)
    parseLine inLine
      | [ns, mss] <- T.splitOn "-" inLine,
        ms <- T.splitOn "," mss,
        Just n <- readTextMaybe ns,
        Just ms' <- traverse readTextMaybe ms =
          pure (n, S.fromList ms')
      | otherwise = "Can't parse: " <> show inLine & fail

part1 :: M.Map Vert (S.Set Vert) -> Vert
part1 =
  allNeighbours
    >>> distanceToCorners
    >>> M.assocs
    >>> NE.fromList
    >>> minimumBy (comparing snd)
    >>> fst

allNeighbours :: M.Map Vert (S.Set Vert) -> M.Map Vert (S.Set Vert)
allNeighbours =
  M.assocs
    >>> concatMap
      ( \(x, ys) ->
          (S.toList ys <&> (x,))
            <> (S.toList ys <&> (,x))
      )
    >>> fmap (fmap S.singleton)
    >>> M.fromListWith (<>)

distanceToCorners :: M.Map Vert (S.Set Vert) -> M.Map Vert Int
distanceToCorners ns =
  S.toList corners
    & fmap (distanceTo ns)
    & M.unionsWith max
  where
    corners = M.filter (S.size >>> (== 2)) ns & M.keysSet

distanceTo :: M.Map Vert (S.Set Vert) -> Vert -> M.Map Vert Int
distanceTo ns target = go mempty (M.singleton target 0)
  where
    go :: M.Map Vert Int -> M.Map Vert Int -> M.Map Vert Int
    go old new
      | M.null new = old
      | otherwise =
          let old' = old <> new
              new' =
                M.foldMapWithKey
                  (\v d -> ns M.!? v & fold & M.fromSet (succ d & const))
                  new
                  & flip M.withoutKeys (M.keysSet old')
           in go old' new'
