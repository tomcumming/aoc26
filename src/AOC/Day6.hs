module AOC.Day6 (parse, part1, part2, V2 (..)) where

import AOC.Utils (readTextMaybe)
import Control.Category ((>>>))
import Data.Foldable (fold)
import Data.Foldable1 (minimumBy)
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.List.NonEmpty qualified as NE
import Data.Map qualified as M
import Data.Maybe (fromMaybe)
import Data.Ord (comparing)
import Data.Semigroup (Max (Max), getMax)
import Data.Set qualified as S
import Data.Text qualified as T
import Linear (V3 (V3), inv33, transpose, (!*), (!*!))
import Prelude hiding (maximum)

newtype Vert = Vert Int
  deriving (Eq, Ord, Enum)
  deriving newtype (Read, Show)

data V2 = V2 !Int !Int
  deriving (Eq, Ord, Show)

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
    >>> fmap (foldMap Max >>> getMax)
    >>> M.assocs
    >>> NE.fromList
    >>> minimumBy (comparing snd)
    >>> fst

part2 :: M.Map Vert V2 -> M.Map Vert (S.Set Vert) -> M.Map Vert V2
part2 reference inPaths =
  do
    [(p1, p1'), (p2, p2'), (p3, p3')] <-
      M.assocs reference
        & traverse (\(v, p) -> ps M.!? v <&> (,p))
    let tx = solveTransform (p1, p2, p3) (p1', p2', p3')
    ps <&> tx & Just
    & fromMaybe (error "Something went wrong...")
  where
    ns = allNeighbours inPaths
    dtcs = distanceToCorners ns
    ps = flatten dtcs

solveTransform ::
  (V2, V2, V2) ->
  (V2, V2, V2) ->
  V2 ->
  V2
solveTransform (p1, p2, p3) (p1', p2', p3') = homog >>> (m !*) >>> unHomog
  where
    homog (V2 x y) = V3 @Double (realToFrac x) (realToFrac y) 1
    unHomog (V3 x y _) = V2 (round x) (round y)

    m =
      transpose (V3 (homog p1') (homog p2') (homog p3'))
        !*! inv33 (transpose (V3 (homog p1) (homog p2) (homog p3)))

-- Project onto arbitrary plane
flatten :: M.Map Vert (M.Map Vert Int) -> M.Map Vert V2
flatten dtcs = case corners of
  -- Find two corners next to each other
  [c1, c2, c3, _c4]
    | Just d2 <- dtcs M.!? c2 >>= M.lookup c1,
      Just d3 <- dtcs M.!? c3 >>= M.lookup c1,
      d3 < d2 ->
        dtcs <&> go c1 c3
    | otherwise -> dtcs <&> go c1 c2
  _ -> error "Something went horribly wrong!"
  where
    corners = M.elems dtcs & take 1 & foldMap M.keys

    go :: Vert -> Vert -> M.Map Vert Int -> V2
    go c1 c2 ds
      | Just d1 <- ds M.!? c1,
        Just d2 <- ds M.!? c2,
        Just w <- dtcs M.!? c1 >>= M.lookup c2,
        x <- (w - d2 + d1) `div` 2 =
          V2 x (d1 - x)
      | otherwise = error "Could not lookup distance to corner!"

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

distanceToCorners :: M.Map Vert (S.Set Vert) -> M.Map Vert (M.Map Vert Int)
distanceToCorners ns =
  M.fromSet (distanceTo ns) corners
    & M.mapWithKey (\c -> M.singleton c & fmap)
    & M.unionsWith (<>)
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
