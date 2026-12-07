module AOC.Day7 (V2 (..), parse, part1) where

import AOC.Utils (readFail)
import Control.Category ((>>>))
import Data.Function ((&))
import Data.Map qualified as M
import Data.Maybe (fromMaybe, listToMaybe, maybeToList)
import Data.Set qualified as S
import Data.Text qualified as T

data Constraint
  = IsAt T.Text V2
  | IsFrom T.Text V2 T.Text
  | Between T.Text T.Text T.Text
  deriving (Eq, Ord, Show)

data V2 = V2 !Int !Int
  deriving (Eq, Ord, Show)

parse :: forall m. (MonadFail m) => T.Text -> m [Constraint]
parse = T.lines >>> traverse parseLine
  where
    parseLine :: T.Text -> m Constraint
    parseLine =
      T.words >>> \case
        [lbl, "is", "at", c] -> IsAt lbl <$> parseCoord c
        [l1, "is", c, "from", l2] -> IsFrom l1 <$> parseCoord c <*> pure l2
        [l1, "is", "between", l2, "and", l3] -> Between l1 l2 l3 & pure
        ws -> "Could not parse: " <> show ws & fail

    parseCoord :: T.Text -> m V2
    parseCoord =
      T.splitOn "," >>> \case
        [xs, ys] -> V2 <$> go xs <*> go ys
        ss -> "Could not parse coord: " <> show ss & fail
      where
        go s = T.stripPrefix "+" s & fromMaybe s & readFail

part1 :: [Constraint] -> V2
part1 =
  S.fromList
    >>> St mempty
    >>> solve
    >>> stSolved
    >>> (M.! "SHOVEL")

data St = St
  { stSolved :: !(M.Map T.Text V2),
    stPending :: !(S.Set Constraint)
  }
  deriving (Show)

solve :: St -> St
solve st = step st & maybe st solve

step :: St -> Maybe St
step St {stPending, stSolved} =
  do
    (c, pending') <- eachElem stPending
    solved' <- constrain stSolved c & maybeToList
    [St {stPending = pending', stSolved = solved'}]
    & listToMaybe

eachElem :: (Ord a) => S.Set a -> [(a, S.Set a)]
eachElem ss = S.toList ss & fmap (\x -> (x, S.delete x ss))

constrain :: M.Map T.Text V2 -> Constraint -> Maybe (M.Map T.Text V2)
constrain solved = \case
  IsAt l c -> M.insert l c solved & Just
  IsFrom l1 (V2 dx dy) l2
    | Just (V2 x1 y1) <- solved M.!? l1 ->
        let c = V2 (x1 - dx) (y1 - dy)
         in M.insert l2 c solved & Just
    | Just (V2 x2 y2) <- solved M.!? l2 ->
        let c = V2 (x2 + dx) (y2 + dy)
         in M.insert l1 c solved & Just
  Between l1 l2 l3 -- order: l2 l1 l3
    | Just (V2 x1 y1) <- solved M.!? l1,
      Just (V2 x2 y2) <- solved M.!? l2 ->
        let c = V2 (x1 + x1 - x2) (y1 + y1 - y2)
         in M.insert l3 c solved & Just
    | Just (V2 x1 y1) <- solved M.!? l1,
      Just (V2 x3 y3) <- solved M.!? l3 ->
        let c = V2 (x1 + x1 - x3) (y1 + y1 - y3)
         in M.insert l2 c solved & Just
    | Just (V2 x2 y2) <- solved M.!? l2,
      Just (V2 x3 y3) <- solved M.!? l3 ->
        let c = V2 ((x2 + x3) `div` 2) ((y2 + y3) `div` 2)
         in M.insert l1 c solved & Just
  _ -> Nothing
