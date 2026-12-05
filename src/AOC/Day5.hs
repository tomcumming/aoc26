module AOC.Day5
  ( parse,
    part1,
    part2,
  )
where

import Control.Category ((>>>))
import Data.Function ((&))
import Data.Monoid (Sum (Sum), getSum)
import Data.Set qualified as S
import Data.Text qualified as T
import Text.Read (readMaybe)

data Button
  = Append Int
  | Mult Int
  | Div Int
  | Replace Int Int
  | Oct
  | Bksp
  deriving (Eq, Ord, Show)

parse :: T.Text -> IO [Button]
parse = T.words >>> traverse parseButton
  where
    readTextMaybe = T.unpack >>> readMaybe

    parseButton :: T.Text -> IO Button
    parseButton inBtn =
      inBtn
        & T.stripPrefix "["
        >>= T.stripSuffix "]"
        >>= \case
          "oct" -> Just Oct
          "bksp" -> Just Bksp
          s
            | [s1, s2] <- T.splitOn "->" s,
              Just n <- readTextMaybe s1,
              Just m <- readTextMaybe s2 ->
                Replace n m & Just
          s
            | Just s1 <- T.stripPrefix "*" s,
              Just n <- readTextMaybe s1 ->
                Mult n & Just
          s
            | Just s1 <- T.stripPrefix "/" s,
              Just n <- readTextMaybe s1 ->
                Div n & Just
          s | Just n <- readTextMaybe s -> Append n & Just
          _ -> Nothing
        & maybe ("Could not parse button: " <> show inBtn & fail) pure

part1 :: [Button] -> Int
part1 bs = reachableIn bs 3 (S.singleton 0) & foldMap Sum & getSum

part2 :: [Button] -> Int
part2 bs = reachable bs (S.singleton 0) & foldMap Sum & getSum

reachable :: [Button] -> S.Set Int -> S.Set Int
reachable bs ins
  | S.size next > S.size ins = reachable bs next
  | otherwise = ins
  where
    next =
      doButton <$> bs <*> S.toList ins
        & S.fromList
        & S.filter (< 10_000)
        & (<> ins)

reachableIn :: [Button] -> Int -> S.Set Int -> S.Set Int
reachableIn bs presses origins
  | presses <= 0 = origins
  | otherwise =
      doButton <$> bs <*> S.toList origins
        & S.fromList
        & (<> origins)
        & reachableIn bs (pred presses)

doButton :: Button -> Int -> Int
doButton = \case
  Append n -> \case
    0 -> n
    m -> m * 10 + n
  Mult n -> (n *)
  Div n -> (`div` n)
  Replace n m ->
    numChars 10
      >>> fmap (\c -> if c == n then m else c)
      >>> catNum
  Oct -> numChars 8 >>> catNum
  Bksp -> numChars 10 >>> reverse >>> drop 1 >>> reverse >>> catNum

numChars :: Int -> Int -> [Int]
numChars base = \case
  0 -> [0]
  n -> go n
  where
    go = \case
      0 -> []
      n | (x, y) <- divMod n base -> go x <> [y]

catNum :: [Int] -> Int
catNum = foldl' (\n -> (+ n * 10)) 0
