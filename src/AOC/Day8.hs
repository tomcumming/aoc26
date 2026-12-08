module AOC.Day8 (parse, part1, part2) where

import AOC.Utils (readFail)
import Control.Category ((>>>))
import Data.Function ((&))
import Data.Text qualified as T

data Input = Input
  { inputSeed :: T.Text,
    inputStart :: Int,
    inputLength :: Int
  }
  deriving (Show)

parse :: forall m. (MonadFail m) => T.Text -> m Input
parse =
  T.lines >>> fmap T.words >>> \case
    [ ["Seed:", seed],
      ["Password", "start:", strt],
      ["Password", "length:", len]
      ] -> Input seed <$> readFail strt <*> readFail len
    ws -> "Could not parse input: " <> show ws & fail

part1 :: Input -> T.Text
part1 Input {..} =
  [pred inputStart ..]
    & take inputLength
    & fmap go
    & T.pack
  where
    go :: Int -> Char
    go i
      | i < T.length inputSeed = T.index inputSeed i
      | otherwise = stepBack (T.length inputSeed) i & go

part2 :: Input -> T.Text
part2 inpt =
  inpt {inputStart = inputStart inpt + 100_000_000_000_000}
    & part1

stepBack :: Int -> Int -> Int
stepBack size n
  | i < 0 = error "stepBack: out of range!"
  | otherwise = j + l - 1 -- gross, but it works!
  where
    i = 1 + n - size
    j = triangularRoot i
    k = triangularSize j
    l = k - i

triangularSize :: Int -> Int
triangularSize n =
  n * (n + 1)
    & (`div` 2)

-- Thanks wikipedia
triangularRoot :: Int -> Int
triangularRoot x =
  realToFrac @Int @Double x
    & (* 8)
    & (+ 1)
    & sqrt
    & (subtract 1)
    & (/ 2)
    & ceiling
