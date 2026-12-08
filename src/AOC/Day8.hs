module AOC.Day8 (parse, part1) where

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
  growUntil required inputSeed
    & T.drop (pred inputStart)
    & T.take inputLength
  where
    required = pred inputStart + inputLength

growUntil :: Int -> T.Text -> T.Text
growUntil l = go 0
  where
    go n s
      | T.length s >= l = s
      | otherwise = go (1 + n) (growStep n s)

growStep :: Int -> T.Text -> T.Text
growStep n s =
  T.drop n s
    & T.take (1 + n)
    & T.reverse
    & (s <>)
  where
    _ = T.drop n s
