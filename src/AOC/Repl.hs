module AOC.Repl (readFileText) where

import Data.Text qualified as T
import Data.Text.IO.Utf8 qualified as T

readFileText :: FilePath -> IO T.Text
readFileText = T.readFile
