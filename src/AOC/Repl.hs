{-# OPTIONS_GHC -Wno-unused-imports #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

module AOC.Repl (readFileText) where

import Data.Function ((&))
import Data.Text qualified as T
import Data.Text.IO.Utf8 qualified as T

readFileText :: FilePath -> IO T.Text
readFileText = T.readFile
