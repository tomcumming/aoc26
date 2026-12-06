module AOC.Utils (readFail, readTextMaybe) where

import Control.Category ((>>>))
import Data.Function ((&))
import Data.Text qualified as T
import Text.Read (readMaybe)

readFail :: forall a m. (MonadFail m, Read a) => T.Text -> m a
readFail =
  T.unpack >>> \s ->
    readMaybe s
      & maybe ("Can't read " <> take 10 (show s) & fail) pure

readTextMaybe :: (Read a) => T.Text -> Maybe a
readTextMaybe = T.unpack >>> readMaybe
