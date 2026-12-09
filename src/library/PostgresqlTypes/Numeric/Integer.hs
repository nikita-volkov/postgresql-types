-- | Utilities for Integer.
module PostgresqlTypes.Numeric.Integer where

import PostgresqlTypes.Prelude

-- | Count the number of digits in an integer (more efficiently)
countDigits :: Integer -> Int
countDigits 0 = 1
countDigits n = go (abs n) 0
  where
    go x acc
      | x >= 10000 = go (x `div` 10000) (acc + 4)
      | x >= 1000 = acc + 4
      | x >= 100 = acc + 3
      | x >= 10 = acc + 2
      | otherwise = acc + 1

{-# INLINE extractComponents #-}
extractComponents :: Integer -> [Word16]
extractComponents =
  (reverse .) . (. abs) . unfoldr $ \case
    0 -> Nothing
    x -> case divMod x 10000 of
      (d, m) -> Just (fromIntegral m, d)
