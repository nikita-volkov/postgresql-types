module PostgresqlTypes.Multirange.List where

toPairs :: [a] -> [(a, a)]
toPairs [] = []
toPairs [_] = []
toPairs (x : y : xs) = (x, y) : toPairs xs

-- | Like 'toPairs', but skipping one element between the pairs.
toPairsLeavingGaps (x : y : _ : xs) = (x, y) : toPairsLeavingGaps xs
toPairsLeavingGaps _ = []
