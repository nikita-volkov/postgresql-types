module PostgresqlTypes.Range
  ( Range,

    -- * Accessors
    isEmpty,
    fold,

    -- * Constructors
    empty,
    unbounded,
    normalize,
    refine,

    -- ** Combinators
    mergeIfOverlappingOrAdjacent,
  )
where

import qualified Data.Attoparsec.Combinator as Attoparsec.Combinators
import qualified Data.Attoparsec.Text as Attoparsec
import PostgresqlTypes.Algebra
import PostgresqlTypes.Prelude hiding (empty, fold)
import PostgresqlTypes.Via
import qualified PtrPeeker
import qualified PtrPoker.Write as Write
import qualified Test.QuickCheck as QuickCheck
import qualified TextBuilder

-- |
-- Representation of a range, which is either empty or a pair of bounds, each of which may be unbounded and,
-- when it is not, either inclusive or exclusive.
--
-- PostgreSQL normalizes ranges of discrete subtypes (@int4range@, @int8range@, @daterange@) to the
-- @[inclusiveLowerBound,exclusiveUpperBound)@ form. Ranges of continuous subtypes (@numrange@, @tsrange@,
-- @tstzrange@) are not normalized: any combination of bound inclusivity is a valid value there.
-- The constructors and decoders perform the normalization for the discrete subtypes, so every 'Range' of such
-- a subtype is canonical.
--
-- The following standard types are supported via the 'IsRangeElement' instances:
--
-- - @int4range@ - @Range Int4@
-- - @int8range@ - @Range Int8@
-- - @numrange@ - @Range Numeric@
-- - @tsrange@ - @Range Timestamp@
-- - @tstzrange@ - @Range Timestamptz@
-- - @daterange@ - @Range Date@
--
-- You can also define your own.
--
-- [PostgreSQL docs](https://www.postgresql.org/docs/18/rangetypes.html).
data Range a
  = EmptyRange
  | -- | @(-infinity, +infinity)@.
    UnboundedRange
  | -- | @(lower, +infinity)@ or @[lower, +infinity)@.
    LowerBoundedRange a Bool
  | -- | @(-infinity, upper)@ or @(-infinity, upper]@.
    UpperBoundedRange a Bool
  | -- | Two bounds, each of which is inclusive or exclusive independently.
    BoundedRange a a Bool Bool
  deriving stock (Eq, Functor, Foldable, Traversable)
  deriving (Show, Read, IsString) via (ViaIsPrimitive (Range a))

instance (IsRangeElement a) => IsPrimitive (Range a) where
  schemaName = Tagged Nothing
  typeName = retag (rangeTypeName @a)
  baseOid = retag (rangeBaseOid @a)
  arrayOid = retag (rangeArrayOid @a)
  typeParams = retag (typeParams @a)
  textualEncoder = \case
    EmptyRange -> "empty"
    UnboundedRange -> "(,)"
    LowerBoundedRange lowerValue lowerInclusive ->
      mconcat
        [ if lowerInclusive then "[" <> textualEncoder lowerValue else "(" <> textualEncoder lowerValue,
          ",)"
        ]
    UpperBoundedRange upperValue upperInclusive ->
      mconcat
        [ "(,",
          textualEncoder upperValue <> if upperInclusive then "]" else ")"
        ]
    BoundedRange lowerValue upperValue lowerInclusive upperInclusive ->
      mconcat
        [ if lowerInclusive then "[" <> textualEncoder lowerValue else "(" <> textualEncoder lowerValue,
          ",",
          textualEncoder upperValue <> if upperInclusive then "]" else ")"
        ]
  textualDecoder =
    parseEmpty <|> parseBounded
    where
      parseEmpty = EmptyRange <$ Attoparsec.string "empty"
      parseBounded = do
        lowerBracket <- Attoparsec.satisfy (\c -> c == '[' || c == '(')
        Attoparsec.skipSpace
        -- PostgreSQL renders an unbounded end of the date and time subtypes as the word "infinity".
        lowerValue <- unboundedBound <|> optional parseElement
        Attoparsec.skipSpace
        _ <- Attoparsec.char ','
        Attoparsec.skipSpace
        upperValue <- unboundedBound <|> optional parseElement
        Attoparsec.skipSpace
        upperBracket <- Attoparsec.satisfy (\c -> c == ']' || c == ')')
        case refine lowerValue (lowerBracket == '[') upperValue (upperBracket == ']') of
          Just range -> pure range
          Nothing -> fail "Lower bound must be less than or equal to the upper bound"

      unboundedBound =
        Nothing
          <$ Attoparsec.try do
            _ <- Attoparsec.string "-infinity" <|> Attoparsec.string "infinity"
            -- Only peek, since the bracket is consumed by the caller.
            _ <- Attoparsec.Combinators.lookAhead (Attoparsec.satisfy (\c -> c == ',' || c == ')' || c == ']'))
            pure ()

      -- Parse element that might be quoted by PostgreSQL (for values containing special characters)
      parseElement =
        Attoparsec.try (Attoparsec.char '"' *> textualDecoder @a <* Attoparsec.char '"')
          <|> textualDecoder @a

instance (IsRangeElement a, IsBinaryPrimitive a) => IsBinaryPrimitive (Range a) where
  {-# INLINE binaryEncoder #-}
  binaryEncoder = \case
    EmptyRange ->
      Write.word8 0b00000001
    UnboundedRange -> Write.word8 0b00011000
    LowerBoundedRange lowerValue lowerInclusive ->
      Write.word8 (if lowerInclusive then 0b00010010 else 0b00010000)
        <> renderBound lowerValue
    UpperBoundedRange upperValue upperInclusive ->
      Write.word8 (if upperInclusive then 0b00001100 else 0b00001000)
        <> renderBound upperValue
    BoundedRange lowerValue upperValue lowerInclusive upperInclusive ->
      Write.word8
        ( (if lowerInclusive then 0b00000010 else 0)
            .|. (if upperInclusive then 0b00000100 else 0)
        )
        <> renderBound lowerValue
        <> renderBound upperValue
    where
      renderBound bound =
        let write = binaryEncoder bound
         in Write.bWord32 (fromIntegral (Write.writeSize write)) <> write

  binaryDecoder = runExceptT do
    flags <- lift do
      PtrPeeker.fixed PtrPeeker.unsignedInt1
    let emptyRange = testBit flags 0
        lowerInclusive = testBit flags 1
        upperInclusive = testBit flags 2
        lowerInfinite = testBit flags 3
        upperInfinite = testBit flags 4
    if emptyRange
      then pure EmptyRange
      else do
        lowerValue <- decodeBound lowerInfinite
        upperValue <- decodeBound upperInfinite
        case refine lowerValue lowerInclusive upperValue upperInclusive of
          Just range -> pure range
          Nothing ->
            throwError
              ( DecodingError
                  ["upper-value"]
                  ( UnsupportedValueDecodingErrorReason
                      "Lower bound must be less than or equal to the upper bound"
                      (TextBuilder.toText (TextBuilder.decimal flags))
                  )
              )
    where
      decodeBound infinite =
        if infinite
          then pure Nothing
          else
            Just <$> do
              size <- lift do
                PtrPeeker.fixed PtrPeeker.beSignedInt4
              when (size < 0) do
                throwError (DecodingError ["bound-size"] (UnsupportedValueDecodingErrorReason "Expecting >= 0" (TextBuilder.toText (TextBuilder.decimal size))))
              ExceptT do
                PtrPeeker.forceSize (fromIntegral size) do
                  binaryDecoder @a

instance (IsRangeElement a, Arbitrary a) => Arbitrary (Range a) where
  arbitrary =
    QuickCheck.frequency
      [ (1, pure EmptyRange),
        (1, pure UnboundedRange),
        (10, bounded)
      ]
    where
      bounded = do
        lowerValue <- arbitrary
        lowerInclusive <- arbitrary
        upperValue <- arbitrary
        upperInclusive <- arbitrary
        case refine lowerValue lowerInclusive upperValue upperInclusive of
          Just range -> pure range
          Nothing -> bounded

instance (Hashable a) => Hashable (Range a) where
  hashWithSalt salt = \case
    EmptyRange -> salt `hashWithSalt` (0 :: Int)
    UnboundedRange -> salt `hashWithSalt` (1 :: Int)
    LowerBoundedRange lower lowerInclusive ->
      salt `hashWithSalt` (2 :: Int) `hashWithSalt` lower `hashWithSalt` lowerInclusive
    UpperBoundedRange upper upperInclusive ->
      salt `hashWithSalt` (3 :: Int) `hashWithSalt` upper `hashWithSalt` upperInclusive
    BoundedRange lower upper lowerInclusive upperInclusive ->
      salt `hashWithSalt` (4 :: Int) `hashWithSalt` lower `hashWithSalt` lowerInclusive `hashWithSalt` upper `hashWithSalt` upperInclusive

-- | Orders the same way PostgreSQL does: first by the lower bound, then by the upper one, with an empty range
-- preceding all the others. At the same value, an inclusive lower bound is less than an exclusive one and an
-- inclusive upper bound is greater than an exclusive one.
instance (Ord a) => Ord (Range a) where
  compare = \case
    EmptyRange -> \case
      EmptyRange -> EQ
      _ -> LT
    range1 -> \case
      EmptyRange -> GT
      range2 ->
        compareLower (lowerEndpoint range1) (lowerEndpoint range2)
          <> compareUpper (upperEndpoint range1) (upperEndpoint range2)
    where
      -- An unbounded lower bound is the least one.
      compareLower endpoint1 endpoint2 =
        compare (value <$> endpoint1) (value <$> endpoint2)
          <> compare (not . inclusive <$> endpoint1) (not . inclusive <$> endpoint2)
      -- An unbounded upper bound is the greatest one.
      compareUpper endpoint1 endpoint2 =
        compare (value <$> endpoint2) (value <$> endpoint1)
          <> compare (inclusive <$> endpoint1) (inclusive <$> endpoint2)
      value (value, _) = value
      inclusive (_, inclusive) = inclusive

-- | The lower bound of a non-empty range, with whether it is inclusive.
lowerEndpoint :: Range a -> Maybe (a, Bool)
lowerEndpoint = \case
  EmptyRange -> Nothing
  UnboundedRange -> Nothing
  LowerBoundedRange lower inclusive -> Just (lower, inclusive)
  UpperBoundedRange _ _ -> Nothing
  BoundedRange lower _ inclusive _ -> Just (lower, inclusive)

-- | The upper bound of a non-empty range, with whether it is inclusive.
upperEndpoint :: Range a -> Maybe (a, Bool)
upperEndpoint = \case
  EmptyRange -> Nothing
  UnboundedRange -> Nothing
  LowerBoundedRange _ _ -> Nothing
  UpperBoundedRange upper inclusive -> Just (upper, inclusive)
  BoundedRange _ upper _ inclusive -> Just (upper, inclusive)

isEmpty :: Range a -> Bool
isEmpty = \case
  EmptyRange -> True
  _ -> False

-- | Pattern matching on 'Range'.
fold ::
  -- | Empty range case.
  b ->
  -- | Lower bound case, with whether it is inclusive.
  (Maybe a -> Bool -> b) ->
  -- | Upper bound case, with whether it is inclusive.
  (Maybe a -> Bool -> b) ->
  -- | Both bounds case, with whether each of them is inclusive.
  -- The unbounded range, which has neither bound, is handled here too, with 'Nothing' for both of them.
  (Maybe a -> Bool -> Maybe a -> Bool -> b) ->
  (Range a -> b)
fold emptyCase fromCase untilCase betweenCase = \case
  EmptyRange -> emptyCase
  UnboundedRange -> betweenCase Nothing False Nothing False
  LowerBoundedRange lower lowerInclusive -> fromCase (Just lower) lowerInclusive
  UpperBoundedRange upper upperInclusive -> untilCase (Just upper) upperInclusive
  BoundedRange lower upper lowerInclusive upperInclusive ->
    betweenCase (Just lower) lowerInclusive (Just upper) upperInclusive

-- | Constructs an empty range.
empty :: Range a
empty = EmptyRange

-- | Constructs a range without bounds (infinity to infinity).
unbounded :: Range a
unbounded = UnboundedRange

-- | Constructs a range normalizing the bounds.
-- Returns 'empty' if the lower bound is greater than the upper one, or if they are equal without both being inclusive.
normalize :: (IsRangeElement a) => Maybe a -> Bool -> Maybe a -> Bool -> Range a
normalize lowerValue lowerInclusive upperValue upperInclusive =
  fromMaybe empty (refine lowerValue lowerInclusive upperValue upperInclusive)

-- | Constructs a range refining the bounds.
-- Returns 'Nothing' if the lower bound is greater than the upper one, or if they are equal without both being inclusive.
--
-- A bound is 'Nothing' when it is unbounded, in which case its inclusivity is irrelevant.
refine :: forall a. (IsRangeElement a) => Maybe a -> Bool -> Maybe a -> Bool -> Maybe (Range a)
refine (Just lower) True (Just upper) False
  | lower > upper || lower == upper = Nothing
  | otherwise = Just (BoundedRange lower upper True False)
refine lowerValue lowerInclusive upperValue upperInclusive =
  let successor = rangeElementSuccessor @a
      -- Canonicalize a discrete subtype: an exclusive lower bound or an inclusive upper one
      -- moves to the successor, where the bound is inclusive or exclusive respectively.
      canonicalizeLower value inclusive = case successor of
        Nothing -> (Just value, inclusive)
        Just next -> (if inclusive then Just value else next value, True)
      canonicalizeUpper value inclusive = case successor of
        Nothing -> (Just value, inclusive)
        Just next -> (if inclusive then next value else Just value, False)
      (lower, lowerInclusive') = maybe (Nothing, True) (\value -> canonicalizeLower value lowerInclusive) lowerValue
      (upper, upperInclusive') = maybe (Nothing, False) (\value -> canonicalizeUpper value upperInclusive) upperValue
   in case (lower, upper) of
        (Just lower, Just upper)
          | lower > upper -> Nothing
          | lower == upper && not (lowerInclusive' && upperInclusive') -> Nothing
        _ -> Just case (lower, upper) of
          (Just lower, Just upper) -> BoundedRange lower upper lowerInclusive' upperInclusive'
          (Just lower, Nothing) -> LowerBoundedRange lower lowerInclusive'
          (Nothing, Just upper) -> UpperBoundedRange upper upperInclusive'
          (Nothing, Nothing) -> UnboundedRange

-- | Merge two ranges if they are overlapping or adjacent.
-- Returns 'Just' the merged range if they overlap or are adjacent, 'Nothing' otherwise.
--
-- Two ranges are adjacent if one ends exactly where the other begins, with at least one of the touching bounds being inclusive.
mergeIfOverlappingOrAdjacent :: forall a. (Ord a) => Range a -> Range a -> Maybe (Range a)
mergeIfOverlappingOrAdjacent = \case
  EmptyRange -> Just
  range1 -> \case
    EmptyRange -> Just range1
    range2
      | lowerEndpoint range2 < lowerEndpoint range1 -> mergeIfOverlappingOrAdjacent range2 range1
      | otherwise ->
          let upper1 = upperEndpoint range1
              touching = case (upper1, lowerEndpoint range2) of
                (Nothing, _) -> True
                (_, Nothing) -> True
                (Just (upper, upperInclusive), Just (lower, lowerInclusive)) ->
                  upper > lower || (upper == lower && (upperInclusive || lowerInclusive))
           in if touching
                then Just (fromEndpoints (lowerEndpoint range1) (maxUpper upper1 (upperEndpoint range2)))
                else Nothing
  where
    -- Unbounded is the greatest upper bound, otherwise the greater value or the inclusive one at the same value.
    maxUpper upper1 upper2 = case (upper1, upper2) of
      (Nothing, _) -> Nothing
      (_, Nothing) -> Nothing
      (Just endpoint1, Just endpoint2) -> Just (if compareEndpoint endpoint1 endpoint2 == LT then endpoint2 else endpoint1)
    compareEndpoint (value1, inclusive1) (value2, inclusive2) = compare value1 value2 <> compare inclusive1 inclusive2
    fromEndpoints lower upper = case (lower, upper) of
      (Nothing, Nothing) -> UnboundedRange
      (Just (lower, lowerInclusive), Nothing) -> LowerBoundedRange lower lowerInclusive
      (Nothing, Just (upper, upperInclusive)) -> UpperBoundedRange upper upperInclusive
      (Just (lower, lowerInclusive), Just (upper, upperInclusive)) -> BoundedRange lower upper lowerInclusive upperInclusive
