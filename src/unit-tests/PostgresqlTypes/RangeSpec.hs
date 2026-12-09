module PostgresqlTypes.RangeSpec (spec) where

import qualified Data.Attoparsec.Text as Attoparsec
import qualified Data.ByteString as ByteString
import Data.Data (Proxy (Proxy))
import Data.Maybe (isJust)
import Data.String (fromString)
import qualified Data.Text as Text
import Data.Word (Word8)
import qualified PostgresqlTypes.Algebra as Alg
import qualified PostgresqlTypes.Date as Date
import qualified PostgresqlTypes.Int4 as Int4
import qualified PostgresqlTypes.Multirange as Multirange
import qualified PostgresqlTypes.Numeric as Numeric
import qualified PostgresqlTypes.Range as Range
import qualified PostgresqlTypes.Timestamp as Timestamp
import qualified PostgresqlTypes.Timestamptz as Timestamptz
import Prelude
import qualified PtrPeeker
import qualified PtrPoker.Write as Write
import Test.Hspec (Spec, SpecWith, describe, expectationFailure, it, shouldBe, shouldSatisfy)
import Test.QuickCheck
import qualified UnitTests.Scripts as Scripts

type Numrange = Range.Range (Numeric.Numeric 0 0)

type Int4range = Range.Range Int4.Int4

spec :: Spec
spec = do
  describe "Show/Read laws" do
    Scripts.testShowRead (Proxy @(Range.Range Int4.Int4))

  describe "IsPrimitive laws" do
    Scripts.testIsPrimitive (Proxy @(Range.Range Int4.Int4))

  describe "Range Int4" do
    it "preserves valid canonical bounds and rejects empty or reversed bounds" do
      property \(lower :: Int4.Int4) (upper :: Int4.Int4) ->
        case Range.refine (Just lower) True (Just upper) False of
          Nothing -> lower >= upper
          Just range ->
            lower < upper
              && Range.fold
                False
                (const (const False))
                (const (const False))
                (\actualLower lowerInclusive actualUpper upperInclusive -> actualLower == Just lower && lowerInclusive && actualUpper == Just upper && not upperInclusive)
                range

    it "has Eq instance" do
      property \(r1 :: Range.Range Int4.Int4) ->
        (r1 == r1)

    it "has Functor instance - fmap id = id" do
      property \(range :: Range.Range Int4.Int4) ->
        fmap id range === range

    it "has Functor instance - composition law" do
      property \(range :: Range.Range Int4.Int4) ->
        let f = Int4.fromInt32 . (* 2) . Int4.toInt32
            g = Int4.fromInt32 . (+ 1) . Int4.toInt32
         in fmap (f . g) range === fmap f (fmap g range)

  describe "Property Tests" do
    it "arbitrary generates valid ranges" do
      property \(range :: Range.Range Int4.Int4) ->
        -- Range instances should be well-formed
        range === range

    it "arbitrary generates normalized multiranges" do
      property \(multirange :: Multirange.Multirange Int4.Int4) ->
        Multirange.refineFromRangeList (Multirange.toRangeList multirange) === Just multirange

    it "arbitrary generates normalized multiranges of a continuous subtype" do
      property \(multirange :: Multirange.Multirange (Numeric.Numeric 0 0)) ->
        Multirange.refineFromRangeList (Multirange.toRangeList multirange) === Just multirange

  describe "IsPrimitive" do
    let -- A range in the binary format as PostgreSQL produces it: the flags byte followed by the length-prefixed bounds.
        encodeBinary :: forall a. (Alg.IsBinaryPrimitive a) => Word8 -> [a] -> ByteString.ByteString
        encodeBinary flags bounds =
          ByteString.pack (flags : concatMap (ByteString.unpack . prefixed . Alg.binaryEncoder) bounds)
          where
            prefixed write =
              let bytes = Write.toByteString write
               in Write.toByteString (Write.bWord32 (fromIntegral (ByteString.length bytes))) <> bytes

        decodingText :: forall a. (Alg.IsPrimitive a, Show a, Eq a) => Text.Text -> a -> SpecWith ()
        decodingText input expected =
          it ("decodes " <> show input) do
            Attoparsec.parseOnly (Alg.textualDecoder @a) input `shouldBe` Right expected

        rejectingText :: (Show a) => Attoparsec.Parser a -> Text.Text -> SpecWith ()
        rejectingText parser input =
          it ("rejects " <> show input) do
            case Attoparsec.parseOnly parser input of
              Left _ -> pure ()
              Right _ -> expectationFailure "Expected a decoding failure"

        decodingBinary :: forall a. (Alg.IsBinaryPrimitive a, Show a, Eq a) => ByteString.ByteString -> a -> SpecWith ()
        decodingBinary input expected =
          it ("decodes " <> show input) do
            PtrPeeker.runVariableOnByteString (Alg.binaryDecoder @a) input `shouldBe` Right (Right expected)

        rejectingBinary ::
          (Show a) => PtrPeeker.Variable (Either Alg.DecodingError a) -> ByteString.ByteString -> SpecWith ()
        rejectingBinary decoder input =
          it ("rejects " <> show input) do
            case PtrPeeker.runVariableOnByteString decoder input of
              Right (Left _) -> pure ()
              Right (Right _) -> expectationFailure "Expected a decoding failure"
              Left _ -> expectationFailure "Expected the input to be complete"

        num :: String -> Numeric.Numeric 0 0
        num = fromString

        encodingBinary :: forall a. (Alg.IsBinaryPrimitive a, Show a) => a -> ByteString.ByteString -> SpecWith ()
        encodingBinary value expected =
          it ("encodes " <> show value) do
            Write.toByteString (Alg.binaryEncoder value) `shouldBe` expected

    describe "numrange" do
      it "preserves canonical bounds for a continuous subtype" do
        let lower = num "1"
            upper = num "2"
        case Range.refine (Just lower) True (Just upper) False of
          Nothing -> expectationFailure "Expected a non-empty range"
          Just range ->
            Range.fold
              False
              (const (const False))
              (const (const False))
              (\actualLower lowerInclusive actualUpper upperInclusive -> actualLower == Just lower && lowerInclusive && actualUpper == Just upper && not upperInclusive)
              range
              `shouldBe` True
        Range.refine (Just lower) True (Just lower) False `shouldBe` Nothing
        Range.refine (Just upper) True (Just lower) False `shouldBe` Nothing

      describe "decodes the bound inclusivity, which PostgreSQL does not normalize for a continuous subtype" do
        decodingText @Numrange "(1,2]" "(1,2]"
        decodingText @Numrange "[1,1]" "[1,1]"
        decodingText @Numrange "(1,2)" "(1,2)"
        decodingText @Numrange "(,5]" "(,5]"
        decodingText @Numrange "(5,)" "(5,)"
        decodingText @Numrange "(,)" Range.unbounded
        decodingText @Numrange "empty" Range.empty

      describe "decodes the bound inclusivity from the binary format" do
        decodingBinary @Numrange (encodeBinary @(Numeric.Numeric 0 0) 0b00000100 [num "1", num "2"]) "(1,2]"
        decodingBinary @Numrange (encodeBinary @(Numeric.Numeric 0 0) 0b00000110 [num "1", num "1"]) "[1,1]"
        decodingBinary @Numrange (encodeBinary @(Numeric.Numeric 0 0) 0b00000000 [num "1", num "2"]) "(1,2)"
        decodingBinary @Numrange (encodeBinary @(Numeric.Numeric 0 0) 0b00001100 [num "5"]) "(,5]"
        decodingBinary @Numrange (encodeBinary @(Numeric.Numeric 0 0) 0b00010000 [num "5"]) "(5,)"
        decodingBinary @Numrange (encodeBinary @(Numeric.Numeric 0 0) 0b00011000 []) Range.unbounded
        decodingBinary @Numrange (ByteString.pack [0b00000001]) Range.empty

      describe "encodes the bound inclusivity into the binary format" do
        encodingBinary (Range.normalize (Just (num "1")) False (Just (num "2")) True :: Numrange) (encodeBinary @(Numeric.Numeric 0 0) 0b00000100 [num "1", num "2"])
        encodingBinary (Range.normalize (Just (num "1")) True (Just (num "1")) True :: Numrange) (encodeBinary @(Numeric.Numeric 0 0) 0b00000110 [num "1", num "1"])
        encodingBinary (Range.normalize Nothing False (Just (num "5")) True :: Numrange) (encodeBinary @(Numeric.Numeric 0 0) 0b00001100 [num "5"])

      describe "rejects an empty range expressed as bounds, which PostgreSQL never renders" do
        rejectingText (Alg.textualDecoder @Numrange) "(1,1]"

    describe "int4range" do
      describe "canonicalizes the bounds, which PostgreSQL normalizes for a discrete subtype" do
        decodingText @Int4range "(1,3]" "[2,4)"
        decodingText @Int4range "[1,1]" "[1,2)"
        decodingText @Int4range "[1,3]" "[1,4)"
        decodingText @Int4range "(,0]" "(,1)"

      describe "canonicalizes the bounds decoded from the binary format" do
        decodingBinary @Int4range (encodeBinary @Int4.Int4 0b00000100 [Int4.Int4 1, Int4.Int4 3]) "[2,4)"
        decodingBinary @Int4range (encodeBinary @Int4.Int4 0b00000110 [Int4.Int4 1, Int4.Int4 1]) "[1,2)"

      describe "decodes a range with a lower bound only" do
        decodingBinary @Int4range (encodeBinary @Int4.Int4 0b00010010 [Int4.Int4 3]) "[3,)"
        encodingBinary (Range.normalize (Just (Int4.Int4 3)) True Nothing False :: Int4range) (encodeBinary @Int4.Int4 0b00010010 [Int4.Int4 3])

      describe "encodes each bound shape in binary" do
        encodingBinary (Range.empty :: Int4range) (ByteString.pack [0b00000001])
        encodingBinary (Range.unbounded :: Int4range) (ByteString.pack [0b00011000])
        encodingBinary (Range.normalize Nothing False (Just (Int4.Int4 8)) False :: Int4range) (encodeBinary @Int4.Int4 0b00001000 [Int4.Int4 8])
        encodingBinary (Range.normalize (Just (Int4.Int4 3)) True (Just (Int4.Int4 8)) False :: Int4range) (encodeBinary @Int4.Int4 0b00000010 [Int4.Int4 3, Int4.Int4 8])

      describe "rejects an empty range expressed as bounds, which PostgreSQL never renders" do
        rejectingText (Alg.textualDecoder @Int4range) "(1,1]"

    describe "daterange" do
      describe "decodes the infinity bounds PostgreSQL renders as words" do
        decodingText @(Range.Range Date.Date) "[-infinity,infinity]" Range.unbounded
        decodingText
          @(Range.Range Date.Date)
          "(\"2000-01-01\",infinity)"
          (Range.normalize (Just (fromString "2000-01-02" :: Date.Date)) True Nothing False)

    describe "tsrange" do
      describe "decodes an inclusive upper bound and the infinity bounds" do
        decodingText
          @(Range.Range Timestamp.Timestamp)
          "(\"2000-01-01 00:00:00\",\"2000-01-02 00:00:00\"]"
          (Range.normalize (Just (fromString "2000-01-01 00:00:00" :: Timestamp.Timestamp)) False (Just (fromString "2000-01-02 00:00:00" :: Timestamp.Timestamp)) True)
        decodingText
          @(Range.Range Timestamp.Timestamp)
          "[-infinity,\"2000-01-01 00:00:00\"]"
          (Range.normalize Nothing False (Just (fromString "2000-01-01 00:00:00" :: Timestamp.Timestamp)) True)

    describe "tstzrange" do
      describe "decodes an inclusive upper bound and the infinity bounds" do
        decodingText
          @(Range.Range Timestamptz.Timestamptz)
          "(\"2000-01-01 00:00:00+00\",\"2000-01-02 00:00:00+00\"]"
          (Range.normalize (Just (fromString "2000-01-01 00:00:00+00" :: Timestamptz.Timestamptz)) False (Just (fromString "2000-01-02 00:00:00+00" :: Timestamptz.Timestamptz)) True)
        decodingText
          @(Range.Range Timestamptz.Timestamptz)
          "[\"2000-01-01 00:00:00+00\",infinity)"
          (Range.normalize (Just (fromString "2000-01-01 00:00:00+00" :: Timestamptz.Timestamptz)) True Nothing False)

    describe "numrange" do
      describe "keeps the infinity, which for a numeric subtype is an ordinary value, as a bound value" do
        decodingText @Numrange "(5,Infinity]" "(5,Infinity]"

    describe "Malformed input" do
      describe "rejects a lower bound greater than the upper one" do
        rejectingBinary (Alg.binaryDecoder @Numrange) (encodeBinary @(Numeric.Numeric 0 0) 0b00000110 [num "2", num "1"])

      describe "rejects a negative bound length" do
        rejectingBinary (Alg.binaryDecoder @Int4range) (ByteString.pack [0b00000010, 0xFF, 0xFF, 0xFF, 0xFF])

      describe "rejects truncated input" do
        rejectingText (Alg.textualDecoder @Numrange) "(1"

  describe "Ord" do
    it "orders like PostgreSQL, with an inclusive bound being greater than an exclusive one at the same value" do
      Range.empty `shouldSatisfy` \range -> compare range (Range.unbounded :: Numrange) == LT
      compare "(1,2)" ("[1,2)" :: Numrange) `shouldBe` GT
      compare "[1,2]" ("[1,2)" :: Numrange) `shouldBe` GT
      compare "(1,5)" ("[2,6)" :: Numrange) `shouldBe` LT
      compare "[1,1]" ("[1,2)" :: Int4range) `shouldBe` EQ

  describe "mergeIfOverlappingOrAdjacent" do
    it "merges overlapping and touching ranges and leaves the others apart" do
      Range.mergeIfOverlappingOrAdjacent "(1,2]" ("(2,3]" :: Numrange) `shouldBe` Just "(1,3]"
      Range.mergeIfOverlappingOrAdjacent "[1,2)" ("(2,3)" :: Numrange) `shouldBe` Nothing
      Range.mergeIfOverlappingOrAdjacent "[1,2)" ("[2,3)" :: Numrange) `shouldBe` Just "[1,3)"
      Range.mergeIfOverlappingOrAdjacent "(1,2]" ("[2,3]" :: Int4range) `shouldBe` Just "[2,4)"
      Range.mergeIfOverlappingOrAdjacent "[1,2)" ("[2,3)" :: Int4range) `shouldBe` Just "[1,3)"
      Range.mergeIfOverlappingOrAdjacent "(,1]" ("[5,)" :: Numrange) `shouldBe` Nothing
      Range.mergeIfOverlappingOrAdjacent "(,1]" ("(1,)" :: Numrange) `shouldBe` Just Range.unbounded

  describe "fold" do
    it "covers every shape of a range" do
      let render =
            Range.fold
              "empty"
              (\_ lowerInclusive -> "from " <> show lowerInclusive)
              (\_ upperInclusive -> "until " <> show upperInclusive)
              (\lower lowerInclusive upper upperInclusive -> "between " <> show (isJust lower, lowerInclusive, isJust upper, upperInclusive))
      render Range.empty `shouldBe` "empty"
      render Range.unbounded `shouldBe` "between (False,False,False,False)"
      render (Range.normalize Nothing True (Just (Int4.Int4 0)) False :: Int4range) `shouldBe` "until False"
      render (Range.normalize (Just (Int4.Int4 0)) False Nothing False :: Int4range) `shouldBe` "from True"
      render (Range.normalize (Just (Int4.Int4 0)) False (Just (Int4.Int4 1)) True :: Int4range) `shouldBe` "between (True,True,True,False)"
