module PostgresqlTypes.TimestampSpec (spec) where

import Data.Data (Proxy (Proxy))
import qualified Data.Time as Time
import qualified PostgresqlTypes.Timestamp as Timestamp
import Prelude
import Test.Hspec
import Test.QuickCheck
import qualified UnitTests.Scripts as Scripts

spec :: Spec
spec = do
  describe "Show/Read laws" do
    Scripts.testShowRead (Proxy @Timestamp.Timestamp)

  describe "IsPrimitive laws" do
    Scripts.testIsPrimitive (Proxy @Timestamp.Timestamp)

  describe "Constructors" do
    describe "normalizeFromLocalTime" do
      it "creates Timestamp from LocalTime" do
        let day = Time.fromGregorian 2023 6 15
            tod = Time.TimeOfDay 12 30 45
            localTime = Time.LocalTime day tod
            pgTimestamp = Timestamp.normalizeFromLocalTime localTime
        Timestamp.toLocalTime pgTimestamp `shouldBe` localTime

      it "handles epoch" do
        let day = Time.fromGregorian 2000 1 1
            tod = Time.TimeOfDay 0 0 0
            localTime = Time.LocalTime day tod
            pgTimestamp = Timestamp.normalizeFromLocalTime localTime
        Timestamp.toLocalTime pgTimestamp `shouldBe` localTime

      it "normalizes 24:00:00 to the next day" do
        let day = Time.fromGregorian 2000 1 1
            localTime = Time.LocalTime day (Time.TimeOfDay 24 0 0)
        Timestamp.toLocalTime (Timestamp.normalizeFromLocalTime localTime)
          `shouldBe` Time.LocalTime (Time.addDays 1 day) Time.midnight

    describe "refineFromLocalTime" do
      it "accepts a LocalTime within range and precision" do
        let day = Time.fromGregorian 2023 6 15
            tod = Time.TimeOfDay 12 30 45
            localTime = Time.LocalTime day tod
        fmap Timestamp.toLocalTime (Timestamp.refineFromLocalTime localTime) `shouldBe` Just localTime

      it "rejects a LocalTime with sub-microsecond precision" do
        let day = Time.fromGregorian 2023 6 15
            tod = Time.TimeOfDay 12 30 45.1234565
            localTime = Time.LocalTime day tod
        Timestamp.refineFromLocalTime localTime `shouldBe` Nothing

      it "rejects 24:00:00 because it normalizes to the next day" do
        let localTime = Time.LocalTime (Time.fromGregorian 2000 1 1) (Time.TimeOfDay 24 0 0)
        Timestamp.refineFromLocalTime localTime `shouldBe` Nothing

  describe "Accessors" do
    describe "toLocalTime" do
      it "extracts LocalTime value" do
        let day = Time.fromGregorian 2023 6 15
            tod = Time.TimeOfDay 12 30 45
            localTime = Time.LocalTime day tod
            pgTimestamp = Timestamp.normalizeFromLocalTime localTime
        Timestamp.toLocalTime pgTimestamp `shouldBe` localTime

      it "handles microseconds around the PostgreSQL epoch" do
        let epoch = Time.fromGregorian 2000 1 1
        Timestamp.toLocalTime (Timestamp.normalizeFromMicroseconds (-1))
          `shouldBe` Time.LocalTime (Time.addDays (-1) epoch) (Time.TimeOfDay 23 59 59.999999)
        Timestamp.toLocalTime (Timestamp.normalizeFromMicroseconds 1)
          `shouldBe` Time.LocalTime epoch (Time.TimeOfDay 0 0 0.000001)

      it "matches the existing conversion at supported range boundaries" do
        mapM_
          ( \micros ->
              let timestamp = Timestamp.normalizeFromMicroseconds micros
                  epoch = Time.LocalTime (Time.fromGregorian 2000 1 1) Time.midnight
                  expected = Time.addLocalTime (fromIntegral (Timestamp.toMicroseconds timestamp) / 1_000_000) epoch
               in Timestamp.toLocalTime timestamp `shouldBe` expected
          )
          [minBound, -210866803200000000, 9214646400000000000, maxBound]

  describe "Property Tests" do
    it "matches the existing LocalTime conversion across the finite range" do
      property \(pgTimestamp :: Timestamp.Timestamp) ->
        let epoch = Time.LocalTime (Time.fromGregorian 2000 1 1) Time.midnight
            expected = Time.addLocalTime (fromIntegral (Timestamp.toMicroseconds pgTimestamp) / 1_000_000) epoch
         in Timestamp.toLocalTime pgTimestamp === expected

    it "roundtrips through toLocalTime and normalizeFromLocalTime" do
      property \(pgTimestamp :: Timestamp.Timestamp) ->
        let localTime = Timestamp.toLocalTime pgTimestamp
            pgTimestamp' = Timestamp.normalizeFromLocalTime localTime
         in pgTimestamp' === pgTimestamp

    it "roundtrips through normalizeFromLocalTime and toLocalTime for valid LocalTimes" do
      property \(pgTimestamp :: Timestamp.Timestamp) ->
        let localTime = Timestamp.toLocalTime pgTimestamp
            restored = Timestamp.normalizeFromLocalTime localTime
         in Timestamp.toLocalTime restored === localTime
