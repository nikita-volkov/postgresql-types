module PostgresqlTypes.UuidSpec (spec) where

import qualified Data.ByteString as ByteString
import Data.Data (Proxy (Proxy))
import qualified Data.UUID as UUID
import qualified PostgresqlTypes.Algebra as Algebra
import qualified PostgresqlTypes.Uuid as Uuid
import Prelude
import qualified PtrPeeker
import qualified PtrPoker.Write as Write
import Test.Hspec
import Test.QuickCheck
import Test.QuickCheck.Instances ()
import qualified UnitTests.Scripts as Scripts

spec :: Spec
spec = do
  describe "Show/Read laws" do
    Scripts.testShowRead (Proxy @Uuid.Uuid)

  describe "IsPrimitive laws" do
    Scripts.testIsPrimitive (Proxy @Uuid.Uuid)

  describe "Binary representation" do
    it "uses network byte order across both 64-bit words" do
      let uuid = Uuid.fromUUID (UUID.fromWords64 0x0011223344556677 0x8899aabbccddeeff)
          bytes = ByteString.pack [0x00, 0x11, 0x22, 0x33, 0x44, 0x55, 0x66, 0x77, 0x88, 0x99, 0xaa, 0xbb, 0xcc, 0xdd, 0xee, 0xff]
      Write.toByteString (Algebra.binaryEncoder uuid) `shouldBe` bytes
      PtrPeeker.runVariableOnByteString (Algebra.binaryDecoder @Uuid.Uuid) bytes `shouldBe` Right (Right uuid)

  describe "Constructors" do
    describe "fromUUID" do
      it "creates Uuid from UUID" do
        let uuid = UUID.nil
            pgUuid = Uuid.fromUUID uuid
        Uuid.toUUID pgUuid `shouldBe` uuid

  describe "Accessors" do
    describe "toUUID" do
      it "extracts UUID value" do
        let uuid = UUID.nil
            pgUuid = Uuid.fromUUID uuid
        Uuid.toUUID pgUuid `shouldBe` uuid

  describe "Property Tests" do
    it "roundtrips through toUUID and fromUUID" do
      property \(uuid :: UUID.UUID) ->
        let pgUuid = Uuid.fromUUID uuid
         in Uuid.toUUID pgUuid === uuid

    it "roundtrips through fromUUID and toUUID" do
      property \(pgUuid :: Uuid.Uuid) ->
        let uuid = Uuid.toUUID pgUuid
            pgUuid' = Uuid.fromUUID uuid
         in pgUuid' === pgUuid
