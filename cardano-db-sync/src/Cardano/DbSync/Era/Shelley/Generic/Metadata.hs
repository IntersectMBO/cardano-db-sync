{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Cardano.DbSync.Era.Shelley.Generic.Metadata (
  TxMetadataValue (..),
  fromAllegraMetadata,
  fromAlonzoMetadata,
  fromShelleyMetadata,
  fromMaryMetadata,
  metadataValueToJsonNoSchema,
  metadataKeyNesting,
  metadataKeyNestingExceeded,
  metadataKeyNestingLimit,
  fromMetadatum,
) where

import qualified Cardano.Ledger.Allegra.TxAuxData as Allegra
import Cardano.Ledger.Alonzo.Scripts (AlonzoEraScript)
import qualified Cardano.Ledger.Alonzo.TxAuxData as Alonzo
import qualified Cardano.Ledger.Shelley.TxAuxData as Shelley
import Cardano.Prelude
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Aeson
import qualified Data.Aeson.Text as Aeson.Text
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString.Short as SBS
import qualified Data.Map.Strict as Map
import Data.MemPack.Buffer (byteArrayToShortByteString)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Lazy as Text.Lazy
import Data.Tuple.Extra (both)
import qualified Data.Vector as Vector
import Ouroboros.Consensus.Cardano.Block (AllegraEra, MaryEra, ShelleyEra)

data TxMetadataValue
  = TxMetaMap ![(TxMetadataValue, TxMetadataValue)]
  | TxMetaList ![TxMetadataValue]
  | TxMetaNumber !Integer -- -2^64 .. 2^64-1
  | TxMetaBytes !ByteString
  | TxMetaText !Text
  deriving (Eq, Ord, Show)

fromAllegraMetadata :: Allegra.AllegraTxAuxData AllegraEra -> Map Word64 TxMetadataValue
fromAllegraMetadata (Allegra.AllegraTxAuxData mdMap _scripts) =
  Map.map fromMetadatum mdMap

fromAlonzoMetadata :: AlonzoEraScript era => Alonzo.AlonzoTxAuxData era -> Map Word64 TxMetadataValue
fromAlonzoMetadata aux =
  Map.map fromMetadatum $ Alonzo.atadMetadata aux

fromShelleyMetadata :: Shelley.ShelleyTxAuxData ShelleyEra -> Map Word64 TxMetadataValue
fromShelleyMetadata (Shelley.ShelleyTxAuxData mdMap) =
  Map.map fromMetadatum mdMap

fromMaryMetadata :: Allegra.AllegraTxAuxData MaryEra -> Map Word64 TxMetadataValue
fromMaryMetadata (Allegra.AllegraTxAuxData mdMap _scripts) =
  Map.map fromMetadatum mdMap

metadataValueToJsonNoSchema :: TxMetadataValue -> Aeson.Value
metadataValueToJsonNoSchema = conv
  where
    conv :: TxMetadataValue -> Aeson.Value
    conv (TxMetaNumber n) = Aeson.Number (fromInteger n)
    conv (TxMetaBytes bs) =
      Aeson.String
        ( bytesPrefix
            <> Text.decodeLatin1 (Base16.encode bs)
        )
    conv (TxMetaText txt) = Aeson.String txt
    conv (TxMetaList vs) = Aeson.Array (Vector.fromList (map conv vs))
    conv (TxMetaMap kvs) =
      Aeson.object
        [ (Aeson.fromText $ convKey k, conv v)
        | (k, v) <- kvs
        ]

    -- Metadata allows any value as a key, not just string as JSON does.
    -- For simple types we just convert them to string dirctly.
    -- For structured keys we render them as JSON and use that as the string.
    convKey :: TxMetadataValue -> Text
    convKey (TxMetaNumber n) = Text.pack (show n)
    convKey (TxMetaBytes bs) =
      bytesPrefix
        <> Text.decodeLatin1 (Base16.encode bs)
    convKey (TxMetaText txt) = txt
    convKey v =
      Text.Lazy.toStrict
        . Aeson.Text.encodeToLazyText
        $ conv v

-- -------------------------------------------------------------------------------------------------

-- | A structured key is flattened to text and escaped again by each structured key
-- enclosing it, so the render doubles per level while the CBOR grows by two bytes.
metadataKeyNestingLimit :: Int
metadataKeyNestingLimit = 6

metadataKeyNestingExceeded :: TxMetadataValue -> Bool
metadataKeyNestingExceeded = (> metadataKeyNestingLimit) . metadataKeyNesting

metadataKeyNesting :: TxMetadataValue -> Int
metadataKeyNesting = \case
  TxMetaNumber {} -> 0
  TxMetaBytes {} -> 0
  TxMetaText {} -> 0
  TxMetaList vs -> maxOr0 (map metadataKeyNesting vs)
  TxMetaMap kvs -> maxOr0 [max (keyNesting k) (metadataKeyNesting v) | (k, v) <- kvs]
  where
    keyNesting :: TxMetadataValue -> Int
    keyNesting = \case
      TxMetaNumber {} -> 0
      TxMetaBytes {} -> 0
      TxMetaText {} -> 0
      TxMetaList vs -> 1 + maxOr0 (map metadataKeyNesting vs)
      TxMetaMap kvs -> 1 + maxOr0 [max (keyNesting k) (metadataKeyNesting v) | (k, v) <- kvs]

    maxOr0 :: [Int] -> Int
    maxOr0 = foldl' max 0

-- -------------------------------------------------------------------------------------------------

-- | JSON strings that are base16 encoded and prefixed with 'bytesPrefix' will
-- be encoded as CBOR bytestrings.
bytesPrefix :: Text
bytesPrefix = "0x"

fromMetadatum :: Shelley.Metadatum -> TxMetadataValue
fromMetadatum = \case
  Shelley.I x -> TxMetaNumber x
  Shelley.B x -> TxMetaBytes (SBS.fromShort (byteArrayToShortByteString x))
  Shelley.S x -> TxMetaText x
  Shelley.List xs -> TxMetaList $ map fromMetadatum xs
  Shelley.Map xs -> TxMetaMap $ map (both fromMetadatum) xs
