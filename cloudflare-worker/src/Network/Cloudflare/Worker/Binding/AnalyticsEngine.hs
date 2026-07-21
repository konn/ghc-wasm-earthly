{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeData #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UnliftedDatatypes #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

module Network.Cloudflare.Worker.Binding.AnalyticsEngine (
  AnalyticsEngine,
  AnalyticsEngineClass,
  writeDataPoint,
  js_writeDataPoint,
) where

import Data.ByteString qualified as BS
import Data.Coerce (coerce)
import Data.String (IsString)
import Data.Vector qualified as V
import GHC.Wasm.Object.Builtins
import Prelude hiding (all, head)

----------------
-- Core types
----------------

type data AnalyticsEngineClass :: Prototype

type instance SuperclassOf AnalyticsEngineClass = 'Nothing

type AnalyticsEngine = JSObject AnalyticsEngineClass

newtype Index = Index BS.ByteString
  deriving newtype (IsString, Eq, Ord, Show)

writeDataPoint :: AnalyticsEngine -> V.Vector BS.ByteString -> V.Vector Double -> Index -> IO ()
writeDataPoint engine blobs doubles index = do
  blobsFrozen <- toFrozenArray <$> mapM fromHaskellByteString blobs
  let !doublesFrozen = toFrozenArray $ V.map toJSPrim doubles
  !indices <- toFrozenArray . V.singleton <$> fromHaskellByteString (coerce index)
  js_writeDataPoint engine blobsFrozen doublesFrozen indices

foreign import javascript unsafe "$1.writeDataPoint({ blobs: $2, doubles: $3, indexes: $4 })"
  js_writeDataPoint ::
    AnalyticsEngine ->
    FrozenArray JSByteStringClass ->
    FrozenArray (JSPrimClass Double) ->
    FrozenArray JSByteStringClass ->
    IO ()
