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

module Network.Cloudflare.Worker.Binding.VPC (
  VPC,
  VPCClass,
  VPCRequest,
  VPCRequestClass,
  fetch,
) where

import GHC.Wasm.Object.Builtins
import GHC.Wasm.Web.Generated.AbortSignal
import GHC.Wasm.Web.Generated.Headers (HeadersClass)
import GHC.Wasm.Web.Generated.Request
import GHC.Wasm.Web.Generated.Response
import GHC.Wasm.Web.Generated.URL
import Prelude hiding (all, head)

----------------
-- Core types
----------------

type data VPCClass :: Prototype

type instance SuperclassOf VPCClass = 'Nothing

type VPC = JSObject VPCClass

type VPCRequestClass = UnionClass '[JSByteStringClass, RequestClass, URLClass]

type VPCRequest = JSObject VPCRequestClass

type VPCFetchOptionsFields =
  '[ '("method", NullableClass JSByteStringClass)
   , '("headers", NullableClass HeadersClass)
   , '("body", NullableClass JSByteStringClass)
   , '("signal", NullableClass AbortSignalClass)
   ]

type VPCFetchOptionsClass = JSDictionaryClass VPCFetchOptionsFields

type VPCFetchOptions = JSObject VPCFetchOptionsClass

fetch :: VPC -> Request -> Maybe VPCFetchOptions -> IO (Promise ResponseClass)
fetch ae req opts = js_fetch ae req (toNullable opts)

foreign import javascript safe "$1.fetch($2, $3)"
  js_fetch ::
    VPC ->
    Request ->
    Nullable VPCFetchOptionsClass ->
    IO (Promise ResponseClass)
