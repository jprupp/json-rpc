-- | Not exported by the package: the one helper that lets each JSON instance
-- be written once, as an 'Encoding'.
module Network.JSONRPC.Internal
( encodingToValue
) where

import           Data.Aeson          (Encoding, Value, eitherDecode)
import           Data.Aeson.Encoding (encodingToLazyByteString)

-- | The 'Value' that an 'Encoding' stands for, read from its bytes. It is for
-- @toJSON = encodingToValue . toEncoding@: the JSON of a type is written once,
-- in its @toEncoding@. An encoding that is not JSON is a bug in the instance
-- that wrote it, so this calls 'error' and does not guess a value.
encodingToValue :: Encoding -> Value
encodingToValue e =
    case eitherDecode (encodingToLazyByteString e) of
        Left err -> error $ "Network.JSONRPC.Internal.encodingToValue: " ++ err
        Right v  -> v
