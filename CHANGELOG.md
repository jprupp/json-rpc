# Changelog
All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](http://keepachangelog.com/en/1.0.0/)
and this project adheres to [Semantic Versioning](http://semver.org/spec/v2.0.0.html).

## 2.0.0 - Unreleased

### Changed
- Breaking: no more `JSONRPCT` monad transformer and no more `runJSONRPCT`.
  The `Session` is an explicit first argument of `sendRequest`, `sendBatchRequest`,
  `receiveRequest`, `receiveBatchRequest`, `sendResponse`, `sendBatchResponse`,
  `sendMessage` and `processIncoming`. `jsonrpcTCPClient` and `jsonrpcTCPServer` take
  an action `Session -> m a`. `withSession` replaces `runJSONRPCT` for other transports.
- Breaking: the library no longer uses `monad-logger`. You provide a `Logger`
  (`Level -> Text -> IO ()`), taken by `withSession`, `jsonrpcTCPClient`, `jsonrpcTCPServer`,
  `initSession` and `decodeConduit`. Its levels are `LevelDebug`,
  `LevelInfo`, `LevelWarn` and `LevelError`, as in `monad-logger`.
- Breaking: the API is plain `IO` and the library no longer depends on `unliftio`.
  The whole API is plain `IO`: `withSession`, `jsonrpcTCPClient` and `jsonrpcTCPServer` take
  and return `IO` actions (`Session -> IO a`), `withSession` and `decodeConduit` use conduits
  over `IO`, and no function has a `MonadIO` constraint. Callers in another monad wrap these calls with their own run-in-IO,
  e.g. `withRunInIO` from `unliftio-core`. Threads come from `async`, STM from `stm`.
- The library no longer depends on `mtl`, `transformers` (directly) or `monad-logger`.
- Migration: instead of running in `JSONRPCT`, pass the `Session` explicitly and pass
  a `Logger` where you used a logging monad (`\_ _ -> pure ()` to ignore messages).
- The library no longer depends on `time`, which only the examples use.
- One list of dependencies per component (library, test suite, each example),
  checked with `-Wunused-packages`.
- The JSON of `Request`, `Response`, `ErrorObj`, `Id`, `BatchRequest`,
  `BatchResponse` and `Message` is written once, in `toEncoding`;
  `toJSON = encodingToValue . toEncoding` (a private helper that reads the
  encoding's bytes back as a `Value`). The messages have the same keys and
  values, but the keys are now written in a fixed order (`jsonrpc`, `method`,
  `id`, `params` in a 2.0 request; `id`, then `result` or `error` in a
  response), not sorted. The params and results inside the messages stay
  `Value`s, as before.

### Fixed
- A 1.0 response with a `result` of `null` and an `error` of `null` is a success
  with an empty result. It was refused as invalid, so `sendRequest` waited for ever.

## 1.1.4 - 2026-12-15

### Changed
- Builds with `-Wall -Wcompat`, with no warnings.
- `flake.nix`: the package and a development shell.
- The test suite is named `spec`.

## 1.1.3 - 2026-08-18

### Fixed
- Correct JSON identity test for requests that have null params.
- Refactor to eliminate use of `head`.

## 1.1.2 - 2025-05-09

### Fixed
- Correct Arbitraty instance for errors.

## 1.1.1 - 2023-03-14

### Fixed
- Close TBMChan when the session is closed

## 1.1.0 - 2023-12-29

### Changed
- Update dependency to Aeson 2.2.

## 1.0.4 - 2022-05-15

### Fixed
- Remove `Arbitrary Value` instance because it is already provided by the `aeson` package.

### Changed
- Relax restrictions on `params` field for JSON-RPCv1 requests.
- Bump minimum version of `aeson` accordingly.

## 1.0.3 - 2020-06-19

### Changed
- `LogSource` (defined in `monad-logger`) for this library is set to `"json-rpc"` so that logs can be filtered base on it.

## 1.0.2 - 2020-06-12
### Changed
- Change license to MIT.

## 1.0.1 - 2019-01-01
### Fixed
- Correct JSON-RPC 2.0 methods returning null result.

## 1.0.0 - 2018-08-12
### Added
- Complete JSON-RPC 1.0 and 2.0 support.
- Ability to use either endpoint to send and receive requests, responses or notifications.
- Simple TCP client/server implementation available.
- Example files.
- Exhaustive test suite.
- Compatibility with GHC 8.4.
- Support semantic versioning.
- Add a changelog.
