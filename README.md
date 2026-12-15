json-rpc
========

Fully-featured JSON-RPC 2.0 library for Haskell programs.

This JSON-RPC library is fully-compatible with JSON-RPC 2.0 and 1.0. It
provides an interface that combines a JSON-RPC client and server. It can
set and keep track of request ids to parse responses.  There is support
for sending and receiving notifications. You may use any underlying
transport.  Basic TCP client and server provided.

A JSON-RPC application using this interface is considered to be
peer-to-peer, as it can send and receive all types of JSON-RPC message
independent of whether it originated the connection.

[Documentation](http://hackage.haskell.org/package/json-rpc)

[Examples](https://github.com/xenog/json-rpc/tree/master/examples)


## Building

`nix build` builds the library and runs its tests; `nix develop` opens a shell with GHC and Cabal.
`nix flake check` runs the tests again. Stack and Cabal work as usual.
