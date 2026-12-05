# Revision history for grapesy

## 1.3.0 -- not yet released

* Client connections no longer close after 30s without receiving any frames.
  Previously `http2`'s default idle timeout applied to insecure connections
  (and, with `http2-tls < 0.5.5`, to secure connections) unless overridden.
* Keep-alive configuration has moved from `HTTP2Settings` to `ConnParams`.
  _Note:_ values are now specified in seconds, rather than microseconds.
* Idle timeouts without keep-alive pings are no longer supported.
* Keep-alive now also works for secure (TLS) connections.
* Require `http2-tls >= 0.5.5`.
* Use `http2-5.4.14`.
* Bump version bounds.

## 1.2.3 -- 2026-11-06

* Update haddocks for `withRPC` for the changes made in 1.2.0 [#391]
* Add `setOnCancellation` and `expectCancellation` [#391]
* If a call is cancelled by the client aborting, that abort is propagated
  (previously a `GrpcException` would be thrown instead).
* Use `http2-5.4.13`.

## 1.2.2 -- 2026-10-30

* Support configurable HTTP/2 client idle timeout and keepalive ping, via
  `http2ClientIdleTimeout` and `http2ClientKeepAlivePingInterval` in
  `HTTP2Settings` [#228/#380, Adrian Huetter]
* Support for (non-standard) CBOR RPC [#383, Finley McIlwaine]
  Requires `grpc-spec >= 1.1.1`.
* Use `http2-5.4.12`, relax bounds
* Silence harmless (and hard to prevent) uncaught exceptions in test suite

## 1.2.1 -- 2026-09-29

* Bump `http2` to 5.4.6
* Extend test suite with some HPACK/trailers tests
* Add `http2IPv6Only` [#378, with Noah Harvey]

## 1.2.0 -- 2026-09-02

* Use `http2-5.4.4` (which brings in `crypton-1.1.*`).
* Improve handling of `http2` exceptions
* Reduce test-suite flakiness
* `recvNextOutputElem` checks trailing metadata [#369]
* Consider leaving the scope of `withRPC` to be a cancellation until the call is
  finished (sending `RST_STREAM` to the server and raising a `GrpcException`
  with `GrpcCancelled` in the client), even if the client has already sent their
  final message [#372]. The `RST_STREAM` tells the server that the client is no
  longer interested in receiving any more messages from the server; it's
  therefore independent from whether or not the client has sent _its_ final
  message _to_ the server.
  **NOTE**: While this change was made in version 1.2.0, the Haddocks were not
  updated until version 1.2.3.
* The set of trailers included in a response no longer need to be static per
  RPC, but can vary based on the request; see
  `setResponseInitialMetadataAndTrailers` [#375]
* HTTP `Trailer` header (which announces which trailers a server might send)
  can now be inspected by clients
* Improve documentation of `exponentialBackoff` [#332, Mako Bates]
* Support for GHC 9.12 and 9.14
* Various other bounds [#348, Erik de Castro Lopo; and others]
* Test against v1.83 of the official gRPC interop tests [#371]

## 1.1.1 -- 2025-10-09

* Support `openConnection/closeConnection`

## 1.1.0 -- 2025-07-17

* User-specified actions on connection/disconnect/reconnect [#280]
  - Overhaul `ReconnectPolicy` to allow making `ReconnectDecision`s after
    running some `IO` action.
  - Introduce `ReconnectDecision`, which specifies the `ReconnectTo` target, the
    `OnConnection` action to run upon reconnection, and the next
    `ReconnectPolicy`.
  - Add `OnConnection` actions to `ConnParams` and `ReconnectDecision` so that
    users can track whether a connection is actually connected.
* `Network.GRPC.Common.Protobuf` does not import from `Data.ProtoLens.Labels`,
  to avoid problems with `lens` [#283, Leonid Onokhov].
  NOTE: Users who want to rely on this will also need
  https://github.com/google/proto-lens/pull/515.
* Lower bound on `http2-tls` changed to 0.4.9 [#289]

## 1.0.1 -- 2025-04-01

* Support unix sockets [#275, Sjoerd Visscher]

## 1.0.0 -- 2025-01-22

* First released version.
