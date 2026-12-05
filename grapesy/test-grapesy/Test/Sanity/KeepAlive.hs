{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Sanity.KeepAlive (tests) where

import Control.Concurrent
import Control.Exception
import Data.ByteString.Lazy qualified as BS.Lazy
import Data.Proxy
import Network.HTTP2.Client qualified as HTTP2
import Test.Tasty
import Test.Tasty.HUnit

import Network.GRPC.Client qualified as Client
import Network.GRPC.Common
import Network.GRPC.Common.Binary

import Test.Util.FrameLevelServer (Script, Frame(..), FrameHeader(..))
import Test.Util.FrameLevelServer qualified as Frame
import Test.Util.RawTestServer qualified as Raw

{-------------------------------------------------------------------------------
  List of tests
-------------------------------------------------------------------------------}

tests :: TestTree
tests = testGroup "Test.Sanity.KeepAlive" [
      testCase "unresponsivePeer"     test_unresponsivePeer
    , testGroup "quietConnection" [
          testCase "withKeepAlive"    test_quietWithKeepAlive
        , testCase "withoutKeepAlive" test_quietWithoutKeepAlive
        ]
    ]

{-------------------------------------------------------------------------------
  Main test: verify that we notice an unresponsive peer
-------------------------------------------------------------------------------}

test_unresponsivePeer :: Assertion
test_unresponsivePeer =
    Frame.withScript Nothing unresponsive $ \server getHandlerResults -> do
      result :: Either SomeException () <- try $
        Client.withConnection connParams server $ \conn -> do
          threadDelay 4_000_000 -- 4s
          Client.withRPC conn def (Proxy @TestRpc) $ \call ->
            Client.sendFinalInput call BS.Lazy.empty
      case result of
        Left e | Just HTTP2.ConnectionIsTimeout <- fromException e ->
          return ()
        _otherwise ->
          assertFailure $ "Unexpected result: " ++ show result
      results <- getHandlerResults
      assertEqual "handler results" [()] results
  where
    connParams :: Client.ConnParams
    connParams = def {
          Client.connKeepAlive = Just Client.KeepAlive{
              keepAliveInterval  = 1
            , keepAliveAckWindow = 1
            }
        }

    -- Complete the handshake, then never acknowledge any PING
    unresponsive :: Script ()
    unresponsive = do
        Frame.handshake
        Frame.ignore $ \frame ->
             Frame.defaultNoiseFilter frame
          || frameType (frameHeader frame) == 0x6 -- PING

{-------------------------------------------------------------------------------
  For a peer that /does/ answer pings (the raw server is based on an @http2@
  server, which will respond to pings), verify that no connections are broken
  even when there is no RPC traffic, with or without keep-alive enabled.

  This is especially important for long running RPCs. However, grapesy and
  @http2@ do not distinguish between a quiet connection with open streams and
  one without, so for simplicity we test on an open connection without any
  calls.
-------------------------------------------------------------------------------}

test_quietWithKeepAlive :: Assertion
test_quietWithKeepAlive = withEmptyGrpcResponse $ \addr ->
    Client.withConnection connParams (Client.ServerInsecure addr) $ \conn -> do
      threadDelay 2_000_000 -- 2s, well past interval + ack window
      roundTrip conn
  where
    connParams :: Client.ConnParams
    connParams = def{
         -- 1 ping/sec is below @http2@'s default ping rate limit
         Client.connKeepAlive = Just Client.KeepAlive{
             keepAliveInterval  = 1
           , keepAliveAckWindow = 1
           }
       }

test_quietWithoutKeepAlive :: Assertion
test_quietWithoutKeepAlive = withEmptyGrpcResponse $ \addr ->
    Client.withConnection def (Client.ServerInsecure addr) $ \conn -> do
      -- At some point @http2@ introduced a default 30s timeout for idle
      -- connections. That default is not appropriate for an RPC framework.
      threadDelay 35_000_000 -- 35s
      roundTrip conn

{-------------------------------------------------------------------------------
  Internal auxiliary
-------------------------------------------------------------------------------}

type TestRpc = RawRpc "KeepAlive" "ping"

type instance RequestMetadata          TestRpc = NoMetadata
type instance ResponseInitialMetadata  TestRpc = NoMetadata
type instance ResponseTrailingMetadata TestRpc = NoMetadata

-- | Single RPC round-trip; throws if the connection is no longer usable
roundTrip :: Client.Connection -> IO ()
roundTrip conn =
    Client.withRPC conn def (Proxy @TestRpc) $ \call -> do
      Client.sendFinalInput call BS.Lazy.empty
      NoMetadata <- Client.recvTrailers call
      return ()

withEmptyGrpcResponse :: (Client.Address -> IO a) -> IO a
withEmptyGrpcResponse = Raw.respondWith (\_reqBody -> Raw.emptyGrpcResponse)

