{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

module Test.Driver.ClientServer (
    ClientServerTest(..)
  , testClientServer
  , propClientServer
    -- * Configuration
  , ClientServerConfig(..)
  , ContentTypeOverride(..)
  , TlsSetup(..)
  , TlsFail(..)
  , TlsOk(..)
    -- ** Expected exceptions
  , DeliberateException(..)
  , isDeliberateException
  , isClientDisconnected
  , isInvalidRequestHeaders
  , isGrpc415
  , isGrpc400
  , isGrpcCancelled
  , isHandshakeFailed
  , isServerUnsupportedCompression
  , isClientUnsupportedCompression
  , isHandlerTerminated
    -- * Constructing clients
  , TestClient
  , simpleTestClient
    -- * Test failures
  , FirstTestFailure(..)
  ) where

import Control.Concurrent
import Control.Concurrent.Async
import Control.Concurrent.STM (STM, TVar, TMVar)
import Control.Concurrent.STM qualified as STM
import Control.Monad
import Control.Monad.Catch
import Control.Monad.IO.Class
import Data.ProtoLens.Labels ()
import Data.Text qualified as Text
import GHC.Generics (Generic)
import Network.HTTP2.Client qualified as HTTP2
import Network.HTTP2.Server qualified as HTTP2.Server
import Network.Socket (PortNumber)
import Network.TLS
import System.ThreadManager qualified as ThreadManager
import Test.QuickCheck.Monadic qualified as QuickCheck
import Test.Tasty.QuickCheck qualified as QuickCheck

import Network.GRPC.Client qualified as Client
import Network.GRPC.Common
import Network.GRPC.Common.Compression qualified as Compr
import Network.GRPC.Common.Exception
import Network.GRPC.Server qualified as Server
import Network.GRPC.Server.Run qualified as Server

import Paths_ (getDataFileName)

{-------------------------------------------------------------------------------
  Top-level
-------------------------------------------------------------------------------}

-- | Run client server test, and check for expected failures
testClientServer :: ClientServerTest -> IO ()
testClientServer test =
    runTestClientServer test

-- | Turn client server test into property
propClientServer :: IO ClientServerTest -> QuickCheck.Property
propClientServer mkTest =
    QuickCheck.monadicIO $ liftIO $ runTestClientServer =<< mkTest

{-------------------------------------------------------------------------------
  Configuration
-------------------------------------------------------------------------------}

data ClientServerConfig = ClientServerConfig {
      -- | Port number used by the server
      --
      -- The client will query the server for its port; this makes it possible
      -- to use @0@ for 'serverPort', so that the server picks a random
      -- available port (this is the default).
      serverPort :: Either FilePath PortNumber

      -- | Compression algorithms supported by the client
    , clientCompr :: Compr.Negotation

      -- | Initial compression algorithm used by the client (if any)
    , clientInitCompr :: Maybe Compr.Compression

      -- | Compression algorithms supported the server
    , serverCompr :: Compr.Negotation

      -- | TLS setup (if using)
    , useTLS :: Maybe TlsSetup

      -- | Override content-type used by the client
    , clientContentType :: ContentTypeOverride

      -- | Override content-type used by the server
    , serverContentType :: ContentTypeOverride

      -- | Is this exception expected on the client?
    , isExpectedClientException :: ExactException -> Bool

      -- | Is this exception expected on the server?
    , isExpectedServerException :: ExactException -> Bool
    }

data ContentTypeOverride =
    -- | Use the default content-type
    NoOverride

    -- | Override with a valid alternative content-type
    --
    -- It is the responsibility of the test to make sure that this content-type
    -- is in fact valid.
  | ValidOverride Server.ContentType

    -- | Override with an invalid (possibly missing) content-type
  | InvalidOverride (Maybe Server.ContentType)

instance Default ClientServerConfig where
  def = ClientServerConfig {
        serverPort                = Right 0
      , clientCompr               = def
      , clientInitCompr           = Nothing
      , serverCompr               = def
      , useTLS                    = Nothing
      , clientContentType         = NoOverride
      , serverContentType         = NoOverride
      , isExpectedClientException = const False
      , isExpectedServerException = const False
      }

{-------------------------------------------------------------------------------
  Configuration: TLS
-------------------------------------------------------------------------------}

-- | TLS setup
data TlsSetup = TlsOk TlsOk | TlsFail TlsFail

-- | TLS setup that we expect to work
data TlsOk =
    -- | Configure the client so that the server's cert is a known root
    --
    -- This means that client can validate the server's cert, even though it is
    -- self signed.
    TlsOkCertAsRoot

    -- | Configure the client to not validate the server's cert at all
  | TlsOkSkipValidation

-- | TLS setup that should result in an error
data TlsFail =
    -- | Don't take any special provisions in the client
    --
    -- This means that TLS validation will fail, since the server's cert is
    -- self signed.
    TlsFailValidation

    -- | The server is not configured for TLS
  | TlsFailUnsupported

{-------------------------------------------------------------------------------
  Expected exceptions

  Ideally 'isExpectedServerException' and 'isExpectedClientException' should
  have identical structure, illustrating that the exceptions are consistent
  between the server API and the client API. This ideal isn't /quite/ reached:

  * If a server handler throws an exception, the client is informed,
    but the reverse is not true (the client simply disconnects).
  * TLS exceptions are thrown to the client, but since no handler is ever run,
    we don't see these exceptions server-side.
-------------------------------------------------------------------------------}

-- | Deliberate exceptions thrown in tests (do not constitute test failures)
--
--  When a test calls for the client or the server to throw an exception, we throw
--  one of these. Their sole purpose is to be "any" kind of exception (not a
--  specific one).
data DeliberateException =
    -- | Deliberate exception thrown in the server
    DeliberateServerException ExceptionId

    -- | Deliberate exception thrown in the client
  | DeliberateClientException ExceptionId
  deriving stock (Show, Eq)
  deriving anyclass (Exception)

-- | We distinguish exceptions from each other simply by a number
type ExceptionId = Int

isDeliberateException :: ExactException -> Bool
isDeliberateException (WrapExactException e) =
    case fromException e of
      Just (_e' :: DeliberateException) -> True
      _otherwise -> False

-- | Client disconnect
--
-- TODO <https://github.com/well-typed/grapesy/issues/339>
-- When a client disconnects http2 informs us in a number of different ways;
-- which exception we get depends on which one happens to get to us first.
isClientDisconnected :: ExactException -> Bool
isClientDisconnected (WrapExactException e)
  | Just Server.ClientDisconnected{} <- fromException e
  = True

  | Just (ThreadManager.KilledByThreadManager (Just e')) <- fromException e
  , Just HTTP2.ConnectionIsClosed <- fromException e'
  = True

  | otherwise
  = False

isInvalidRequestHeaders :: ExactException -> Bool
isInvalidRequestHeaders (WrapExactException e) =
    case fromException e of
      Just Server.CallSetupInvalidRequestHeaders{} -> True
      _otherwise -> False

isGrpc415 :: ExactException -> Bool
isGrpc415 (WrapExactException e) =
    case fromException e of
      Just err' | Just msg <- grpcErrorMessage err' -> and [
           grpcError err' == GrpcUnknown
        , "415" `Text.isInfixOf` msg
        ]
      _otherwise -> False

-- | Client choose unsupported compression
--
-- We respond with 400 Bad Request, which gets turned into GrpcInternal
-- by 'classifyServerResponse'.
isGrpc400 :: ExactException -> Bool
isGrpc400 (WrapExactException e) =
    case fromException e of
      Just err' | Just msg <- grpcErrorMessage err' -> and [
           grpcError err' == GrpcInternal
        , "400" `Text.isInfixOf` msg
        ]
      _otherwise -> False

isGrpcCancelled :: ExactException -> Bool
isGrpcCancelled (WrapExactException e) =
    case fromException e of
      Just err'  -> grpcError err' == GrpcCancelled
      _otherwise -> False

isHandshakeFailed :: ExactException -> Bool
isHandshakeFailed (WrapExactException e) =
    case fromException e of
      Just HandshakeFailed{} -> True
      _otherwise -> False

isServerUnsupportedCompression :: ExactException -> Bool
isServerUnsupportedCompression (WrapExactException e) =
    case fromException e of
      Just Server.CallSetupUnsupportedCompression{} -> True
      _otherwise -> False

isClientUnsupportedCompression :: ExactException -> Bool
isClientUnsupportedCompression (WrapExactException e) =
    case fromException e of
      Just Client.CallSetupUnsupportedCompression{} -> True
      _otherwise -> False

isHandlerTerminated :: ExactException -> Bool
isHandlerTerminated (WrapExactException e) =
    case fromException e of
      Just Server.HandlerTerminated{} -> True
      _otherwise -> False

{-------------------------------------------------------------------------------
  Test failures
-------------------------------------------------------------------------------}

-- | Test failure
--
-- When a test fails, we want to report the /first/ test failure; anything else
-- might result in difficult to debug test cases, because that first test
-- failure (first exception) might have all kinds of hard-to-predict
-- consequences. This is somewhat tricky to achieve in a concurrent test
-- setting; for example, if a server handler throws an exception, this exception
-- will be raised in the client also, but we want a guarantee that we see the
-- /handler/ exception, not the client one. We therefore wrap every client test
-- and every handler in an exception wrapper which, after verifying that the
-- exception was not expected, will write the exception (i.e., the test failure)
-- to a test-wide 'FirstTestFailure'.
--
-- We then run the client in a separate thread, and wait for it to finish, /or/
-- for a test failure to be reported. Doing these two checks independently means
-- that if the client deadlocks because of some test failure somewhere else, we
-- don't wait but instead report the test failure. In the client we throw
-- 'TestFailure' if we do see a test failure; this helps in tests where we run
-- multiple clients, as it signals that there is no point waiting for the other
-- tests to terminate.
--
-- In a similar fashion we then wait for all handlers to terminate also or,
-- again, for some test failure to be reported. (In this case the exception is
-- not rethrown, because handlers should never throw at all.)
--
-- Finally, we check 'FirstTestFailure', report failure if it's set, or test
-- success otherwise.
--
-- Note: if we have multiple independent clients, running independent tests,
-- then we have multiple concurrent test failures, there /is/ no clear notion
-- of a \"first\" test failure. However, in this case which exception we report
-- as \"the\" test failure is not very important; by definition, in this case
-- the one exception cannot be the /cause/ for the other exception (if it was,
-- then one must happen /before/ the other).
data FirstTestFailure =
    FirstFailureInClient ExactException
  | FirstFailureInServer ExactException
  deriving stock (Show, Generic)
  deriving anyclass (ToExceptionDoc)

instance Exception FirstTestFailure where
#if MIN_VERSION_base(4,20,0)
  -- The backtrace to the 'FirstTestFailure' /itself/ is merely distracting
  -- (we're interested only in the backtrace of the actual test failure)
  backtraceDesired _ = False
#endif

firstFailureInClient, firstFailureInServer :: ExactException -> FirstTestFailure
firstFailureInClient = FirstFailureInClient
firstFailureInServer = FirstFailureInServer

data TestFailure = TestFailure
  deriving stock (Show)
  deriving anyclass (Exception)

-- | Mark test failure
--
-- Does nothing if an earlier test failure has already been marked.
markTestFailure :: TMVar FirstTestFailure -> FirstTestFailure  -> IO ()
markTestFailure firstTestFailure err =
    void $ atomically $ STM.tryPutTMVar firstTestFailure err

{-------------------------------------------------------------------------------
  Server handler lock
-------------------------------------------------------------------------------}

-- |  Server handler lock
--
-- Handlers are initiated by calls from clients, but may outlive the connection
-- to the client. Therefore, after we wait for the clients to terminate, we
-- should also wait for all handlers to terminate.
--
-- See 'FirstTestFailure' for discussion of handler exceptions.
newtype ServerHandlerLock = ServerHandlerLock (TVar Int)

newServerHandlerLock :: IO ServerHandlerLock
newServerHandlerLock = ServerHandlerLock <$> STM.newTVarIO 0

waitForHandlerTermination :: ServerHandlerLock -> STM ()
waitForHandlerTermination (ServerHandlerLock lock) = do
    activeHandlers <- STM.readTVar lock
    when (activeHandlers > 0) STM.retry

topLevelWithHandlerLock ::
     ClientServerConfig
  -> TMVar FirstTestFailure
  -> ServerHandlerLock
  -> Server.RequestHandler ()
  -> Server.RequestHandler ()
topLevelWithHandlerLock cfg
                        firstTestFailure
                        (ServerHandlerLock lock)
                        handler
                        unmask =
    handler'
  where
    handler' ::
         HTTP2.Server.Request
      -> (HTTP2.Server.Response -> IO ())
      -> IO ()
    handler' req respond = do
        markActive
        result <- tryExact $ handler unmask req respond
        case result of
          Right () ->
            return ()
          Left err | isExpectedServerException cfg err ->
            return ()
          Left err ->
            markTestFailure firstTestFailure (firstFailureInServer err)
        markDone

    markActive, markDone :: IO ()
    markActive = atomically $ STM.modifyTVar lock (\n -> n + 1)
    markDone   = atomically $ STM.modifyTVar lock (\n -> n - 1)

{-------------------------------------------------------------------------------
  Server
-------------------------------------------------------------------------------}

withTestServer ::
     ClientServerConfig
  -> TMVar FirstTestFailure
  -> ServerHandlerLock
  -> [Server.SomeRpcHandler IO]
  -> (Server.RunningServer -> IO a)
  -> IO a
withTestServer cfg firstTestFailure handlerLock serverHandlers k = do
    pubCert <- getDataFileName "grapesy" "grpc-demo.pem"
    privKey <- getDataFileName "grapesy" "grpc-demo.key"

    let serverConfig :: Server.ServerConfig
        serverConfig =
            case serverPort cfg of
              Left socketPath -> Server.ServerConfig {
                  serverInsecure = Just Server.InsecureUnix {
                      insecurePath = socketPath
                    }
                , serverSecure   = Nothing
                }
              Right portNumber ->
                case useTLS cfg of
                  Nothing -> Server.ServerConfig {
                      serverInsecure = Just Server.InsecureConfig {
                          insecureHost = Just "127.0.0.1"
                        , insecurePort = portNumber
                        }
                    , serverSecure   = Nothing
                    }
                  Just (TlsFail TlsFailUnsupported) -> Server.ServerConfig {
                      serverInsecure = Just Server.InsecureConfig {
                          insecureHost = Just "127.0.0.1"
                        , insecurePort = portNumber
                        }
                    , serverSecure   = Nothing
                    }
                  Just _tlsSetup -> Server.ServerConfig {
                      serverInsecure = Nothing
                    , serverSecure   = Just $ Server.SecureConfig {
                          secureHost       = "127.0.0.1"
                        , securePort       = portNumber
                        , securePubCert    = pubCert
                        , secureChainCerts = []
                        , securePrivKey    = privKey
                        , secureSslKeyLog  = SslKeyLogNone
                        }
                    }

        serverParams :: Server.ServerParams
        serverParams = def {
              Server.serverCompression =
                serverCompr cfg
            , Server.serverTopLevel =
                topLevelWithHandlerLock cfg firstTestFailure handlerLock
            , Server.serverContentType =
                case serverContentType cfg of
                  NoOverride            -> Just Server.ContentTypeDefault
                  ValidOverride   ctype -> Just ctype
                  InvalidOverride ctype -> ctype
            , Server.serverVerifyHeaders =
                -- We want to check that we can spot invalid headers
                -- (and that we don't generate any in the client)
                True
            }

    server <- Server.mkGrpcServer serverParams serverHandlers
    Server.forkServer def serverConfig server k

{-------------------------------------------------------------------------------
  Client
-------------------------------------------------------------------------------}

type TestClient =
          Client.ConnParams
          -- ^ Test-appropriate connection parameters
       -> Client.Server
          -- ^ Test server to connect to
       -> (IO () -> IO ())
          -- ^ Delimit test scope
          --
          -- Any test failures will be limited to this scope. Important when
          -- running multiple tests.
       -> IO ()

simpleTestClient :: (Client.Connection -> IO ()) -> TestClient
simpleTestClient test params testServer delimitTestScope =
    Client.withConnection params testServer $ \conn ->
      delimitTestScope $ test conn

runTestClient ::
     ClientServerConfig
  -> TMVar FirstTestFailure
  -> Either FilePath PortNumber
  -> TestClient
  -> IO ()
runTestClient cfg firstTestFailure pathOrPort clientRun = do
    pubCert <- getDataFileName "grapesy" "grpc-demo.pem"

    let clientParams :: Client.ConnParams
        clientParams = Client.ConnParams {
              connCompression     = clientCompr cfg
            , connInitCompression = clientInitCompr cfg
            , connDefaultTimeout  = Nothing
            , connVerifyHeaders   = True
            , connHTTP2Settings   = defaultHTTP2Settings
            , connKeepAlive       = Nothing

              -- Content-type
            , connContentType =
                case clientContentType cfg of
                  NoOverride            -> Just Server.ContentTypeDefault
                  ValidOverride   ctype -> Just ctype
                  InvalidOverride ctype -> ctype

              -- We need a single reconnect, to enable wait-for-ready.
              -- This avoids a race condition between the server starting first
              -- and the client starting first.
            , connReconnectPolicy =
                Client.ReconnectPolicy $ do
                  threadDelay 100_000
                  return $
                    Client.DoReconnect Client.Reconnect {
                        reconnectTo = Client.ReconnectToOriginal
                      , onReconnect = Nothing
                      , nextPolicy  = def
                      }
            , connOnConnection = def
            }

        clientServer :: Client.Server
        clientServer =
            case pathOrPort of
              Left socketPath ->
                Client.ServerUnix socketPath
              Right port ->
                case useTLS cfg of
                  Just tlsSetup ->
                    Client.ServerSecure
                      ( case tlsSetup of
                          TlsOk TlsOkCertAsRoot ->
                            correctClientSetup
                          TlsOk TlsOkSkipValidation ->
                            Client.NoServerValidation
                          TlsFail TlsFailValidation ->
                            Client.ValidateServer mempty
                          TlsFail TlsFailUnsupported ->
                            correctClientSetup
                      )
                      -- We enable key logging in the client and disable it in the
                      -- server. This avoids the client and server trying to write
                      -- to the same file.
                      SslKeyLogFromEnv
                      (clientAuthority port)

                  Nothing ->
                    Client.ServerInsecure
                      (clientAuthority port)
          where
            correctClientSetup :: Client.ServerValidation
            correctClientSetup =
                Client.ValidateServer $
                  Client.certStoreFromPath pubCert

        clientAuthority :: PortNumber -> Client.Address
        clientAuthority port =
            case useTLS cfg of
              Just _tlsSetup -> Client.Address {
                  addressHost      = "127.0.0.1"
                , addressPort      = port
                , addressAuthority = Nothing
                }

              Nothing -> Client.Address {
                  addressHost      = "127.0.0.1"
                , addressPort      = port
                , addressAuthority = Nothing
                }

        delimitTestScope :: IO () -> IO ()
        delimitTestScope test = do
            result <- tryExact test
            case result of
              Right () ->
                return ()
              Left err | isExpectedClientException cfg err ->
                return ()
              Left err -> do
                markTestFailure firstTestFailure (firstFailureInClient err)
                throwIO TestFailure

    clientRun clientParams clientServer delimitTestScope

{-------------------------------------------------------------------------------
  Main entry point: run server and client together
-------------------------------------------------------------------------------}

data ClientServerTest = ClientServerTest {
      config :: ClientServerConfig
    , client :: TestClient
    , server :: [Server.SomeRpcHandler IO]
    }

runTestClientServer :: ClientServerTest -> IO ()
runTestClientServer (ClientServerTest cfg clientRun handlers) = do
    -- Setup client and server
    firstTestFailure  <- STM.newEmptyTMVarIO
    serverHandlerLock <- newServerHandlerLock

    let server :: (Server.RunningServer -> IO a) -> IO a
        server = withTestServer cfg firstTestFailure serverHandlerLock handlers

    let client :: Either FilePath PortNumber -> IO ()
        client port = runTestClient cfg firstTestFailure port clientRun

    -- Run the test
    server $ \runningServer -> do
      port <- case serverPort cfg of
        Left unixPath -> pure $ Left unixPath
        Right _ -> Right <$> Server.getServerPort runningServer

      withAsync (client port) $ \clientThread -> do
        let failure = waitForFailure runningServer clientThread firstTestFailure

        -- Wait for client to terminate (or test failure)
        -- (the 'orElse' is only relevant if a /handler/ throws an exception)
        atomically $
            (void $ waitCatchSTM clientThread)
          `STM.orElse`
            (void failure)

        -- Wait for handlers to terminate (or test failure)
        -- (Note that the server /itself/ normally never terminates)
        atomically $
            (waitForHandlerTermination serverHandlerLock)
          `STM.orElse`
            (void failure)

        atomically $ do
            (failure >>= STM.throwSTM)
          `STM.orElse`
            return ()

-- | Wait for test failure (retries/blocks if tests have not yet failed)
--
-- /If/ a first test failure has been reported, we prefer to report it. It is
-- however possible that either the server or the client threw an exception
-- /without/ the 'FirstTestFailure' being populated; for example, this can
-- happen if the server fails to start at all, or if there is a bug in the test
-- framework itself.
waitForFailure ::
     Server.RunningServer    -- ^ Server
  -> Async ()                -- ^ Client
  -> TMVar FirstTestFailure  -- ^ First test failure
  -> STM FirstTestFailure
waitForFailure server client firstTestFailure =
      (STM.readTMVar firstTestFailure)
    `STM.orElse`
      (Server.waitServerSTM server >>= serverAux)
    `STM.orElse`
      (waitCatchExact client >>= clientAux)
  where
    serverAux ::
         ( Either ExactException ()
         , Either ExactException ()
         )
      -> STM FirstTestFailure
    serverAux (Left e, _) = return (firstFailureInServer e)
    serverAux (_, Left e) = return (firstFailureInServer e)
    serverAux _otherwise  = STM.throwSTM $ UnexpectedServerTermination

    clientAux :: Either ExactException () -> STM FirstTestFailure
    clientAux (Left e)   = return (firstFailureInClient e)
    clientAux _otherwise = STM.retry

-- | We don't expect the server to shutdown until we kill it
data UnexpectedServerTermination = UnexpectedServerTermination
  deriving stock (Show)
  deriving anyclass (Exception)
