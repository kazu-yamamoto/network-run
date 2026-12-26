{-# LANGUAGE CPP #-}
{-# LANGUAGE RecordWildCards #-}

module Network.Run.Core (
    resolve,
    openSocket,
    openClientSocket,
    openClientSocketWithOptions,
    openClientSocketWithOpts,
    openClientSocketWith,
    openServerSocket,
    openServerSocketWithOptions,
    openServerSocketWithOpts,
    openTCPServerSocket,
    openTCPServerSocketWithOptions,
    openTCPServerSocketWithOpts,
    labelMe,
    safeAccept,
    safeAcceptWith,
    safeAcceptStopping,
    Listener (..),
    makeListener,
    ServerSettings (..),
    defaultServerSettings,
    gcloseWith,
    Connections,
    newConnections,
    waitConnections,
    stopConnectionsAfter,
    forkLoop,
    secondsToMicro,
    forkWith,
    forkConnection,
    forkDatagram,
    report,
) where

import Control.Arrow hiding (loop)
import Control.Concurrent
import Control.Concurrent.STM
import qualified Control.Exception as E
import Control.Monad (forM_, void, when)
import Data.List.NonEmpty (NonEmpty)
import Foreign.C.Types (CInt)
import GHC.Conc.Sync
import Network.Socket
import System.IO.Error (isFullError)
import qualified System.ThreadManager as T

resolve
    :: SocketType
    -> Maybe HostName
    -> ServiceName
    -> [AddrInfoFlag]
    -> (NonEmpty AddrInfo -> AddrInfo)
    -> IO AddrInfo
resolve socketType mhost port flags select =
    select <$> getAddrInfo (Just hints) mhost (Just port)
  where
    hints =
        defaultHints
            { addrSocketType = socketType
            , addrFlags = flags
            }

-- | This is the same as
--
-- @
-- 'openClientSocketWithOptions' []
-- @
openClientSocket :: AddrInfo -> IO Socket
openClientSocket = openClientSocketWithOptions []

-- | Open a client socket with the given options
--
-- The options are set before 'connect'. This is equivalent to
--
-- @
-- 'openClientSocketWithOpts' . 'map' ('second' ('SockOptValue' . 'fromIntegral' \@Int \@CInt))
-- @
openClientSocketWithOptions :: [(SocketOption, Int)] -> AddrInfo -> IO Socket
openClientSocketWithOptions = openClientSocketWithOpts . map (second sockOptInt)

-- | Open a client socket with the given options
--
-- This must be used rather than 'openClientSocketWithOptions' for options such
-- as 'Network.Socket.Linger' which require a composite value
-- ('Network.Socket.StructLinger').
--
-- The options are set before 'connect'.
openClientSocketWithOpts
    :: [(SocketOption, SockOptValue)] -> AddrInfo -> IO Socket
openClientSocketWithOpts opts addr = E.bracketOnError (openSocket addr) unsafeClose $ \sock -> do
    mapM_ (uncurry $ setSockOptValue sock) opts
    connect sock $ addrAddress addr
    return sock

-- | 'openClientSocketWithOpts' which gives up connecting once the 'STM'
-- action succeeds, returning what it gave as 'Left'.  A connection
-- already made by then is not given up on.
--
-- @since 0.9.0
openClientSocketWith
    :: [(SocketOption, SockOptValue)] -> AddrInfo -> STM g -> IO (Either g Socket)
openClientSocketWith opts addr giveUp = E.bracketOnError (openSocket addr) unsafeClose $ \sock -> do
    mapM_ (uncurry $ setSockOptValue sock) opts
    r <- connectWith sock (addrAddress addr) giveUp
    case r of
        Left g -> unsafeClose sock >> return (Left g)
        Right () -> return $ Right sock

-- | Open socket for server use
--
-- This is the same as:
--
-- @
-- 'openServerSocketWithOptions' []
-- @
openServerSocket :: AddrInfo -> IO Socket
openServerSocket = openServerSocketWithOptions []

-- | Open socket for server use, and set the provided options before binding.
--
-- This is equivalent to
--
-- @
-- 'openServerSocketWithOpts' . 'map' ('second' ('SockOptValue' . 'fromIntegral' \@Int \@CInt))
-- @
openServerSocketWithOptions :: [(SocketOption, Int)] -> AddrInfo -> IO Socket
openServerSocketWithOptions = openServerSocketWithOpts . map (second sockOptInt)

-- | Open socket for server use, and set the provided options before binding.
--
-- In addition to the given options, the socket is configured to
--
-- * allow reuse of local addresses (SO_REUSEADDR)
-- * accept IPv6 only, rejecting IPv4-mapped addresses, if the address
--   family is 'AF_INET6' (IPV6_V6ONLY)
-- * automatically be closed during a successful @execve@ (FD_CLOEXEC)
-- * bind to the address specified
--
-- Because IPV6_V6ONLY is in effect, a socket bound to @::@ does not
-- accept IPv4 connections. To serve both families, open one socket per
-- address and run a server on each of them with
-- 'Network.Run.TCP.runTCPServerWithSocket'.
--
-- The given options are set after the ones above, so @(IPv6Only, 0)@
-- can be passed to ask for a dual stack socket. Note that OpenBSD
-- always makes IPv6 sockets IPv6 only; the option is not set there and
-- cannot be cleared.
openServerSocketWithOpts
    :: [(SocketOption, SockOptValue)] -> AddrInfo -> IO Socket
openServerSocketWithOpts opts addr = E.bracketOnError (openSocket addr) unsafeClose $ \sock -> do
    setSocketOption sock ReuseAddr 1
#if !defined(openbsd_HOST_OS)
    when (addrFamily addr == AF_INET6) $ setSocketOption sock IPv6Only 1
#endif
    mapM_ (uncurry $ setSockOptValue sock) opts
    withFdSocket sock setCloseOnExecIfNeeded
    bind sock $ addrAddress addr
    return sock

-- | Open TCP socket for server use.
--
-- This is the same as:
--
-- @
-- 'openTCPServerSocketWithOptions' []
-- @
openTCPServerSocket :: AddrInfo -> IO Socket
openTCPServerSocket = openTCPServerSocketWithOptions []

-- | Open socket for server use, and set the provided options before binding.
--
-- This is 'openServerSocketWithOpts' followed by 'listen' with a queue
-- length of 1024. See 'openServerSocketWithOpts' for the options which
-- are set in addition to the given ones.
--
-- This is equivalent to
--
-- @
-- 'openTCPServerSocketWithOpts' . 'map' ('second' ('SockOptValue' . 'fromIntegral' \@Int \@CInt))
-- @
openTCPServerSocketWithOptions :: [(SocketOption, Int)] -> AddrInfo -> IO Socket
openTCPServerSocketWithOptions = openTCPServerSocketWithOpts . map (second sockOptInt)

-- | Open socket for server use, and set the provided options before
-- binding.
--
-- This is 'openServerSocketWithOpts' followed by 'listen' with a queue
-- length of 1024.  See 'openServerSocketWithOpts' for the options which
-- are set in addition to the given ones.
openTCPServerSocketWithOpts
    :: [(SocketOption, SockOptValue)] -> AddrInfo -> IO Socket
openTCPServerSocketWithOpts opts addr = do
    sock <- openServerSocketWithOpts opts addr
    listen sock 1024
    return sock

-- | An 'Int' option as a 'SockOptValue'.
--
-- The value must be converted to 'CInt' first.  A socket option is an
-- @int@ in C, and 'SockOptValue' passes @sizeof@ of the value it is
-- given, so an 'Int' asks the kernel to read eight bytes.  Linux
-- ignores the extra ones, but BSD rejects the call with @EINVAL@.
sockOptInt :: Int -> SockOptValue
sockOptInt = SockOptValue . (fromIntegral :: Int -> CInt)

labelMe :: String -> IO ()
labelMe name = do
    tid <- myThreadId
    labelThread tid name

----------------------------------------------------------------

-- | Settings for servers.
--
-- Durations here are in seconds, except for 'settingsAcceptRetryDelay',
-- which is too short for whole seconds.
--
-- Fields which do not apply to a given server (for instance
-- 'settingsClose' for a UDP server) are ignored.
data ServerSettings = ServerSettings
    { settingsOnException :: Maybe SockAddr -> E.SomeException -> IO ()
    -- ^ Called when an exception is caught by the library instead of
    -- being propagated.  The 'SockAddr' is 'Just' the peer when the
    -- exception can be attributed to one.  Exceptions thrown by this
    -- action itself are discarded, so it must not be relied on for
    -- anything but reporting.  The default does nothing.
    , settingsClose :: Socket -> IO ()
    -- ^ Closing the socket of a connection whose handler has returned
    -- without closing it.  The default, 'unsafeClose', closes it at once
    -- without telling the IO manager: a handler which leaves a thread
    -- waiting on the socket needs 'close' or 'gracefulClose' instead.
    --
    -- A server which closes first while its peer may still be sending,
    -- an HTTP\/2 one for instance, should close gracefully, say with
    -- @\\s -> 'unsafeGracefulClose' s 5000@: what arrives after a plain
    -- close is answered with a reset, which makes the peer discard what
    -- it has not read yet, such as a GOAWAY.  A closer can also give up
    -- on an event of its own, through @gracefulCloseWith@ of network 4.0.
    --
    -- A handler which knows better, for instance after a TLS handshake
    -- has chosen the protocol, closes the socket itself, and this is not
    -- called.  The socket is closed with 'close' afterwards in any case.
    -- UDP servers do not use this.  A closer, or a handler, which is to
    -- give up once the server is told to stop can learn of it by wrapping
    -- 'settingsInstallShutdownHandler' to set a 'TVar' of its own.
    --
    -- @since 0.9.0
    , settingsAcceptRetryDelay :: Int
    -- ^ Microseconds to wait before retrying 'accept' after running
    -- out of file descriptors.  The default is 100000.  Unlike the other
    -- durations here, this is not in seconds.
    , settingsInstallShutdownHandler :: IO () -> IO ()
    -- ^ An action to install a handler (a Unix signal handler, say) which
    -- stops the server.  The first argument is the action which does that:
    -- it stops the loop accepting, and the listening socket is closed
    -- afterwards by whoever opened it.  It is not an action which closes
    -- that socket, and should not be used as one.  The default does
    -- nothing, and the server is then stopped the other way, by an
    -- asynchronous exception to the thread running it.
    --
    -- __The server returns once the connections it is serving are
    -- done.__  Stopping ends the accepting, not the handlers: they have
    -- to end on their own, or are killed once
    -- 'settingsGracefulShutdownTimeout' has passed, and then waited for
    -- as long again to unwind.  A server stopped by an asynchronous
    -- exception kills them and does not wait; one stopped by a
    -- synchronous exception kills them and waits for them to unwind.
    --
    -- This is installed once per server, and a TCP and a UDP server
    -- share nothing but these settings, so running both with one
    -- 'ServerSettings' installs it twice.
    , settingsGracefulShutdownTimeout :: Maybe Int
    -- ^ Seconds a server told to stop waits for its connections before
    -- killing the ones still there.  'Nothing', the default, waits
    -- until they are done.
    --
    -- A server stopped by an asynchronous exception kills its
    -- connections at once, whatever this is.
    --
    -- @since 0.9.0
    }

-- | Default settings.  'settingsOnException' does nothing, so the
-- behaviour is the same as before this type was introduced.
defaultServerSettings :: ServerSettings
defaultServerSettings =
    ServerSettings
        { settingsOnException = \_ _ -> return ()
        , settingsClose = unsafeClose
        , settingsAcceptRetryDelay = 100000
        , settingsInstallShutdownHandler = const $ return ()
        , settingsGracefulShutdownTimeout = Nothing
        }

-- | Calling 'settingsOnException', never letting it throw.  A hook
-- must not be able to break a finalizer.
report :: ServerSettings -> Maybe SockAddr -> E.SomeException -> IO ()
report ServerSettings{..} mpeer se =
    settingsOnException mpeer se `E.catch` ignore
  where
    ignore :: E.SomeException -> IO ()
    ignore e
        | Just (E.SomeAsyncException _) <- E.fromException e = E.throwIO e
        | otherwise = return ()

-- | Closing a connected socket with 'settingsClose', unless the handler
--   has closed it, and then with 'close' whatever the closer did.
gcloseWith :: ServerSettings -> Socket -> IO ()
gcloseWith ServerSettings{..} sock = do
    fd <- withFdSocket sock return
    -- A closed socket holds -1, which is INVALID_SOCKET on Windows.
    when (fd /= -1) (settingsClose sock) `E.finally` close sock

----------------------------------------------------------------

-- | What an accept loop accepts through.
data Listener = Listener
    { acceptOrStop :: IO (Maybe (Socket, SockAddr))
    -- ^ Accepts a connection.  'Nothing' instead once the server has
    -- been told to stop.
    }

-- | The listener for a socket an accept loop is about to run on.
--
-- The loop is stopped by being told, through
-- 'settingsInstallShutdownHandler', not by having the socket closed
-- under it.  A close ends a thread blocked on a descriptor only because
-- the event manager tells the waiter so, and that is being removed;
-- after it is, a waiter left behind on a number which has been handed to
-- someone else since would accept on that someone else's socket.
--
-- 'acceptWith' gives up on the accept itself, so nothing has to be
-- closed and nothing has to be interrupted, on any platform.
makeListener :: ServerSettings -> Socket -> IO Listener
makeListener set@ServerSettings{..} sock = do
    stopping <- newTVarIO False
    settingsInstallShutdownHandler $ atomically $ writeTVar stopping True
    return Listener{acceptOrStop = accepting stopping}
  where
    -- Closing the listening socket is how a server was stopped before
    -- there was anything to tell, and callers which do it are still out
    -- there.  It means what the shutdown action means: stop accepting.
    closedAsStopped = E.handle $ \e ->
        if isClosedSocketError e then return Nothing else E.throwIO e
    accepting stopping =
        closedAsStopped $
            either (const Nothing) Just
                <$> safeAcceptStopping set (acceptWith sock $ told stopping) (told stopping)
    told stopping = check =<< readTVar stopping

----------------------------------------------------------------

-- | Accepting a connection, retrying on transient errors.
--
-- 'accept' fails routinely for reasons which do not mean that the
-- listening socket is broken: the peer may reset the connection before
-- it is accepted (@ECONNABORTED@), or the process or the system may
-- have run out of file descriptors (@EMFILE@\/@ENFILE@).  Letting
-- these escape would terminate the accept loop, so they are retried
-- here.  Errors which do suggest a broken listening socket (@EBADF@,
-- @EINVAL@, ...) are re-thrown, which is also how a closed socket
-- stops the loop.
--
-- Running out of file descriptors is passed to 'settingsOnException'
-- since a server which keeps hitting it is effectively out of service.
-- @ECONNABORTED@ and @EINTR@ are not, being routine.
--
-- This function is interruptible: a blocked or sleeping retry still
-- receives asynchronous exceptions, so the server remains killable.
safeAccept :: ServerSettings -> Socket -> IO (Socket, SockAddr)
safeAccept set sock = safeAcceptWith set $ accept sock

-- | 'safeAccept' with the accepting action passed explicitly.  The
-- error paths described above cannot be provoked on a real listening
-- socket, so the test suite reaches them through this.
safeAcceptWith :: ServerSettings -> IO a -> IO a
safeAcceptWith set accept' = safeAcceptStopping set accept' retry

-- | 'safeAcceptWith' whose wait before a retry also ends once the 'STM'
--   action succeeds, so that a server told to stop is not held by it.
safeAcceptStopping :: ServerSettings -> IO a -> STM () -> IO a
safeAcceptStopping set@ServerSettings{..} accept' stop = loop
  where
    loop = do
        ex <- E.try accept'
        case ex of
            Right r -> return r
            Left e
                -- No descriptor is available at the moment.  Retrying
                -- at once would spin, since the listening socket stays
                -- readable.
                | isFullError e -> do
                    report set Nothing $ E.toException e
                    pause
                    loop
                -- One connection's failure, which costs nothing to retry.
                | isTransientAcceptError e -> loop
                | otherwise -> E.throwIO e
    -- registerDelay needs -threaded.
    pause
        | rtsSupportsBoundThreads = do
            late <- registerDelay settingsAcceptRetryDelay
            atomically $ (readTVar late >>= check) `orElse` stop
        | otherwise = threadDelay settingsAcceptRetryDelay

----------------------------------------------------------------

-- | The threads a server has forked and which have not finished.
newtype Connections = Connections T.ThreadManager

newConnections :: IO Connections
newConnections = Connections <$> T.newThreadManager

-- | Waiting until every thread forked has finished.
waitConnections :: Connections -> IO ()
waitConnections (Connections mgr) = T.waitUntilAllGone mgr

-- | Running a server, then waiting for its connections as the settings
-- say.  Whatever is left after that, or after an exception, is killed:
-- a connection runs the caller's handler, which only it can stop.  The
-- killed ones are given the same timeout again to unwind and close,
-- also after a synchronous exception, such as a broken listening socket.
stopConnectionsAfter :: ServerSettings -> Connections -> IO a -> IO a
stopConnectionsAfter set (Connections mgr) action =
    T.stopAfterWithResult mgr (action <* waiting) $ \r -> do
        case r of
            Left e | isAsync e -> return ()
            Right _ -> unwinding
            -- Killed at once, so nothing was waited for yet.
            Left _ -> waiting
        either E.throwIO return r
  where
    waiting = case settingsGracefulShutdownTimeout set of
        Nothing -> T.waitUntilAllGone mgr
        Just sec -> void $ T.waitUntilAllGoneFor mgr $ secondsToMicro sec
    unwinding = forM_ (settingsGracefulShutdownTimeout set) $ \sec ->
        void $ T.waitUntilAllGoneFor mgr $ secondsToMicro sec
    isAsync e = case E.fromException e of
        Just (E.SomeAsyncException _) -> True
        Nothing -> False

-- | Seconds in microseconds, clamped so that it does not overflow.
secondsToMicro :: Int -> Int
secondsToMicro sec = min (maxBound `div` 1000000) sec * 1000000

-- | Forking a thread of the server itself, such as a loop for another
-- host, whose end is waited for with 'T.waitManagedSTM'.  It is killed
-- with the connections, so it cannot outlive the server.
forkLoop :: Connections -> String -> IO a -> IO (T.Managed a)
forkLoop (Connections mgr) = T.forkManagedResult mgr

-- | Forking a thread for an accepted socket.  An exception which
-- escapes the action is reported, and the socket is closed by the
-- given closer in either case.  The thread is counted from before it
-- is forked until after the socket is closed.
forkWith
    :: ServerSettings
    -> Connections
    -> (Socket -> IO ())
    -> Socket
    -> SockAddr
    -> IO a
    -> IO ()
forkWith set (Connections mgr) closer sock peer action =
    -- The closer runs even for a thread forked as the server stops,
    -- whose action does not run.
    T.forkManagedUnmaskFinally mgr "connection" body closing
  where
    body restore = E.try (restore action) >>= reporting

    reporting (Right _) = return ()
    reporting (Left se)
        | Just T.KilledByThreadManager{} <- E.fromException se = return ()
        | otherwise = report set (Just peer) se

    closing = closer sock `E.catch` onCloseError

    onCloseError :: E.IOException -> IO ()
    onCloseError e = report set (Just peer) $ E.toException e

-- | 'forkWith' closing the socket gracefully.  For TCP.
forkConnection
    :: ServerSettings -> Connections -> Socket -> SockAddr -> IO a -> IO ()
forkConnection set conns = forkWith set conns (gcloseWith set)

-- | 'forkWith' closing the socket immediately.  For UDP.
forkDatagram
    :: ServerSettings -> Connections -> Socket -> SockAddr -> IO a -> IO ()
forkDatagram set conns = forkWith set conns close
