-- | Simple functions to run UDP clients and servers.
module Network.Run.UDP (
    runUDPClient,
    runUDPServer,
    runUDPServerFork,
    runUDPServerForkWithSettings,
    ServerSettings (..),
    defaultServerSettings,
    openServerSocket,
    openServerSocketWithOptions,
    openServerSocketWithOpts,
    resolve,
) where

import Control.Concurrent (forkFinally, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM
import qualified Control.Exception as E
import Control.Monad (forM)
import Data.ByteString (ByteString)
import qualified Data.List.NonEmpty as NE
import Network.Socket
import Network.Socket.ByteString

import Network.Run.Core

-- | Running a UDP client with a socket.
--   The client action takes a socket and
--   server's socket address.
--   They should be used with 'sendTo'.
runUDPClient :: HostName -> ServiceName -> (Socket -> SockAddr -> IO a) -> IO a
runUDPClient host port client = do
    addr <- resolve Datagram (Just host) port [AI_ADDRCONFIG] NE.head
    let sockAddr = addrAddress addr
    E.bracket (openSocket addr) close $ \sock -> client sock sockAddr

-- | Running a UDP server with an open socket in a single Haskell thread.
runUDPServer :: Maybe HostName -> ServiceName -> (Socket -> IO a) -> IO a
runUDPServer mhost port server = do
    addr <- resolve Datagram mhost port [AI_PASSIVE] NE.head
    E.bracket (openServerSocket addr) close server

-- | Running a UDP server with a connected socket in each Haskell thread.
--   The first request is given to the server.
--   Suppose that the server is serving on __addrS:portS__ and
--   a client connects to the service from __addrC:portC__.
--   A connected socket is created by binding to __*:portS__ and
--   connecting to __addrC:portC__,
--   resulting in __(UDP,addrS:portS,addrC:portC)__ where
--   __addrS__ is given magically.
--   This approach is fragile due to NAT rebidings.
runUDPServerFork
    :: [HostName] -> ServiceName -> (Socket -> ByteString -> IO ()) -> IO ()
runUDPServerFork = runUDPServerForkWithSettings defaultServerSettings

-- | 'runUDPServerFork' with the given settings.  Once stopped, it
--   returns when the loops of all the hosts and the threads they forked
--   are done, or once 'settingsGracefulShutdownTimeout' has passed.
--   A loop which fails, failing to bind say, stops the others, and its
--   exception is rethrown.
runUDPServerForkWithSettings
    :: ServerSettings
    -> [HostName]
    -> ServiceName
    -> (Socket -> ByteString -> IO ())
    -> IO ()
runUDPServerForkWithSettings _ [] _ _ = return ()
runUDPServerForkWithSettings set (h : hs) port server = do
    -- One variable for all of the hosts: the shutdown action stops the
    -- server, which is all of these loops.
    stopping <- newTVarIO False
    settingsInstallShutdownHandler set $ atomically $ writeTVar stopping True
    conns <- newConnections
    -- On an exception the loops are told to stop, as by the shutdown
    -- action, before the threads they forked are killed.
    stopConnectionsAfter set conns $ do
        dones <- forM hs $ \host -> do
            done <- newEmptyMVar
            _ <-
                forkFinally
                    (run stopping conns host `E.onException` stop stopping)
                    (putMVar done)
            return done
        -- A loop which fails stops the others, and its exception is
        -- rethrown here once they all have ended and closed their sockets.
        r <- E.try $ run stopping conns h `E.onException` stop stopping
        rs <- mapM takeMVar dones
        either E.throwIO return $ sequence_ (r : rs)
  where
    stop stopping = atomically $ writeTVar stopping True

    run stopping conns host = do
        labelMe $ "UDP server for " ++ host
        runUDPServer (Just host) port $ \lsock -> loop stopping conns lsock

    -- The receive and the stop variable are waited for at once, so
    -- nothing has to be closed under this thread and nothing has to be
    -- thrown into it.
    loop stopping conns lsock = do
        r <- recvFromWith lsock 2048 $ check =<< readTVar stopping
        case r of
            Left () -> return ()
            Right (bs0, peeraddr) -> do
                -- Everything below is per-datagram work.  A failure here
                -- must not take the entire server down.
                dispatch conns peeraddr bs0 `E.catch` onDispatchError peeraddr
                loop stopping conns lsock

    onDispatchError peeraddr e =
        report set (Just peeraddr) $ E.toException (e :: E.IOException)

    dispatch conns peeraddr bs0 = case familyOf peeraddr of
        -- Neither IPv4 nor IPv6.  Just drop the datagram.
        Nothing -> return ()
        Just family -> do
            let hints =
                    defaultHints
                        { addrSocketType = Datagram
                        , addrFamily = family
                        , addrFlags = [AI_PASSIVE]
                        }
            addr <- NE.head <$> getAddrInfo (Just hints) Nothing (Just port)
            -- If 'connect' throws, the socket is closed here.  On
            -- success it is owned by the new thread and is closed by
            -- its finalizer.
            E.bracketOnError (openServerSocket addr) unsafeClose $ \s -> do
                connect s peeraddr
                forkDatagram set conns s peeraddr $
                    labelMe "UDP server" >> server s bs0

    familyOf SockAddrInet{} = Just AF_INET
    familyOf SockAddrInet6{} = Just AF_INET6
    familyOf _ = Nothing
