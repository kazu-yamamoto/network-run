{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module UDPSpec (spec) where

import Control.Concurrent
import Control.Concurrent.STM
import qualified Control.Exception as E
import Control.Monad
import Data.ByteString (ByteString)
import Data.IORef
import qualified Data.List.NonEmpty as NE
import Data.Maybe (isJust)
import Network.Socket
import Network.Socket.ByteString
import System.Timeout (timeout)
import Test.Hspec

import Network.Run.UDP

import Helper

spec :: Spec
spec = do
    describe "runUDPServer" $
        it "serves a datagram" $
            limited $ do
                port <- freeUDPPort
                -- The loop is told to stop rather than killed: on Windows
                -- killThread does not reach a thread blocked in recvFrom,
                -- and withServerThread would wait for it for ever.
                stop <- newTVarIO False
                let server sock = loop
                      where
                        loop = do
                            r <- recvFromWith sock 2048 $ check =<< readTVar stop
                            case r of
                                Left () -> return ()
                                Right (bs, peer) -> sendTo sock bs peer >> loop
                withServerThread (runUDPServer (Just loopback) port server) $ do
                    udpRequest loopback port "hello" `shouldReturn` Just "hello"
                    atomically $ writeTVar stop True

    describe "runUDPServerFork" $ do
        it "serves a datagram" $
            limited $
                withUDPServerFork defaultServerSettings [loopback] echoDatagram $ \port ->
                    udpRequest loopback port "hello" `shouldReturn` Just "hello"

        it "stops every loop and rethrows when one fails" $ limited $ do
            port <- freeUDPPort
            -- Not an address of this host: binding to it fails.
            runUDPServerFork [loopback, "192.0.2.1"] port echoDatagram
                `shouldThrow` anyIOException

        it "stops when the shutdown handler is run" $ limited $ do
            told <- newEmptyMVar
            done <- newEmptyMVar
            port <- freeUDPPort
            let set =
                    defaultServerSettings
                        { settingsInstallShutdownHandler = putMVar told
                        }
            void $
                forkFinally
                    (runUDPServerForkWithSettings set [loopback] port echoDatagram)
                    (putMVar done)
            stop <- takeMVar told
            -- Served, so the loop is in its receive, and then told to stop.
            udpRequest loopback port "hello" `shouldReturn` Just "hello"
            stop
            r <- timeout 2000000 $ takeMVar done
            case r of
                Just (Right ()) -> return ()
                Just (Left e) ->
                    expectationFailure $ "the server threw: " ++ show e
                Nothing -> expectationFailure "the server did not stop"

        it "kills its handlers once the grace has passed" $ limited $ do
            told <- newEmptyMVar
            done <- newEmptyMVar
            serving <- newEmptyMVar
            killed <- newEmptyMVar
            port <- freeUDPPort
            let set =
                    defaultServerSettings
                        { settingsInstallShutdownHandler = putMVar told
                        , settingsGracefulShutdownTimeout = Just 1
                        }
            void $
                forkFinally
                    (runUDPServerForkWithSettings set [loopback] port $ \s _ -> blocking serving killed s)
                    (putMVar done)
            stop <- takeMVar told
            void $ forkIO $ void $ udpRequest loopback port "hello"
            takeMVar serving
            stop
            (r, ms) <- elapsed $ timeout 3000000 $ takeMVar done
            fmap (either (Left . show) Right) r `shouldBe` Just (Right ())
            ms `shouldSatisfy` (>= 900)
            isJust <$> timeout 1000000 (takeMVar killed) `shouldReturn` True

        it "kills its handlers and stops its loops when killed" $ limited $ do
            ok <- hasIPv6
            if not ok
                then pendingWith "no IPv6 on this machine"
                else do
                    serving <- newEmptyMVar
                    killed <- newEmptyMVar
                    port <- freeUDPPort
                    tid <-
                        forkIO $
                            runUDPServerFork [loopback, "::1"] port $
                                \s _ -> blocking serving killed s
                    void $ forkIO $ void $ udpRequest loopback port "hello"
                    takeMVar serving
                    killThread tid
                    isJust <$> timeout 1000000 (takeMVar killed) `shouldReturn` True
                    -- The loop for the other host has let go of its port.
                    threadDelay 100000
                    addr <- resolve Datagram (Just "::1") port [AI_PASSIVE] NE.head
                    E.bracket (openServerSocket addr) close $ \_ -> return ()

        it "returns at once when no host is given" $ limited $ do
            r <- timeout 1000000 $ runUDPServerFork [] "0" $ \_ _ -> return ()
            r `shouldBe` Just ()

        it "keeps serving after a handler throws" $ limited $ do
            (set, getReports) <- collecting
            ref <- newIORef (0 :: Int)
            let server sock bs = do
                    n <- atomicModifyIORef' ref $ \n -> (n + 1, n)
                    if n == 0
                        then ioError $ userError "boom"
                        else sendAll sock bs
            withUDPServerFork set [loopback] server $ \port -> do
                udpRequest loopback port "hello" `shouldReturn` Just "hello"
                reports <- waitFor 1 getReports
                case reports of
                    [] -> expectationFailure "the failure was not reported"
                    (mpeer, _) : _ -> mpeer `shouldSatisfy` isJust

        it "serves every given host" $ limited $ do
            ok <- hasIPv6
            if not ok
                then pendingWith "no IPv6 on this machine"
                else withUDPServerFork
                    defaultServerSettings
                    [loopback, "::1"]
                    echoDatagram
                    $ \port -> do
                        udpRequest loopback port "v4" `shouldReturn` Just "v4"
                        udpRequest "::1" port "v6" `shouldReturn` Just "v6"

        it "does not leak sockets" $
            limited $
                withUDPServerFork defaultServerSettings [loopback] echoDatagram $ \port -> do
                    -- Warming up first, so that one-off descriptors of the
                    -- runtime are not counted.
                    replicateM_ 5 $ udpRequest loopback port "warm"
                    threadDelay 200000
                    mbefore <- openFds
                    replicateM_ 40 $ udpRequest loopback port "hello"
                    threadDelay 300000
                    mafter <- openFds
                    case (mbefore, mafter) of
                        (Just n0, Just n1) ->
                            n1 - n0 `shouldSatisfy` (< 10)
                        _ -> pendingWith "file descriptors are not observable here"

    describe "runUDPClient" $
        it "closes the socket when the action throws" $
            limited $ do
                port <- freeUDPPort
                ref <- newIORef Nothing
                let action = runUDPClient loopback port $ \sock _ -> do
                        writeIORef ref $ Just sock
                        E.throwIO $ userError "boom"
                (action :: IO ()) `shouldThrow` anyIOException
                msock <- readIORef ref
                case msock of
                    Nothing -> expectationFailure "the socket was never opened"
                    Just sock -> do
                        r <- E.try $ getSocketOption sock ReuseAddr
                        case r :: Either E.IOException Int of
                            Left _ -> return ()
                            Right _ -> expectationFailure "the client socket is still open"

----------------------------------------------------------------

echoDatagram :: Socket -> ByteString -> IO ()
echoDatagram sock bs = sendAll sock bs

-- | A UDP port which is free at the time of the call.  Unlike a TCP
-- server, a UDP server here binds the port itself, so it cannot be
-- discovered afterwards.
freeUDPPort :: IO ServiceName
freeUDPPort = do
    addr <- resolve Datagram (Just loopback) "0" [AI_PASSIVE] NE.head
    E.bracket (openServerSocket addr) close $ \sock ->
        show . portOf <$> getSocketName sock

withUDPServerFork
    :: ServerSettings
    -> [HostName]
    -> (Socket -> ByteString -> IO ())
    -> (ServiceName -> IO a)
    -> IO a
withUDPServerFork set hosts server body = do
    port <- freeUDPPort
    withServerThread (runUDPServerForkWithSettings set hosts port server) $ do
        threadDelay 200000
        body port

-- | Sending a datagram until a reply comes back.  UDP may drop it, and
-- the server may not have bound its port yet.
udpRequest :: HostName -> ServiceName -> ByteString -> IO (Maybe ByteString)
udpRequest host port bs = runUDPClient host port $ \sock server -> go (20 :: Int) sock server
  where
    go 0 _ _ = return Nothing
    go n sock server = do
        void $ sendTo sock bs server
        -- Not System.Timeout: on Windows an asynchronous exception does
        -- not reach a thread blocked in recvFrom, so the retry below
        -- would never come.
        late <- registerDelay 200000
        mr <- recvFromWith sock 2048 $ check =<< readTVar late
        case mr of
            Right (r, _) -> return $ Just r
            Left () -> go (n - 1) sock server
