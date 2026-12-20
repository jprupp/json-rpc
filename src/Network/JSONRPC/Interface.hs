{-# LANGUAGE FlexibleContexts      #-}
{-# LANGUAGE LambdaCase            #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings     #-}
-- | Interface for JSON-RPC.
module Network.JSONRPC.Interface
( -- * Establish JSON-RPC context
  withSession

  -- * Logging
, Level(..)
, Logger

  -- * Conduits for encoding\/decoding
, decodeConduit
, encodeConduit

  -- * Communicate with remote party
, receiveRequest
, receiveBatchRequest
, sendResponse
, sendBatchResponse
, sendRequest
, sendBatchRequest

  -- * Transports
  -- ** Client
, jsonrpcTCPClient
  -- ** Server
, jsonrpcTCPServer

  -- * Internal data and functions
, SentRequests
, Session(..)
, initSession
, processIncoming
, sendMessage
) where

import           Control.Monad
import           Data.Aeson
import           Data.Aeson.Parser
import           Data.Aeson.Types           (parseMaybe)
import           Data.Attoparsec.ByteString
import           Data.ByteString            (ByteString)
import qualified Data.ByteString.Char8      as B8
import qualified Data.ByteString.Lazy.Char8 as L8
import           Data.Conduit
import qualified Data.Conduit.List          as CL
import           Data.Conduit.Network
import           Data.Conduit.TMChan
import           Data.Either
import qualified Data.Foldable              as F
import           Data.HashMap.Strict        (HashMap)
import qualified Data.HashMap.Strict        as M
import           Data.Maybe
import           Data.Text                  (Text)
import qualified Data.Vector                as V
import           Network.JSONRPC.Data
import           UnliftIO

-- | Severity of a log message.
data Level = LevelDebug | LevelInfo | LevelWarn | LevelError
    deriving (Eq, Ord, Show)

-- | Logging function that the caller provides.
type Logger = Level -> Text -> IO ()

type SentRequests = HashMap Id (TMVar (Maybe Response))

data Session = Session { inCh     :: TBMChan (Either Response Value)
                       , outCh    :: TBMChan Message
                       , reqCh    :: Maybe (TBMChan BatchRequest)
                       , lastId   :: TVar Id
                       , sentReqs :: TVar SentRequests
                       , rpcVer   :: Ver
                       , dead     :: TVar Bool
                       , logger   :: Logger
                       }

initSession :: Ver -> Bool -> Logger -> STM Session
initSession v ignore lg =
    Session <$> newTBMChan 128
            <*> newTBMChan 128
            <*> (if ignore then return Nothing else Just <$> newTBMChan 128)
            <*> newTVar (IdInt 0)
            <*> newTVar M.empty
            <*> return v
            <*> newTVar False
            <*> return lg

-- Log a message, tagged with the library name.
logWith :: MonadIO m => Logger -> Level -> Text -> m ()
logWith lg lvl msg = liftIO . lg lvl $ "json-rpc: " <> msg

-- Conduit to encode JSON to ByteString.
encodeConduit :: (ToJSON j, Monad m) => ConduitT j ByteString m ()
encodeConduit = CL.mapM $ \m -> return . L8.toStrict $ encode m

-- | Conduit to decode incoming messages.  Left Response indicates
-- a response to send back to sender if parsing JSON fails.
decodeConduit :: MonadIO m
              => Logger -> Ver -> ConduitT ByteString (Either Response Value) m ()
decodeConduit lg ver = loop Nothing where
    -- The state is the continuation of the parser, if a message is partial.
    loop st = await >>= maybe (flush st) (process False st)
    flush st = maybe (return ()) (handl True st . ($ B8.empty)) st
    process b st ck = handl b Nothing $ maybe (parse json ck) ($ ck) st

    handl True _ (Fail "" _ _) =
        logWith lg LevelDebug "ignoring null string at end of incoming data"
    handl b st (Fail i _ _) = do
        logWith lg LevelError "error parsing incoming message"
        yield . Left $ OrphanError ver (errorParse i)
        unless b $ loop st
    handl _ _ (Partial k) = loop (Just k)
    handl b st (Done rest v) = do
        yield $ Right v
        if B8.null rest
           then unless b $ loop st
           else process b st rest

-- | Process incoming messages. Do not use this directly unless you know
-- what you are doing. This is an internal function.
processIncoming :: (Functor m, MonadIO m) => Session -> m ()
processIncoming sess =
    join . liftIO . atomically $
    readTBMChan (inCh sess) >>= \case
        Nothing -> flush sess
        Just vE ->
            case vE of
                Right v@Object {} -> do
                    single sess v
                    return $ do
                        logWith (logger sess) LevelDebug "received message"
                        processIncoming sess
                Right v@(Array a) -> do
                    if V.null a
                        then do
                            let e = OrphanError (rpcVer sess) (errorInvalid v)
                            writeTBMChan (outCh sess) $ MsgResponse e
                        else batch sess (V.toList a)
                    return $ do
                        logWith (logger sess) LevelDebug "received batch"
                        processIncoming sess
                Right v -> do
                    let e = OrphanError (rpcVer sess) (errorInvalid v)
                    writeTBMChan (outCh sess) $ MsgResponse e
                    return $ do
                        logWith (logger sess) LevelWarn "got invalid message"
                        processIncoming sess
                Left e -> do
                    writeTBMChan (outCh sess) $ MsgResponse e
                    return $ do
                        logWith (logger sess) LevelWarn "error parsing JSON"
                        processIncoming sess
  where
    flush qs = do
        m <- readTVar $ sentReqs qs
        F.forM_ (reqCh qs) closeTBMChan
        closeTBMChan $ outCh qs
        writeTVar (dead qs) True
        mapM_ ((`putTMVar` Nothing) . snd) $ M.toList m
        return $ do
            logWith (logger qs) LevelDebug "session is now dead"
            unless (M.null m) $ logWith (logger qs) LevelError "requests remained unfulfilled"
    batch qs vs = do
        ts <- catMaybes <$> forM vs (process qs)
        unless (null ts) $
            if any isRight ts
                then do
                    let ch = fromJust $ reqCh qs
                    writeTBMChan ch $ BatchRequest $ rights ts
                else writeTBMChan (outCh qs) $ MsgBatch $ lefts ts
    single qs v = do
        tM <- process qs v
        case tM of
            Nothing -> return ()
            Just (Right t) -> do
                let ch = fromJust $ reqCh qs
                writeTBMChan ch $ SingleRequest t
            Just (Left e) -> writeTBMChan (outCh qs) e
    process qs v = do
        let qM = parseMaybe parseJSON v
        case qM of
            Just q -> request qs q
            Nothing -> do
                let rM = parseMaybe parseJSON v
                case rM of
                    Just r -> response qs r >> return Nothing
                    Nothing -> do
                        let e = OrphanError (rpcVer qs) (errorInvalid v)
                            m = MsgResponse e
                        return $ Just $ Left m
    request qs t =
        case reqCh qs of
            Just _ -> return $ Just $ Right t
            Nothing ->
                case t of
                    Notif {} -> return Nothing
                    Request {} -> do
                        let e = errorMethod (getReqMethod t)
                            v = getReqVer t
                            i = getReqId t
                            m = MsgResponse $ ResponseError v e i
                        return $ Just $ Left m
    response qs r = do
        let hasid =
                case r of
                    Response {} -> True
                    ResponseError {} -> True
                    OrphanError {} -> False -- Ignore orphan errors
        when hasid $ do
            let x = getResId r
            m <- readTVar (sentReqs qs)
            case x `M.lookup` m of
                Nothing -> return () -- Ignore orphan responses
                Just p -> do
                    writeTVar (sentReqs qs) $ M.delete x m
                    putTMVar p $ Just r

-- | Returns Nothing if did not receive response, could not parse it, or
-- request is a notification. Just Left contains the error object returned
-- by server if any. Just Right means response was received just right.
sendRequest :: (MonadIO m, ToJSON q, ToRequest q, FromResponse r)
            => Session -> q -> m (Maybe (Either ErrorObj r))
sendRequest qs q = sendBatchRequest qs [q] >>= \case
  [] -> return Nothing
  x:_ -> return x

-- | Send multiple requests in a batch. If only a single request, do not
-- put it in a batch.
sendBatchRequest :: (MonadIO m, ToJSON q, ToRequest q, FromResponse r)
                 => Session -> [q] -> m [Maybe (Either ErrorObj r)]
sendBatchRequest session qs = do
    let v = rpcVer session
        l = lastId session
        s = sentReqs session
        o = outCh session
        k = dead session
    aps <- liftIO . atomically $ do
        d <- readTVar k
        aps <- forM qs $ \q ->
            if requestIsNotif q
                then return (buildRequest v q undefined, Nothing)
                else do
                    p <- newEmptyTMVar
                    i <- succ <$> readTVar l
                    m <- readTVar s
                    unless d $ writeTVar s $ M.insert i p m
                    unless d $ writeTVar l i
                    if d
                        then return (buildRequest v q i, Nothing)
                        else return (buildRequest v q i, Just p)
        case map fst aps of
            []  -> return ()
            [a] -> unless d $ writeTBMChan o $ MsgRequest a
            as  -> unless d $ writeTBMChan o $ MsgBatch $ map MsgRequest as
        return aps
    if null aps
        then logWith (logger session) LevelDebug "no responses pending"
        else logWith (logger session) LevelDebug "listening for responses if pending"
    liftIO . atomically $ forM aps $ \(a, pM) ->
        case pM of
            Nothing -> return Nothing
            Just  p -> do
                rM <- takeTMVar p
                case rM of
                    Nothing -> return Nothing
                    Just r@Response{} ->
                        case fromResponse (getReqMethod a) r of
                            Nothing -> return Nothing
                            Just  x -> return $ Just $ Right x
                    Just e -> return $ Just $ Left $ getError e

-- | Receive requests from remote endpoint. Returns Nothing if incoming
-- channel is closed or has never been opened. Will reject incoming request
-- if sent in a batch.
receiveRequest :: MonadIO m => Session -> m (Maybe Request)
receiveRequest qs = do
    bt <- receiveBatchRequest qs
    case bt of
        Nothing -> return Nothing
        Just (SingleRequest q) -> return $ Just q
        Just BatchRequest{} -> do
            let e = errorInvalid $ String "not accepting batches"
                m = OrphanError (rpcVer qs) e
            sendResponse qs m
            return Nothing

-- | Receive batch of requests. Will also accept single requests.
receiveBatchRequest :: MonadIO m => Session -> m (Maybe BatchRequest)
receiveBatchRequest qs =
    case reqCh qs of
        Just ch -> do
            logWith (logger qs) LevelDebug "listening for a new request"
            liftIO . atomically $ readTBMChan ch
        Nothing -> do
            logWith (logger qs) LevelError "ignoring requests from remote endpoint"
            return Nothing

-- | Send response message. Do not use to respond to a batch of requests.
sendResponse :: MonadIO m => Session -> Response -> m ()
sendResponse qs r =
    liftIO . atomically . writeTBMChan (outCh qs) $ MsgResponse r

-- | Send batch of responses. Use to respond to a batch of requests.
sendBatchResponse :: MonadIO m => Session -> BatchResponse -> m ()
sendBatchResponse qs (BatchResponse rs) =
    liftIO . atomically . writeTBMChan (outCh qs) $ MsgBatch $ map MsgResponse rs
sendBatchResponse qs (SingleResponse r) =
    liftIO . atomically . writeTBMChan (outCh qs) $ MsgResponse r

-- | Send any message. Do not use this. Use the other high-level functions
-- instead. Will not track request ids. Incoming responses to requests sent
-- using this method will be ignored.
sendMessage :: MonadIO m => Session -> Message -> m ()
sendMessage qs msg = liftIO . atomically $ writeTBMChan (outCh qs) msg

-- | Create JSON-RPC session around conduits from transport layer.  When
-- the action returns the session disappears.
withSession ::
       (MonadIO m, MonadUnliftIO m)
    => Ver -- ^ JSON-RPC version
    -> Bool -- ^ Ignore incoming requests/notifs
    -> Logger -- ^ Logging function
    -> ConduitT ByteString Void m () -- ^ Sink to send messages
    -> ConduitT () ByteString m () -- ^ Source to receive messages from
    -> (Session -> m a) -- ^ JSON-RPC action, given the session
    -> m a -- ^ Output of action
withSession ver ignore lg snk src f = do
    qs <- liftIO . atomically $ initSession ver ignore lg
    let inSnk  = sinkTBMChan (inCh qs)
        outSrc = sourceTBMChan (outCh qs)
    let reader = do
            runConduit $ src .| decodeConduit lg ver .| inSnk
            liftIO . atomically . closeTBMChan $ inCh qs
    withAsync reader $ const $
        withAsync (runConduit $ outSrc .| encodeConduit .| snk) $ \o ->
            withAsync (processIncoming qs) $ const $ do
                a <- f qs
                liftIO $ do
                    atomically . closeTBMChan $ outCh qs
                    _ <- wait o
                    return a


cr :: Monad m => ConduitT ByteString ByteString m ()
cr = CL.map (`B8.snoc` '\n')

--
-- Transports
--

-- | TCP client transport for JSON-RPC.
jsonrpcTCPClient
    :: (MonadIO m, MonadUnliftIO m)
    => Ver            -- ^ JSON-RPC version
    -> Bool           -- ^ Ignore incoming requests or notifications
    -> Logger         -- ^ Logging function
    -> ClientSettings -- ^ Connection settings
    -> (Session -> m a) -- ^ JSON-RPC action, given the session
    -> m a            -- ^ Output of action
jsonrpcTCPClient ver ignore lg cs f = runGeneralTCPClient cs $ \ad ->
    withSession ver ignore lg (cr .| appSink ad) (appSource ad) f

-- | TCP server transport for JSON-RPC.
jsonrpcTCPServer
    :: (MonadIO m, MonadUnliftIO m)
    => Ver             -- ^ JSON-RPC version
    -> Bool            -- ^ Ignore incoming requests or notifications
    -> Logger          -- ^ Logging function
    -> ServerSettings  -- ^ Connection settings
    -> (Session -> m ()) -- ^ Action to perform on connecting client thread, given the session
    -> m a
jsonrpcTCPServer ver ignore lg ss f = runGeneralTCPServer ss $ \cl ->
    withSession ver ignore lg (cr .| appSink cl) (appSource cl) f
