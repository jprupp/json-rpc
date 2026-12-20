{-# LANGUAGE OverloadedStrings #-}
import           Control.Monad
import           Control.Monad.IO.Class
import           Data.Aeson
import           Data.Aeson.Types     hiding (Error)
import           Data.Conduit.Network
import qualified Data.Foldable        as F
import           Data.Maybe
import qualified Data.Text            as T
import qualified Data.Text.IO         as T
import           Data.Time.Clock
import           Data.Time.Format
import           Network.JSONRPC
import           UnliftIO
import           UnliftIO.Concurrent

data Req = TimeReq | Ping deriving (Show, Eq)

instance FromRequest Req where
    parseParams "time" = Just $ const $ return TimeReq
    parseParams "ping" = Just $ const $ return Ping
    parseParams _      = Nothing

instance ToRequest Req where
    requestMethod TimeReq = "time"
    requestMethod Ping    = "ping"
    requestIsNotif        = const False

instance ToJSON Req where
    toJSON = const emptyArray

data Res = Time { getTime :: UTCTime } | Pong deriving (Show, Eq)

instance FromResponse Res where
    parseResult "time" = Just $ withText "time" $ \t ->
        case parseTimeM True defaultTimeLocale "%c" $ T.unpack t of
            Just t' -> return $ Time t'
            Nothing -> mzero
    parseResult "ping" = Just $ const $ return Pong
    parseResult _ = Nothing

instance ToJSON Res where
    toJSON (Time t) = toJSON $ formatTime defaultTimeLocale "%c" t
    toJSON Pong     = emptyArray

handleResponse :: Maybe (Either ErrorObj Res) -> Res
handleResponse t =
    case t of
        Nothing        -> error "could not receive or parse response"
        Just (Left e)  -> error $ fromError e
        Just (Right r) -> r

req :: MonadIO m => Session -> m Res
req qs = do
    tEM <- sendRequest qs TimeReq
    debug "sending time request"
    return $ handleResponse tEM

reqBatch :: MonadIO m => Session -> m [Res]
reqBatch qs = do
    debug "sending pings"
    tEMs <- sendBatchRequest qs $ replicate 2 Ping
    return $ map handleResponse tEMs

stderrLogger :: Logger
stderrLogger lvl msg = T.hPutStrLn stderr $ T.pack (show lvl) <> ": " <> msg

debug :: MonadIO m => T.Text -> m ()
debug = liftIO . stderrLogger Debug

respond :: MonadIO m => Respond Req m Res
respond TimeReq = (Right . Time) <$> liftIO getCurrentTime
respond Ping    = return $ Right Pong

main :: IO ()
main =
    jsonrpcTCPClient V2 False stderrLogger (clientSettings 31337 "::1") $ \qs ->
        withAsync (responder qs) $ const $ do
            debug "sending four time requests one second apart"
            replicateM_ 4 $ do
                req qs >>= debug . T.pack . ("response: "++) . show
                liftIO (threadDelay 1000000)
            debug "sending two pings in a batch"
            reqBatch qs >>= debug . T.pack . ("response: "++) . show

responder :: MonadIO m => Session -> m ()
responder qs = do
    debug "listening for new request"
    qM <- receiveBatchRequest qs
    case qM of
        Nothing -> do
            debug "closed request channel, exting"
            return ()
        Just (SingleRequest q) -> do
            debug "got request"
            rM <- buildResponse respond q
            F.forM_ rM $ sendResponse qs
            responder qs
        Just (BatchRequest bq) -> do
            debug "got request batch"
            rs <- catMaybes `liftM` forM bq (buildResponse respond)
            sendBatchResponse qs $ BatchResponse rs
            responder qs
