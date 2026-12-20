{-# LANGUAGE OverloadedStrings #-}
import           Control.Monad
import           Control.Monad.IO.Class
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

stderrLogger :: Logger
stderrLogger lvl msg = T.hPutStrLn stderr $ T.pack (show lvl) <> ": " <> msg

debug :: MonadIO m => T.Text -> m ()
debug = liftIO . stderrLogger Debug

respond :: MonadIO m => Respond Req m Res
respond TimeReq = (Right . Time) <$> liftIO getCurrentTime
respond Ping    = return $ Right Pong

main :: IO ()
main = do
    let ss = serverSettings 31337 "::1"
    jsonrpcTCPServer V2 False stderrLogger ss $ \qs ->
        withAsync (pinger qs) $ const $ srv qs

srv :: MonadIO m => Session -> m ()
srv qs = do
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
            srv qs
        Just (BatchRequest bq) -> do
            debug "got request batch"
            rs <- catMaybes `liftM` forM bq (buildResponse respond)
            sendBatchResponse qs $ BatchResponse rs
            srv qs

pinger :: MonadIO m => Session -> m ()
pinger qs = do
    debug "ping client"
    p <- sendRequest qs Ping
    debug $ T.pack $
        "received " ++ show (p :: Maybe (Either ErrorObj Res))
    liftIO $ threadDelay 1500000
    pinger qs
