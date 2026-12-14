{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

module Main where

import Network.Wai (pathInfo, rawPathInfo, requestHeaders, responseLBS)
import Network.HTTP.Client (Manager)
import Network.HTTP.ReverseProxy
  ( ProxyDest (..)
  , WaiProxyResponse (..)
  , defaultWaiProxySettings
  , waiProxyToSettings
  , wpsModifyResponseHeaders
  , wpsOnExc
  , wpsUpgradeToRaw
  )
import Network.Wai.Handler.Warp (run)
import Network.Wai.Middleware.Cors
import Network.HTTP.Types (encodePathSegments, hAuthorization, status404, status502)
import Network.HTTP.Types.Header (hHost)
import Control.Monad.IO.Class (liftIO)
import Database.PostgreSQL.Simple hiding ((:.))
import Servant
import Data.Pool
import qualified Data.HashMap.Strict as HM

import Data.Swagger
import Servant.Swagger
import Servant.Swagger.UI

import qualified Database.Models as Models
import qualified Database.Queries as Queries
import LajiApi
import Environment (lookupEnvWithDotenv)
import qualified Data.Maybe
import Data.Functor ((<&>))
import Data.Text (Text, unpack)
import Control.Concurrent.STM
import Network.HTTP.Req (HttpConfig (httpConfigAltManager), defaultHttpConfig)
import Data.Text.Lazy.Encoding (encodeUtf8)
import Data.List.Split (splitOn)
import qualified Data.Text.Lazy as Text.Lazy
import qualified Database.Models
import qualified Data.ByteString.Lazy.Char8 as LBS8
import qualified Data.ByteString.Lazy as LBS
import Data.ByteString.Builder (toLazyByteString)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text.Encoding
import Text.Read (readMaybe)
import Database.PostgreSQL.Simple.Migration (runMigration, defaultOptions, MigrationCommand(MigrationDirectory, MigrationInitialization))
import qualified Data.String as DS
import Data.Coerce (coerce)
import Errors

data AppState = AppState
  { appDbConnection :: Pool Connection
  , appPersonCache :: TVar (HM.HashMap Text (CacheElement Person))
  , lajiHttpConfig :: HttpConfig
  , appLajiApiConfig :: LajiApiConfig
  , lajiHttpManager :: Manager
  }

checkUserRights :: Text -> Text -> AppState -> IO Bool
checkUserRights personToken orgId state =
  let
    checkOrg :: Person -> Bool
    checkOrg person =
      (case organisation person of
        Just orgs -> unpack orgId `elem` orgs
        Nothing -> False
      )
      ||
      (case organisationAdmin person of
        Just orgs -> unpack orgId `elem` orgs
        Nothing -> False
      )
  in
    do
      maybePerson <- getPerson personToken (appPersonCache state) (appLajiApiConfig state) (lajiHttpConfig state)
      return $ case maybePerson of
        Just person -> checkOrg person || "MA.admin" `elem` role person
        Nothing -> False

handlerDmpIndex :: AppState -> Handler [Models.Dmp]
handlerDmpIndex state = do
  res <- liftIO $ withConn (appDbConnection state) $ \conn -> Queries.getDataManagementPlans conn
  case res of
    Right plans -> return plans
    Left err -> throwError err500 { errBody = encodeUtf8 $ Text.Lazy.pack err }

handlerDmpPost :: AppState -> Text -> Models.Dmp -> Handler NoContent
handlerDmpPost state personToken dmp = do
  userHasRights <- liftIO $ checkUserRights personToken (coerce $ Models.dmpOrgId dmp) state
  if userHasRights
    then do
      liftIO $ withConn (appDbConnection state) $ \conn -> Queries.insertDataManagementPlan conn dmp
      return NoContent
    else do
      throwError err403 { errBody = "User doesn't have rights for this organization." }

handlerDmpGet :: AppState -> Int -> Handler Models.Dmp
handlerDmpGet state i = do
  res <- liftIO $ withConn (appDbConnection state) $ \conn -> Queries.getDataManagementPlan conn i
  case res of
    Right plans ->
      case Data.Maybe.listToMaybe plans of
        Just dmp -> return dmp
        Nothing -> throwError err404 { errBody = "No such DMP was found." }
    Left err -> throwError err500 { errBody = encodeUtf8 $ Text.Lazy.pack err }

handlerDmpPut :: AppState -> Text -> Int -> Models.Dmp -> Handler NoContent
handlerDmpPut state personToken dmpId dmp =
  let
    idMatch = case Models.dmpId dmp of
      Just i -> i == dmpId
      Nothing -> True
  in do
    orgMatch <- do
      oldPlanRes <- liftIO $ withConn (appDbConnection state) $ \conn -> Queries.getDataManagementPlan conn dmpId
      case oldPlanRes of
        Right oldPlan ->
          return $ Models.dmpOrgId (head oldPlan) == Models.dmpOrgId dmp
        Left err -> throwError err500 { errBody = encodeUtf8 $ Text.Lazy.pack err }
    userHasRights <- liftIO $ checkUserRights personToken (coerce $ Models.dmpOrgId dmp) state
    if idMatch
      then if orgMatch
        then if userHasRights
          then do
            liftIO $ withConn (appDbConnection state) $ \conn -> Queries.updateDataManagementPlan conn dmpId dmp
            return NoContent
          else do
            throwError err401 { errBody = "User doesn't have rights for this organization." }
        else do
          throwError err403 { errBody = "DMPs can't be transferred between organizations." }
      else do
        throwError err403 { errBody = "Id mismatch." }

handlerDmpDelete :: AppState -> Text -> Int -> Handler NoContent
handlerDmpDelete state personToken dmpId = do
  dmpsResult <- liftIO $ withConn (appDbConnection state) $ \conn -> Queries.getDataManagementPlan conn dmpId
  case dmpsResult of
    Left err -> throwError err404 { errBody = LBS8.pack $ "Could not find DMP: " ++ err }
    Right dmps -> do
      userHasRights <- liftIO $ checkUserRights personToken (coerce $ Database.Models.dmpOrgId $ head dmps) state
      if userHasRights
        then do
          liftIO $ withConn (appDbConnection state) $ \conn -> Queries.deleteDataManagementPlan conn dmpId
          return NoContent
        else do
          throwError err403 { errBody = "User doesn't have rights for this organization." }

handlerNotFound :: Application
handlerNotFound _ respond = respond $ responseLBS status404 [("Content-Type", "text/plain")] "404 - Route Not Found"

handlerLajiApi :: AppState -> Text -> Application
handlerLajiApi state endpoint = waiProxyToSettings chooseUpstream settings (lajiHttpManager state)
  where
    settings = defaultWaiProxySettings
      { wpsModifyResponseHeaders = \_ _ -> filter (\(header, _) -> header `notElem` upstreamCorsHeaders)
      , wpsOnExc = onError
      , wpsUpgradeToRaw = const False
      }
    upstreamCorsHeaders =
      [ "Access-Control-Allow-Origin"
      , "Access-Control-Allow-Credentials"
      , "Access-Control-Allow-Headers"
      , "Access-Control-Allow-Methods"
      , "Access-Control-Expose-Headers"
      , "Access-Control-Max-Age"
      ]

    cfg = appLajiApiConfig state
    upstream = ProxyDest (Text.Encoding.encodeUtf8 $ Text.pack $ lajiApiHostName cfg) 443
    accessToken = Text.Encoding.encodeUtf8 $ Text.pack $ lajiApiAccessToken cfg

    chooseUpstream req
      | any invalidSegment (pathInfo req) = pure (WPRApplication handlerNotFound)
      | otherwise = pure (WPRModifiedRequestSecure modifiedReq upstream)
      where
        modifiedReq = req
          { rawPathInfo = LBS.toStrict $ toLazyByteString $
              encodePathSegments (endpoint : pathInfo req)
          , requestHeaders =
              (hAuthorization, "Bearer " <> accessToken)
                : filter (\(header, _) -> header /= hAuthorization && header /= hHost) (requestHeaders req)
          }

    invalidSegment segment =
      segment == "." || segment == ".." || Text.any (`elem` ("/\\;" :: String)) segment

    onError _ _ sendResponse =
      sendResponse $ responseLBS status502 [("Content-Type", "text/plain")] "Laji API unavailable"

type API =
  "dmp" :>
    (     Get '[JSON] [Models.Dmp]
    :<|>  QueryParam' '[Required] "personToken" Text :> ReqBody '[JSONErr] Models.Dmp :> Post '[JSON] NoContent
    :<|>  Capture "id" Int :> Get '[JSON] Models.Dmp
    :<|>  QueryParam' '[Required] "personToken" Text :> Capture "id" Int :> ReqBody '[JSONErr] Models.Dmp :> Put '[JSON] NoContent
    :<|>  QueryParam' '[Required] "personToken" Text :> Capture "id" Int :> Delete '[JSON] NoContent
    )
  :<|> "lajiapi" :>
    ( "person" :> Raw
    :<|> "authentication-event" :> Raw
    :<|> "organizations" :> Raw
    )
  :<|> Raw

type APIWithSwagger = SwaggerSchemaUI "swagger-ui" "swagger.json" :<|> API

apiSwagger :: Swagger
apiSwagger = toSwagger (Proxy :: Proxy API)

apiServer :: AppState -> Server API
apiServer appState =
  (     handlerDmpIndex appState
  :<|>  handlerDmpPost appState
  :<|>  handlerDmpGet appState
  :<|>  handlerDmpPut appState
  :<|>  handlerDmpDelete appState
  )
  :<|> (
           Tagged (handlerLajiApi appState "person")
      :<|> Tagged (handlerLajiApi appState "authentication-event")
      :<|> Tagged (handlerLajiApi appState "organizations")
  )
  :<|> Tagged handlerNotFound

server :: AppState -> Server APIWithSwagger
server appState = swaggerSchemaUIServer apiSwagger :<|> apiServer appState

customCorsPolicy :: [Origin] -> CorsResourcePolicy
customCorsPolicy origins = simpleCorsResourcePolicy
  { corsOrigins = Just (origins, True)
  , corsRequestHeaders = ["Content-Type", "Authorization", "Person-Token", "API-Version"]
  , corsMethods = ["GET", "POST", "OPTIONS", "PUT", "DELETE"]
  , corsRequireOrigin = False
  , corsIgnoreFailures = False
  }

jsonBodyErr :: ErrorFormatter
jsonBodyErr _ _ errStr =
  err400 { errHeaders = [("Content-Type","application/json; charset=utf-8")]
         , errBody    = LBS8.pack errStr
         }

formatters :: ErrorFormatters
formatters = defaultErrorFormatters { bodyParserErrorFormatter = jsonBodyErr }

app :: AppState -> [Origin] -> Application
app appState origins =
  cors (const $ Just $ customCorsPolicy origins) $
    serveWithContext (Proxy :: Proxy APIWithSwagger) (formatters :. EmptyContext) (server appState)

lookupEnvInt :: String -> Int -> IO Int
lookupEnvInt name def = do
  maybeStr <- lookupEnvWithDotenv name
  case maybeStr of
    Just str -> case readMaybe str of
      Just int -> return int
      Nothing -> do
        print ("Environment variable " ++ name ++ " is not a valid Int.")
        return def
    Nothing -> return def

lookupEnvHosts :: String -> [Origin] -> IO [Origin]
lookupEnvHosts name def = do
  maybeStr <- lookupEnvWithDotenv name
  case maybeStr of
    Just str -> return (map DS.fromString (splitOn "," str))
    Nothing -> return def

lookupDbConnectInfo :: IO ConnectInfo
lookupDbConnectInfo = do
  host <- lookupEnvWithDotenv "LAJI_DMP_DATABASE_HOST" <&> Data.Maybe.fromMaybe "localhost"
  port <- lookupEnvInt "LAJI_DMP_DATABASE_PORT" 5432
  user <- lookupEnvWithDotenv "LAJI_DMP_DATABASE_USER" <&> Data.Maybe.fromMaybe "dev"
  pwd <- lookupEnvWithDotenv "LAJI_DMP_DATABASE_PWD" <&> Data.Maybe.fromMaybe "1234"
  db <- lookupEnvWithDotenv "LAJI_DMP_DATABASE_DB" <&> Data.Maybe.fromMaybe "dmp"
  return defaultConnectInfo { connectHost = host, connectPort = fromIntegral port, connectUser = user, connectPassword = pwd, connectDatabase = db }

mkPool :: ConnectInfo -> IO (Pool Connection)
mkPool connectInfo =
  newPool $ defaultPoolConfig
    (connect connectInfo)
    close
    10 -- idle timeout
    60 -- max resources

withConn :: Pool Connection -> (Connection -> IO a) -> IO a
withConn = withResource

main :: IO ()
main = do
  connectInfo <- lookupDbConnectInfo
  connPool <- mkPool connectInfo
  hostPort <- lookupEnvInt "LAJI_DMP_PORT" 4000
  _ <- withConn connPool $ \conn -> runMigration conn defaultOptions MigrationInitialization
  _ <- withConn connPool $ \conn -> runMigration conn defaultOptions $ MigrationDirectory "./migrations"

  origins <- lookupEnvHosts "ALLOWED_HOSTS" ["http://localhost:8000", "chrome-extension://dabkfpeebkikmgdianbkchblbdibbfhl"]
  personCache <- newTVarIO HM.empty
  lajiApiConfig <- lookupLajiApiConfig
  lajiHttpManager <- createHttpManager lajiApiConfig
  let lajiHttpConfig = defaultHttpConfig { httpConfigAltManager = Just lajiHttpManager }
  let appState = AppState
        { appDbConnection = connPool
        , appPersonCache = personCache
        , lajiHttpConfig = lajiHttpConfig
        , appLajiApiConfig = lajiApiConfig
        , lajiHttpManager = lajiHttpManager
        }
  print ("Hosting on port " ++ show hostPort :: String)
  run hostPort (app appState origins)
