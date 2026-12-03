{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

module BankBuckets.Interface.JSONRPC (runJSONRPC) where

import BankBuckets.Domain.Portfolio
import BankBuckets.Interface.Common
import BankBuckets.Interface.RPCSpec.Contract
import BankBuckets.Interface.RPCSpec.Handlers
import Data.Aeson
import Data.Maybe
import GHC.Generics
import GHC.IO
import Network.HTTP.Types
import Network.Wai
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp

runJSONRPC :: (PortfolioRepo r) => r -> IO ()
runJSONRPC portfolioRepo =
  bracket
    (openDomainSocket "jsonrpc.sock")
    closeSocket
    ( \sock -> do
        runSettingsSocket defaultSettings sock $ jsonRPCApp portfolioRepo
    )

jsonRPCApp :: (PortfolioRepo r) => r -> Application
jsonRPCApp repo req respond
  | Wai.requestMethod req /= methodPost = respond $ responseLBS status405 [] "POST only"
  | otherwise = do
      body <- strictRequestBody req
      case eitherDecode body :: Either String (JSONRPCRequest Value) of
        Left err -> jsonRPCFailure (-32700, "Parse error when parsing request", Just err)
        Right JSONRPCRequest {method, id = rid, params = params'} ->
          let params = fromMaybe Null params'
           in case method of
                "ping" ->
                  mapM (\r -> pure $ object ["pong" .= r]) (fromJSON params :: Result PingRequest) >>= jsonRPCRespond rid
                "getPortfolio" ->
                  mapM (rpcGetPortfolio repo) (fromJSON params :: Result GetPortfolioRequest) >>= jsonRPCRespond rid
                "openPortfolio" ->
                  mapM (rpcOpenPortfolio repo) (fromJSON params :: Result OpenPortfolioRequest) >>= jsonRPCRespond rid
                "addBucket" ->
                  mapM (rpcAddBucket repo) (fromJSON params :: Result AddBucketRequest) >>= jsonRPCRespond rid
                "deposit" ->
                  mapM (rpcDeposit repo) (fromJSON params :: Result DepositRequest) >>= jsonRPCRespond rid
                "withdraw" ->
                  mapM (rpcWithdraw repo) (fromJSON params :: Result WithdrawRequest) >>= jsonRPCRespond rid
                "interBucketTransaction" ->
                  mapM (rpcInterBucketTransaction repo) (fromJSON params :: Result InterBucketTransactionRequest) >>= jsonRPCRespond rid
                "deleteBucket" ->
                  mapM (rpcDeleteBucket repo) (fromJSON params :: Result DeleteBucketRequest) >>= jsonRPCRespond rid
                "updateBucket" ->
                  mapM (rpcUpdateBucket repo) (fromJSON params :: Result UpdateBucketRequest) >>= jsonRPCRespond rid
                _ -> jsonRPCFailure (-32600, "Invalid method", Nothing :: Maybe String)
  where
    jsonRPCSuccess :: (ToJSON r) => JSONRPCID -> r -> IO ResponseReceived
    jsonRPCSuccess id' = respond . jsonResp . toJSON . newJSONRPCSuccessResponse id'

    jsonRPCFailure :: (ToJSON r) => (Int, String, Maybe r) -> IO ResponseReceived
    jsonRPCFailure = respond . jsonResp . toJSON . newJSONRPCFailureResponse

    jsonRPCRespond :: (ToJSON r) => JSONRPCID -> Result r -> IO ResponseReceived
    jsonRPCRespond id' parse = case parse of
      Success r -> jsonRPCSuccess id' r
      Error msg -> jsonRPCFailure (-32700, msg, Nothing :: Maybe String)

type JSONRPCID = Maybe Integer

data JSONRPCRequest r = JSONRPCRequest
  { jsonrpc :: String,
    method :: String,
    params :: Maybe r,
    id :: JSONRPCID
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data JSONRPCErrorResponse d = JSONRPCErrorResponse
  { code :: Int,
    message :: String,
    data' :: Maybe d
  }
  deriving (Show, Eq, Generic)

instance (ToJSON d) => ToJSON (JSONRPCErrorResponse d) where
  toJSON r = object ["code" .= r.code, "message" .= r.message, "data" .= r.data']

data JSONRPCResponse r
  = JSONRPCResponse
      { result :: r,
        id :: JSONRPCID
      }
  | JSONRPCFailureResponse
      { error :: JSONRPCErrorResponse r,
        id :: JSONRPCID
      }
  deriving (Show, Eq, Generic)

instance (ToJSON r) => ToJSON (JSONRPCResponse r) where
  toJSON r = case r of
    JSONRPCResponse {result, id = id'} ->
      object
        [ "jsonrpc" .= ("2.0" :: String),
          "result" .= result,
          "id" .= id'
        ]
    JSONRPCFailureResponse {error = error', id = id'} ->
      object
        [ "jsonrpc" .= ("2.0" :: String),
          "error" .= error',
          "id" .= id'
        ]

newJSONRPCSuccessResponse :: (ToJSON r) => JSONRPCID -> r -> JSONRPCResponse r
newJSONRPCSuccessResponse rid r =
  JSONRPCResponse
    { result = r,
      id = rid
    }

newJSONRPCFailureResponse :: (ToJSON r) => (Int, String, Maybe r) -> JSONRPCResponse r
newJSONRPCFailureResponse (code, msg, r) =
  JSONRPCFailureResponse
    { error = JSONRPCErrorResponse {code = code, message = msg, data' = r},
      id = Nothing
    }

jsonResp :: Value -> Response
jsonResp v = responseLBS status200 [(hContentType, "application/json")] $ encode v
