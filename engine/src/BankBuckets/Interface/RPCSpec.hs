{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DuplicateRecordFields #-}

module BankBuckets.Interface.RPCSpec
  ( PingRequest (..),
    AddBucketRequest (..),
    rpcAddBucket,
    GetPortfolioRequest (..),
    rpcGetPortfolio,
    OpenPortfolioRequest (..),
    rpcOpenPortfolio,
    DepositRequest (..),
    rpcDeposit,
    WithdrawRequest (..),
    rpcWithdraw,
    InterBucketTransactionRequest (..),
    rpcInterBucketTransaction,
  )
where

import BankBuckets.Commands.Bucket
import BankBuckets.Domain.Bucket
import BankBuckets.Domain.Portfolio
import Control.Lens
import Data.Aeson
import Data.Fixed
import GHC.Generics
import Text.Printf

newtype PingRequest = PingRequest (Maybe [Value])
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data AddBucketRequest = AddBucketRequest
  { pId :: Int,
    parentName :: String,
    name :: String,
    portion :: Float
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data AddBucketResponse
  = AddBucketSuccess Bucket
  | AddBucketFailure String
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

rpcAddBucket :: (PortfolioRepo r) => r -> AddBucketRequest -> IO AddBucketResponse
rpcAddBucket repo AddBucketRequest {pId, parentName, name, portion} = do
  maybeRoot <- rpcGetPortfolioRoot repo pId
  let maybeNewRoot = maybeRoot >>= (\root -> getParent root >>= addToParent root)
  pure $ case maybeNewRoot of
    Left err -> AddBucketFailure err
    Right newRoot -> AddBucketSuccess newRoot
  where
    getParent :: Bucket -> Either String Bucket
    getParent root = do
      let maybeParent = findBucket root ((== parentName) . (^. bucketName))

      case maybeParent of
        Nothing -> Left $ printf "Couldn't find parent bucket name = %s" parentName
        Just parent -> Right parent

    addToParent :: Bucket -> Bucket -> Either String Bucket
    addToParent root parent = newBucket name portion >>= addSubBucket root (== parent)

newtype GetPortfolioRequest = GetPortfolioRequest Int
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data GetPortfolioResponse
  = GetPortfolioSuccess
      { rootBucket :: Bucket,
        id :: Int
      }
  | GetPortfolioFailure String
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

rpcGetPortfolio :: (PortfolioRepo r) => r -> GetPortfolioRequest -> IO GetPortfolioResponse
rpcGetPortfolio repo (GetPortfolioRequest id') = do
  maybePortfolio <- readPortfolio repo id'
  pure $ case maybePortfolio of
    Nothing -> GetPortfolioFailure (printf "Couldn't find portfolio id = %d" id')
    Just portfolio -> case portfolio ^. portfolioId of
      Nothing -> GetPortfolioFailure "Couldn't match requested portfolio to found portfolio"
      Just pId ->
        if pId == id'
          then
            GetPortfolioSuccess (portfolio ^. portfolioRootBucket) pId
          else
            GetPortfolioFailure "Couldn't match requested portfolio to found portfolio"

newtype OpenPortfolioRequest = OpenPortfolioRequest ()
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data OpenPortfolioResponse
  = OpenPortfolioSuccess
      { rootBucket :: Bucket,
        id :: Int
      }
  | OpenPortfolioFailure String
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

rpcOpenPortfolio :: (PortfolioRepo r) => r -> OpenPortfolioRequest -> IO OpenPortfolioResponse
rpcOpenPortfolio repo _ = do
  portfolio <- upsertPortfolio repo $ newPortfolio "main"
  pure $ case portfolio ^. portfolioId of
    Nothing -> OpenPortfolioFailure "Could not associate id with new portfolio"
    Just pId ->
      OpenPortfolioSuccess
        { rootBucket = portfolio ^. portfolioRootBucket,
          id = pId
        }

data DepositRequest = DepositRequest
  { pId :: Int,
    amount :: Centi
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data DepositResponse = DepositSuccess Bucket | DepositFailure String
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

rpcDeposit :: (PortfolioRepo r) => r -> DepositRequest -> IO DepositResponse
rpcDeposit repo DepositRequest {pId, amount} = do
  maybeRoot <- rpcGetPortfolioRoot repo pId
  let newRoot = (\r -> depositIntoBucket r (== r) amount) <$> maybeRoot
  pure $ case newRoot of
    Left err -> DepositFailure err
    Right root -> DepositSuccess root

data WithdrawRequest = WithdrawRequest
  { pId :: Int,
    targetBucketName :: String,
    amount :: Centi
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data WithdrawResponse = WithdrawSuccess Bucket | WithdrawFailure String
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

rpcWithdraw :: (PortfolioRepo r) => r -> WithdrawRequest -> IO WithdrawResponse
rpcWithdraw repo WithdrawRequest {pId, targetBucketName, amount} = do
  maybeRoot <- rpcGetPortfolioRoot repo pId
  let newRoot = (\r -> withdrawFromBucket r ((== targetBucketName) . (^. bucketName)) amount) <$> maybeRoot
  pure $ case newRoot of
    Left err -> WithdrawFailure err
    Right root -> WithdrawSuccess root

data InterBucketTransactionRequest = InterBucketTransactionRequest
  { pId :: Int,
    fromBucketName :: String,
    toBucketName :: String,
    amount :: Centi
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data InterBucketTransactionResponse = InterBucketTransactionSuccess Bucket | InterBucketTransactionFailure String
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

rpcInterBucketTransaction ::
  (PortfolioRepo r) =>
  r ->
  InterBucketTransactionRequest ->
  IO InterBucketTransactionResponse
rpcInterBucketTransaction repo InterBucketTransactionRequest {pId, fromBucketName, toBucketName, amount} = do
  maybeRoot <- rpcGetPortfolioRoot repo pId
  pure $ case maybeRoot of
    Left err -> InterBucketTransactionFailure err
    Right root -> do
      let maybeFrom = findBucket root ((== fromBucketName) . (^. bucketName))
      let maybeTo = findBucket root ((== toBucketName) . (^. bucketName))
      case (maybeFrom, maybeTo) of
        (Just fromB, Just toB) ->
          InterBucketTransactionSuccess $
            doInterBucketTransaction root (fromB, toB) amount
        _ -> InterBucketTransactionFailure "Couldn't find from and / or to buckets"

rpcGetPortfolioRoot :: (PortfolioRepo r) => r -> Int -> IO (Either String Bucket)
rpcGetPortfolioRoot repo pId = do
  maybePortfolio <- readPortfolio repo pId
  pure $ case maybePortfolio of
    Nothing -> Left $ printf "Couldn't find portfolio id = %d" pId
    Just portfolio -> Right $ portfolio ^. portfolioRootBucket
