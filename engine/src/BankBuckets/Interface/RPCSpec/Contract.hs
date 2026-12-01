{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DuplicateRecordFields #-}

module BankBuckets.Interface.RPCSpec.Contract where

import Data.Aeson
import Data.Fixed
import GHC.Generics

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
  = AddBucketSuccess BucketMessage
  | AddBucketFailure String
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

newtype GetPortfolioRequest = GetPortfolioRequest Int
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data GetPortfolioResponse
  = GetPortfolioSuccess
      { rootBucket :: BucketMessage,
        id :: Int
      }
  | GetPortfolioFailure String
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

newtype OpenPortfolioRequest = OpenPortfolioRequest ()
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data OpenPortfolioResponse
  = OpenPortfolioSuccess
      { rootBucket :: BucketMessage,
        id :: Int
      }
  | OpenPortfolioFailure String
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data DepositRequest = DepositRequest
  { pId :: Int,
    amount :: Centi
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data DepositResponse = DepositSuccess BucketMessage | DepositFailure String
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data WithdrawRequest = WithdrawRequest
  { pId :: Int,
    targetBucketName :: String,
    amount :: Centi
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data WithdrawResponse = WithdrawSuccess BucketMessage | WithdrawFailure String
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data InterBucketTransactionRequest = InterBucketTransactionRequest
  { pId :: Int,
    fromBucketName :: String,
    toBucketName :: String,
    amount :: Centi
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data InterBucketTransactionResponse = InterBucketTransactionSuccess BucketMessage | InterBucketTransactionFailure String
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data BucketMessage = BucketMessage
  { name :: String,
    amount :: Centi,
    portion :: Float,
    subBuckets :: [BucketMessage]
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)
