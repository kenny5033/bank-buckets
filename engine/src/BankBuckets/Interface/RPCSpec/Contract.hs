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

data AddBucketResponse = AddBucketSuccess | AddBucketFailure String
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

newtype GetPortfolioRequest = GetPortfolioRequest {id :: Int}
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data GetPortfolioResponse
  = GetPortfolioSuccess
      { rootBucket :: BucketMessage,
        pId :: Int
      }
  | GetPortfolioFailure String
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

newtype OpenPortfolioRequest = OpenPortfolioRequest ()
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data OpenPortfolioResponse
  = OpenPortfolioSuccess
      { rootBucket :: BucketMessage,
        pId :: Int
      }
  | OpenPortfolioFailure String
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data DepositRequest = DepositRequest
  { pId :: Int,
    amount :: Centi
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data DepositResponse = DepositSuccess | DepositFailure String
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data WithdrawRequest = WithdrawRequest
  { pId :: Int,
    targetBucketName :: String,
    amount :: Centi
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data WithdrawResponse = WithdrawSuccess | WithdrawFailure String
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data InterBucketTransactionRequest = InterBucketTransactionRequest
  { pId :: Int,
    fromBucketName :: String,
    toBucketName :: String,
    amount :: Centi
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data InterBucketTransactionResponse = InterBucketTransactionSuccess | InterBucketTransactionFailure String
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data DeleteBucketRequest = DeleteBucketRequest
  { pId :: Int,
    targetBucketName :: String
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data DeleteBucketResponse = DeleteBucketSuccess | DeleteBucketFailure String
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data UpdateBucketRequest = UpdateBucketRequest
  { pId :: Int,
    targetBucketName :: String,
    newName :: Maybe String,
    newPortion :: Maybe Float
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data UpdateBucketResponse = UpdateBucketSuccess | UpdateBucketFailure String
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data BucketMessage = BucketMessage
  { name :: String,
    amount :: Centi,
    portion :: Float,
    parentalPortion :: Float,
    parentalAmount :: Centi,
    subBuckets :: [BucketMessage]
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)
