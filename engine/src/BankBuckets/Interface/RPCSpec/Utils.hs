module BankBuckets.Interface.RPCSpec.Utils (rpcGetPortfolioRoot, serializeBucket) where

import BankBuckets.Domain.Bucket
import BankBuckets.Domain.Portfolio
import BankBuckets.Interface.RPCSpec.Contract
import Control.Lens
import Text.Printf

rpcGetPortfolioRoot :: (PortfolioRepo r) => r -> Int -> IO (Either String Bucket)
rpcGetPortfolioRoot repo pId = do
  maybePortfolio <- readPortfolio repo pId
  pure $ case maybePortfolio of
    Nothing -> Left $ printf "Couldn't find portfolio id = %d" pId
    Just portfolio -> Right $ portfolio ^. portfolioRootBucket

serializeBucket :: Bucket -> BucketMessage
serializeBucket b =
  BucketMessage
    { name = b ^. bucketName,
      amount = b ^. bucketAmount,
      portion = b ^. bucketPortion,
      subBuckets = map serializeBucket $ b ^. bucketSubBuckets
    }
