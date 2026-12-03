module BankBuckets.Interface.RPCSpec.Utils (loadPortfolio, serializeBucket, handlePortfolio) where

import BankBuckets.Domain.Bucket
import BankBuckets.Domain.Portfolio
import BankBuckets.Interface.RPCSpec.Contract
import Control.Lens
import Text.Printf

loadPortfolio :: (PortfolioRepo r) => r -> Int -> IO (Either String Portfolio)
loadPortfolio repo pId = do
  maybePortfolio <- readPortfolio repo pId
  pure $ case maybePortfolio of
    Nothing -> Left $ printf "Couldn't find portfolio id = %d" pId
    Just portfolio -> Right portfolio

handlePortfolio :: (Bucket -> Either String Bucket) -> Portfolio -> Either String Portfolio
handlePortfolio handleRoot portfolio = do
  newRoot <- handleRoot $ portfolio ^. portfolioRootBucket
  pure $ portfolio & portfolioRootBucket .~ newRoot

serializeBucket :: Bucket -> BucketMessage
serializeBucket b =
  BucketMessage
    { name = b ^. bucketName,
      amount = b ^. bucketAmount,
      portion = b ^. bucketPortion,
      parentalPortion = b ^. bucketParentalPortion,
      parentalAmount = b ^. bucketParentalAmount,
      subBuckets = map serializeBucket $ b ^. bucketSubBuckets
    }
