module BankBuckets.Interface.RPCSpec.Handlers
  ( rpcInterBucketTransaction,
    rpcWithdraw,
    rpcDeposit,
    rpcOpenPortfolio,
    rpcAddBucket,
    rpcGetPortfolio,
  )
where

import BankBuckets.Commands.Bucket
import BankBuckets.Domain.Bucket
import BankBuckets.Domain.Portfolio
import BankBuckets.Interface.RPCSpec.Contract
import BankBuckets.Interface.RPCSpec.Utils
import Control.Lens
import Text.Printf

rpcAddBucket :: (PortfolioRepo r) => r -> AddBucketRequest -> IO AddBucketResponse
rpcAddBucket repo AddBucketRequest {pId, parentName, name, portion} = do
  maybeRoot <- rpcGetPortfolioRoot repo pId
  let maybeNewRoot = maybeRoot >>= (\root -> getParent root >>= addToParent root)
  pure $ case maybeNewRoot of
    Left err -> AddBucketFailure err
    Right newRoot -> AddBucketSuccess $ serializeBucket newRoot
  where
    getParent :: Bucket -> Either String Bucket
    getParent root = do
      let maybeParent = findBucket root ((== parentName) . (^. bucketName))

      case maybeParent of
        Nothing -> Left $ printf "Couldn't find parent bucket name = %s" parentName
        Just parent -> Right parent

    addToParent :: Bucket -> Bucket -> Either String Bucket
    addToParent root parent = newBucket name portion >>= addSubBucket root (== parent)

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
            GetPortfolioSuccess (serializeBucket $ portfolio ^. portfolioRootBucket) pId
          else
            GetPortfolioFailure "Couldn't match requested portfolio to found portfolio"

rpcOpenPortfolio :: (PortfolioRepo r) => r -> OpenPortfolioRequest -> IO OpenPortfolioResponse
rpcOpenPortfolio repo _ = do
  portfolio <- upsertPortfolio repo $ newPortfolio "main"
  pure $ case portfolio ^. portfolioId of
    Nothing -> OpenPortfolioFailure "Could not associate id with new portfolio"
    Just pId ->
      OpenPortfolioSuccess
        { rootBucket = serializeBucket $ portfolio ^. portfolioRootBucket,
          id = pId
        }

rpcDeposit :: (PortfolioRepo r) => r -> DepositRequest -> IO DepositResponse
rpcDeposit repo DepositRequest {pId, amount} = do
  maybeRoot <- rpcGetPortfolioRoot repo pId
  let newRoot = (\r -> depositIntoBucket r (== r) amount) <$> maybeRoot
  pure $ case newRoot of
    Left err -> DepositFailure err
    Right root -> DepositSuccess $ serializeBucket root

rpcWithdraw :: (PortfolioRepo r) => r -> WithdrawRequest -> IO WithdrawResponse
rpcWithdraw repo WithdrawRequest {pId, targetBucketName, amount} = do
  maybeRoot <- rpcGetPortfolioRoot repo pId
  let newRoot = (\r -> withdrawFromBucket r ((== targetBucketName) . (^. bucketName)) amount) <$> maybeRoot
  pure $ case newRoot of
    Left err -> WithdrawFailure err
    Right root -> WithdrawSuccess $ serializeBucket root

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
            serializeBucket $
              doInterBucketTransaction root (fromB, toB) amount
        (Nothing, _) -> InterBucketTransactionFailure $ "Couldn't find from-bucket by name " ++ fromBucketName
        (_, Nothing) -> InterBucketTransactionFailure $ "Couldn't find to-bucket by name " ++ toBucketName
