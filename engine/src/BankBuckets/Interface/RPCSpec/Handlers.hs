module BankBuckets.Interface.RPCSpec.Handlers
  ( rpcInterBucketTransaction,
    rpcWithdraw,
    rpcDeposit,
    rpcOpenPortfolio,
    rpcAddBucket,
    rpcGetPortfolio,
    rpcDeleteBucket,
    rpcUpdateBucket,
  )
where

import BankBuckets.Commands.Bucket
import BankBuckets.Domain.Bucket
import BankBuckets.Domain.Portfolio
import BankBuckets.Interface.RPCSpec.Contract
import BankBuckets.Interface.RPCSpec.Utils
import Control.Lens
import Data.Maybe
import Text.Printf

rpcAddBucket :: (PortfolioRepo r) => r -> AddBucketRequest -> IO AddBucketResponse
rpcAddBucket repo AddBucketRequest {pId, parentName, name, portion} = do
  maybePortfolio <- loadPortfolio repo pId
  case maybePortfolio >>= handlePortfolio handleRoot of
    Right updatedPortfolio -> do
      _ <- upsertPortfolio repo updatedPortfolio
      pure AddBucketSuccess
    Left err -> pure $ AddBucketFailure err
  where
    getParent :: Bucket -> Either String Bucket
    getParent root = do
      let maybeParent = findBucket root ((== parentName) . (^. bucketName))

      case maybeParent of
        Nothing -> Left $ printf "Couldn't find parent bucket name = %s" parentName
        Just parent -> Right parent

    addToParent :: Bucket -> Bucket -> Either String Bucket
    addToParent root parent = newBucket name portion >>= addSubBucket root (== parent)

    handleRoot :: Bucket -> Either String Bucket
    handleRoot root = getParent root >>= addToParent root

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
          pId = pId
        }

rpcDeposit :: (PortfolioRepo r) => r -> DepositRequest -> IO DepositResponse
rpcDeposit repo DepositRequest {pId, amount} = do
  maybePortfolio <- loadPortfolio repo pId
  case maybePortfolio >>= handlePortfolio handleRoot of
    Right updatedPortfolio -> do
      _ <- upsertPortfolio repo updatedPortfolio
      pure DepositSuccess
    Left err -> pure $ DepositFailure err
  where
    handleRoot :: Bucket -> Either String Bucket
    handleRoot root = pure $ depositIntoBucket root (== root) amount

rpcWithdraw :: (PortfolioRepo r) => r -> WithdrawRequest -> IO WithdrawResponse
rpcWithdraw repo WithdrawRequest {pId, targetBucketName, amount} = do
  maybePortfolio <- loadPortfolio repo pId
  case maybePortfolio >>= handlePortfolio handleRoot of
    Right updatedPortfolio -> do
      _ <- upsertPortfolio repo updatedPortfolio
      pure WithdrawSuccess
    Left err -> pure $ WithdrawFailure err
  where
    handleRoot :: Bucket -> Either String Bucket
    handleRoot root = pure $ withdrawFromBucket root ((== targetBucketName) . (^. bucketName)) amount

rpcInterBucketTransaction ::
  (PortfolioRepo r) =>
  r ->
  InterBucketTransactionRequest ->
  IO InterBucketTransactionResponse
rpcInterBucketTransaction repo InterBucketTransactionRequest {pId, fromBucketName, toBucketName, amount} = do
  maybePortfolio <- loadPortfolio repo pId
  case maybePortfolio >>= handlePortfolio handleRoot of
    Right updatedPortfolio -> do
      _ <- upsertPortfolio repo updatedPortfolio
      pure InterBucketTransactionSuccess
    Left err -> pure $ InterBucketTransactionFailure err
  where
    handleRoot :: Bucket -> Either String Bucket
    handleRoot root = do
      let maybeFrom = findBucket root ((== fromBucketName) . (^. bucketName))
      let maybeTo = findBucket root ((== toBucketName) . (^. bucketName))
      case (maybeFrom, maybeTo) of
        (Just fromB, Just toB) -> do pure $ doInterBucketTransaction root (fromB, toB) amount
        (Nothing, _) -> Left $ "Couldn't find from-bucket by name " ++ fromBucketName
        (_, Nothing) -> Left $ "Couldn't find to-bucket by name " ++ toBucketName

rpcDeleteBucket :: (PortfolioRepo r) => r -> DeleteBucketRequest -> IO DeleteBucketResponse
rpcDeleteBucket repo DeleteBucketRequest {pId, targetBucketName} = do
  maybePortfolio <- loadPortfolio repo pId
  case maybePortfolio >>= handlePortfolio handleRoot of
    Right updatedPortfolio -> do
      _ <- upsertPortfolio repo updatedPortfolio
      pure DeleteBucketSuccess
    Left err -> pure $ DeleteBucketFailure err
  where
    handleRoot :: Bucket -> Either String Bucket
    handleRoot root = pure $ deleteBucket root ((== targetBucketName) . (^. bucketName))

rpcUpdateBucket :: (PortfolioRepo r) => r -> UpdateBucketRequest -> IO UpdateBucketResponse
rpcUpdateBucket repo UpdateBucketRequest {pId, targetBucketName, newName, newPortion} = do
  maybePortfolio <- loadPortfolio repo pId
  case maybePortfolio >>= handlePortfolio handleRoot of
    Right updatedPortfolio -> do
      _ <- upsertPortfolio repo updatedPortfolio
      pure UpdateBucketSuccess
    Left err -> pure $ UpdateBucketFailure err
  where
    handleRoot :: Bucket -> Either String Bucket
    handleRoot root = do
      let maybeTargetBucket = findBucket root ((== targetBucketName) . (^. bucketName))
      case maybeTargetBucket of
        Just targetBucket -> do
          let fallbackName = targetBucket ^. bucketName
          let fallbackPortion = targetBucket ^. bucketPortion
          updateSubBucket
            root
            (== targetBucket)
            (fromMaybe fallbackName newName, fromMaybe fallbackPortion newPortion)
        Nothing -> Left $ "Couldn't find bucket by name " ++ targetBucketName
