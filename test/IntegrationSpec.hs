{-# LANGUAGE OverloadedStrings #-}

-- | Tests that need a real Postgres database (see @docker-compose.yml@'s
-- @test@ service). These are deliberately fewer and heavier than
-- "PropSpec" — one orchestrated concurrency run rather than hundreds of
-- generated cases, to keep the CPU cost modest while other work shares
-- this machine.
module IntegrationSpec (spec) where

import Control.Concurrent.Async (mapConcurrently, mapConcurrently_)
import Control.Exception (SomeException, try)
import Control.Monad (forM_)
import Data.ByteString.Char8 (pack)
import Data.Either (isLeft)
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.UUID.V4 (nextRandom)
import Database.PostgreSQL.Simple (execute, Only (..))
import System.Environment (lookupEnv)
import System.Random (randomRIO)
import Test.Hspec

import LambdaLedger.Db
import LambdaLedger.Model (replay)
import LambdaLedger.Occ (applyTransaction)
import LambdaLedger.Types

testPool :: IO DbPool
testPool = do
  mUrl <- lookupEnv "DATABASE_URL"
  let connStr =
        maybe
          "host=db port=5432 user=lambdaledger password=lambdaledger dbname=lambdaledger"
          id
          mUrl
  mkPool (pack connStr)

-- | A fresh random suffix so repeated test runs against the same
-- database don't collide on the UNIQUE account-name constraint.
freshSuffix :: IO String
freshSuffix = show <$> (randomRIO (0, 999999 :: Int))

mustCents :: Integer -> Cents
mustCents n = either (error "test: invalid Cents literal") id (mkCents n)

seedAmount :: Cents
seedAmount = mustCents 1000000

testTransferAmount :: Cents
testTransferAmount = mustCents 100

spec :: Spec
spec = describe "LambdaLedger integration (real Postgres)" $ do
  it "replay reconstructs materialized balances exactly, even under heavy concurrent contention" $ do
    pool <- testPool
    suffix <- freshSuffix
    accountIds <- withConn pool $ \conn ->
      mapM
        ( \i -> do
            mAcct <- insertAccount conn (T.pack ("replay-" <> suffix <> "-" <> show i))
            maybe (error "test setup: account creation failed") pure mAcct
        )
        [1 .. 8 :: Int]

    -- Seed every account generously so 600 small concurrent transfers
    -- can never legitimately hit insufficient funds.
    forM_ accountIds $ \aid -> do
      key <- nextRandom
      _ <- applyTransaction pool (IdempotencyKey key) (Deposit aid seedAmount)
      pure ()

    -- 40 concurrent workers x 15 ops each = 600 transactions racing on
    -- only 8 accounts — the CAS retry loop has to earn its keep here.
    mapConcurrently_ (const (workerOps pool accountIds 15)) [1 .. 40 :: Int]

    (entries, materialized) <- withConn pool $ \conn -> do
      es <- getAllTransactionsOrdered conn
      mats <- mapM (\aid -> (,) aid <$> getAccountBalance conn aid) accountIds
      pure (es, [(aid, bal) | (aid, Just bal) <- mats])

    let reconstructed = replay accountIds entries
    forM_ materialized $ \(aid, matBal) ->
      Map.lookup aid reconstructed `shouldBe` Just matBal

  it "resubmitting the same idempotency key returns the original entry instead of double-applying" $ do
    pool <- testPool
    suffix <- freshSuffix
    Just acctA <- withConn pool $ \conn -> insertAccount conn (T.pack ("dup-a-" <> suffix))
    Just acctB <- withConn pool $ \conn -> insertAccount conn (T.pack ("dup-b-" <> suffix))

    seedKey <- nextRandom
    _ <- applyTransaction pool (IdempotencyKey seedKey) (Deposit acctA seedAmount)

    Right order <- pure (mkLockOrder acctA acctB)
    txKey <- nextRandom
    let idemKey = IdempotencyKey txKey
    r1 <- applyTransaction pool idemKey (Transfer order testTransferAmount)
    r2 <- applyTransaction pool idemKey (Transfer order testTransferAmount)

    case (r1, r2) of
      (Right (e1, isNew1), Right (e2, isNew2)) -> do
        isNew1 `shouldBe` True
        isNew2 `shouldBe` False
        entryId e1 `shouldBe` entryId e2
      _ -> expectationFailure ("expected both applications to succeed: " <> show r1 <> ", " <> show r2)

    -- B should have received exactly one transfer's worth, not two.
    Just balB <- withConn pool $ \conn -> getAccountBalance conn acctB
    balanceValue balB `shouldBe` centsValue testTransferAmount

  it "the append-only trigger rejects UPDATE and DELETE on the transactions table" $ do
    pool <- testPool
    suffix <- freshSuffix
    Just acct <- withConn pool $ \conn -> insertAccount conn (T.pack ("append-only-" <> suffix))
    key <- nextRandom
    Right (entry, _) <- applyTransaction pool (IdempotencyKey key) (Deposit acct (mustCents 500))

    updateResult <-
      withConn pool $ \conn ->
        try
          ( execute
              conn
              "UPDATE transactions SET amount_cents = 999999 WHERE id = ?"
              (Only (entryId entry))
          ) ::
          IO (Either SomeException Int64)
    updateResult `shouldSatisfy` isLeft

    deleteResult <-
      withConn pool $ \conn ->
        try
          (execute conn "DELETE FROM transactions WHERE id = ?" (Only (entryId entry))) ::
          IO (Either SomeException Int64)
    deleteResult `shouldSatisfy` isLeft

-- | One worker's share of the concurrency storm: alternately deposit
-- into, or transfer a small fixed amount between, two random accounts
-- from the shared pool. Outcomes aren't asserted on individually here —
-- 'LambdaLedger.Occ' already guarantees each attempt is either fully
-- applied or fully rolled back, so whatever the transactions log ends
-- up containing is exactly what the main test's replay check verifies.
workerOps :: DbPool -> [AccountId] -> Int -> IO ()
workerOps pool accountIds n = replicateM_ n oneOp
  where
    replicateM_ k act = mapM_ (const act) [1 .. k]

    oneOp = do
      isTransfer <- (== (0 :: Int)) <$> randomRIO (0, 1)
      key <- nextRandom
      let idemKey = IdempotencyKey key
      if isTransfer
        then do
          (from, to) <- pickTwo accountIds
          case mkLockOrder from to of
            Right order -> do
              _ <- applyTransaction pool idemKey (Transfer order testTransferAmount)
              pure ()
            Left _ -> pure ()
        else do
          to <- pickOne accountIds
          _ <- applyTransaction pool idemKey (Deposit to testTransferAmount)
          pure ()

    pickOne xs = do
      i <- randomRIO (0, length xs - 1)
      pure (xs !! i)

    pickTwo xs = do
      a <- pickOne xs
      b <- pickOne xs
      if a == b then pickTwo xs else pure (a, b)
