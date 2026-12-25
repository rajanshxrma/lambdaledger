-- | The optimistic-concurrency-control orchestration: turns a
-- 'Transaction' request into a durable 'LedgerEntry', retrying on
-- version conflicts and de-duplicating on idempotency key.
--
-- Every attempt runs inside one Postgres transaction. Within that
-- transaction: read the touched account(s)' current balance + version
-- (payer first, then payee, no row locks), compute the new balances with the
-- pure model in "LambdaLedger.Model", CAS-write them back, then try to
-- insert the transaction row under its idempotency key. If the CAS
-- write loses a race, the whole Postgres transaction is rolled back and
-- the attempt is retried with backoff. If the idempotency insert loses
-- a race (someone else already recorded this exact request), the
-- attempt's balance changes are rolled back too, and the caller gets
-- back the entry that /did/ get recorded — the request is treated as
-- already having succeeded, not as an error.
module LambdaLedger.Occ
  ( applyTransaction
  ) where

import qualified Data.Map.Strict as Map
import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Data.Int (Int64)
import Data.Maybe (isNothing)
import Database.PostgreSQL.Simple (Connection, begin, commit, rollback)
import System.Random (randomRIO)

import LambdaLedger.Db
import LambdaLedger.Model (applyTx)
import LambdaLedger.Types

maxAttempts :: Int
maxAttempts = 5

-- | Apply one transaction request under its idempotency key. The 'Bool'
-- in a successful result is 'True' if this call is what actually
-- created the entry, 'False' if an identical request had already
-- succeeded before (a duplicate/replay) and this call just returned it.
applyTransaction
  :: DbPool
  -> IdempotencyKey
  -> Transaction
  -> IO (Either LedgerError (LedgerEntry, Bool))
applyTransaction pool idemKey tx = do
  -- Fast path: if this exact request already succeeded, don't even open
  -- a write transaction.
  existing <- withConn pool (`getTransactionByIdemKey` idemKey)
  case existing of
    Just entry -> pure (Right (entry, False))
    Nothing -> go maxAttempts
  where
    go :: Int -> IO (Either LedgerError (LedgerEntry, Bool))
    go 0 = pure (Left VersionConflictExhausted)
    go attemptsLeft = do
      result <- withConn pool (\conn -> attempt conn idemKey tx)
      case result of
        AttemptOk entry -> pure (Right (entry, True))
        AttemptDuplicate -> do
          existing <- withConn pool (`getTransactionByIdemKey` idemKey)
          case existing of
            Just entry -> pure (Right (entry, False))
            Nothing -> pure (Left VersionConflictExhausted) -- shouldn't happen
        AttemptFatal err -> pure (Left err)
        AttemptRetry -> do
          backoff attemptsLeft
          go (attemptsLeft - 1)

data AttemptResult
  = AttemptOk LedgerEntry
  | AttemptDuplicate
  | AttemptRetry
  | AttemptFatal LedgerError

-- | One full attempt, inside one Postgres transaction. 'runAttempt'
-- itself is responsible for calling 'rollback' on every non-success
-- path (version conflict, fatal domain error, duplicate idempotency
-- key) — deliberately not using postgresql-simple's 'withTransaction'
-- helper here, since that helper always commits on a normal return and
-- there is no single "normal return = success" story once a soft
-- rollback-and-report-back outcome is one of the expected results, not
-- an exception.
attempt :: Connection -> IdempotencyKey -> Transaction -> IO AttemptResult
attempt conn idemKey tx = do
  begin conn
  outcome <- try (runAttempt conn idemKey tx) :: IO (Either SomeException AttemptResult)
  case outcome of
    Left _ -> do
      _ <- (try (rollback conn) :: IO (Either SomeException ()))
      pure AttemptRetry
    Right r@(AttemptOk _) -> do
      commit conn
      pure r
    Right r -> pure r -- runAttempt already rolled back on this path

runAttempt :: Connection -> IdempotencyKey -> Transaction -> IO AttemptResult
runAttempt conn idemKey tx = do
  let touched = touchedAccounts tx
  fetched <- mapM (\a -> (,) a <$> getAccountForUpdate conn a) touched
  if any (isNothing . snd) fetched
    then do
      rollback conn
      pure (AttemptFatal (accountNotFoundError fetched))
    else do
      let ledger = Map.fromList [(a, bal) | (a, Just (bal, _)) <- fetched]
          versions = Map.fromList [(a, ver) | (a, Just (_, ver)) <- fetched]
      case applyTx ledger tx of
        Left err -> do
          rollback conn
          pure (AttemptFatal err)
        Right (_, (mFromBal, mToBal)) -> do
          casResults <- mapM
            (\(a, newBal) -> casUpdateBalance conn a (versions Map.! a) newBal)
            (updatedBalances tx mFromBal mToBal)
          if not (and casResults)
            then do
              rollback conn
              pure AttemptRetry
            else do
              let (mFrom, mTo, amt, kind) = describeTx tx
              inserted <-
                insertTransactionIfNew conn idemKey kind mFrom mTo amt mFromBal mToBal
              case inserted of
                Just entry -> pure (AttemptOk entry)
                Nothing -> do
                  rollback conn
                  pure AttemptDuplicate

touchedAccounts :: Transaction -> [AccountId]
touchedAccounts (Deposit acctTo _) = [acctTo]
touchedAccounts (Withdrawal acctFrom _) = [acctFrom]
touchedAccounts (Transfer order _) = [transferFrom order, transferTo order]

updatedBalances :: Transaction -> Maybe Balance -> Maybe Balance -> [(AccountId, Balance)]
updatedBalances (Deposit acctTo _) _ (Just toBal) = [(acctTo, toBal)]
updatedBalances (Withdrawal acctFrom _) (Just fromBal) _ = [(acctFrom, fromBal)]
updatedBalances (Transfer order _) (Just fromBal) (Just toBal) =
  [(transferFrom order, fromBal), (transferTo order, toBal)]
updatedBalances _ _ _ = []

describeTx :: Transaction -> (Maybe AccountId, Maybe AccountId, Cents, TxKind)
describeTx (Deposit acctTo amt) = (Nothing, Just acctTo, amt, TxDeposit)
describeTx (Withdrawal acctFrom amt) = (Just acctFrom, Nothing, amt, TxWithdrawal)
describeTx (Transfer order amt) = (Just (transferFrom order), Just (transferTo order), amt, TxTransfer)

accountNotFoundError :: [(AccountId, Maybe (Balance, Int64))] -> LedgerError
accountNotFoundError fetched =
  case [a | (a, Nothing) <- fetched] of
    (a : _) -> AccountNotFound a
    [] -> AccountNotFound (AccountId (-1)) -- unreachable

backoff :: Int -> IO ()
backoff attemptsLeft = do
  jitter <- randomRIO (0, 10000)
  let base = (maxAttempts - attemptsLeft + 1) * 10000
  threadDelay (base + jitter)
