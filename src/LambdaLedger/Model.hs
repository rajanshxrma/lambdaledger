-- | The pure, in-memory ledger model.
--
-- This module has no knowledge of Postgres, HTTP, or IO at all — it is
-- exactly the arithmetic a transaction performs, nothing else. That
-- makes it directly usable in two places that would otherwise need two
-- separate hand-written implementations to stay honest:
--
--   * 'LambdaLedger.Db' runs the /real/ CAS updates against Postgres,
--     but the delta each transaction applies is computed by calling
--     into this module, so the database and the model can never
--     silently disagree about what a deposit/withdrawal/transfer means.
--   * The QuickCheck properties in @test\/PropSpec.hs@ generate random
--     transaction sequences and check properties purely against
--     'applyTx' — fast, no database required.
--   * The integration test's replay check folds a real transaction log
--     (fetched from Postgres) back through 'applyTx' and asserts the
--     result matches the materialized balances exactly — this module
--     doubles as the "oracle" that proves the database never diverged
--     from what the transactions actually mean.
module LambdaLedger.Model
  ( Ledger
  , applyTx
  , replay
  ) where

import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)

import LambdaLedger.Types

-- | The current balance of every known account.
type Ledger = Map AccountId Balance

-- | Apply one transaction to a ledger, returning the updated ledger and
-- the post-transaction balance of whichever account(s) the transaction
-- touched (mirroring the @from_balance_after@ \/ @to_balance_after@
-- columns in the transactions log). Fails with 'AccountNotFound' if a
-- referenced account isn't in the ledger, or with 'InsufficientFunds' \/
-- 'NegativeBalance' if the transaction would drive a balance below zero.
applyTx
  :: Ledger
  -> Transaction
  -> Either LedgerError (Ledger, (Maybe Balance, Maybe Balance))
applyTx ledger tx = case tx of
  Deposit acctTo amt -> do
    bal <- lookupAccount ledger acctTo
    newBal <- applyDelta (centsValue amt) bal
    let ledger' = Map.insert acctTo newBal ledger
    pure (ledger', (Nothing, Just newBal))

  Withdrawal acctFrom amt -> do
    bal <- lookupAccount ledger acctFrom
    newBal <- case applyDelta (negate (centsValue amt)) bal of
      Left (NegativeBalance _) -> Left (InsufficientFunds acctFrom)
      other                    -> other
    let ledger' = Map.insert acctFrom newBal ledger
    pure (ledger', (Just newBal, Nothing))

  Transfer order amt -> do
    let acctFrom = transferFrom order
        acctTo   = transferTo order
    fromBal <- lookupAccount ledger acctFrom
    toBal   <- lookupAccount ledger acctTo
    newFromBal <- case applyDelta (negate (centsValue amt)) fromBal of
      Left (NegativeBalance _) -> Left (InsufficientFunds acctFrom)
      other                    -> other
    newToBal <- applyDelta (centsValue amt) toBal
    let ledger' =
          Map.insert acctTo newToBal (Map.insert acctFrom newFromBal ledger)
    pure (ledger', (Just newFromBal, Just newToBal))

lookupAccount :: Ledger -> AccountId -> Either LedgerError Balance
lookupAccount ledger acct = case Map.lookup acct ledger of
  Nothing  -> Left (AccountNotFound acct)
  Just bal -> Right bal

-- | Reconstruct final balances from scratch by folding a full,
-- chronologically-ordered transaction log through 'applyTx', starting
-- every known account at a zero balance. This is what the integration
-- test uses to independently prove the database's materialized
-- @balance_cents@ never silently diverged from what the log actually
-- says happened — the single most load-bearing check in the project.
--
-- Takes the set of account ids that exist (so accounts with no
-- transactions yet still start at zero and are included in the result)
-- plus the ordered entries to replay.
replay :: [AccountId] -> [LedgerEntry] -> Ledger
replay accountIds entries = foldl step initial entries
  where
    initial :: Ledger
    initial = Map.fromList [(a, zeroBalance) | a <- accountIds]

    step :: Ledger -> LedgerEntry -> Ledger
    step ledger entry =
      set (entryFrom entry) (entryFromBalanceAfter entry) $
        set (entryTo entry) (entryToBalanceAfter entry) ledger

    set :: Maybe AccountId -> Maybe Balance -> Ledger -> Ledger
    set (Just acct) (Just bal) l = Map.insert acct bal l
    set _ _ l                    = l
