{-# LANGUAGE ScopedTypeVariables #-}

-- | Property-based tests against the pure model in "LambdaLedger.Model"
-- — no database involved. These are the fast, exhaustively-random
-- counterpart to the slower integration test's single hand-constructed
-- scenario.
module PropSpec (spec) where

import qualified Data.Map.Strict as Map
import Data.Either (isLeft, isRight)
import Data.Int (Int64)
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import qualified Data.UUID as UUID
import Test.Hspec
import Test.QuickCheck hiding (replay)

import LambdaLedger.Model
import LambdaLedger.Types

-- | A small, fixed universe of accounts to generate transactions over.
-- Kept small deliberately: the interesting behaviour (conflicts,
-- shared-account contention) needs repeated collisions, which a wide
-- account space would dilute.
testAccounts :: [AccountId]
testAccounts = map AccountId [1, 2, 3, 4]

-- | Every account starts at zero, deliberately — this matches the real
-- system's actual invariant (an account is created at a zero balance;
-- every cent that ever appears in it is captured by some Deposit
-- transaction in the log). A nonzero synthetic seed here would make the
-- 'replay' property below compare apples to oranges: 'replay' always
-- reconstructs balances from zero via the transaction log alone, so a
-- ledger with money that didn't come from a logged transaction could
-- never match it. 'genTx' already skips a withdrawal\/transfer pick
-- against a currently-empty account rather than failing, so starting
-- from zero here doesn't need any special-casing.
initialLedger :: Ledger
initialLedger = Map.fromList [(a, zeroBalance) | a <- testAccounts]

totalBalance :: Ledger -> Integer
totalBalance = sum . map balanceValue . Map.elems

-- | Generate one transaction that is guaranteed valid against the given
-- ledger state (amounts are chosen within the actual current balance),
-- or 'Nothing' if the chosen account currently has nothing to
-- withdraw/transfer — the caller just skips that step rather than
-- retrying indefinitely.
genTx :: Ledger -> Gen (Maybe Transaction)
genTx ledger = do
  kindPick <- choose (0 :: Int, 2)
  case kindPick of
    0 -> do
      to <- elements testAccounts
      amt <- choose (1, 50000)
      pure (Deposit to <$> either (const Nothing) Just (mkCents amt))
    1 -> do
      from <- elements testAccounts
      let bal = balanceValue (Map.findWithDefault zeroBalance from ledger)
      if bal <= 0
        then pure Nothing
        else do
          amt <- choose (1, bal)
          pure (Withdrawal from <$> either (const Nothing) Just (mkCents amt))
    _ -> do
      from <- elements testAccounts
      to <- elements (filter (/= from) testAccounts)
      let bal = balanceValue (Map.findWithDefault zeroBalance from ledger)
      if bal <= 0
        then pure Nothing
        else do
          amt <- choose (1, bal)
          pure $ do
            c <- either (const Nothing) Just (mkCents amt)
            order <- either (const Nothing) Just (mkLockOrder from to)
            Just (Transfer order c)

-- | Generate up to @n@ valid transactions in sequence, threading the
-- ledger through so every generated transaction is valid against the
-- state left by the ones before it. Returns the transactions actually
-- generated (may be shorter than @n@) and the resulting ledger.
genValidSequence :: Ledger -> Int -> Gen ([Transaction], Ledger)
genValidSequence ledger 0 = pure ([], ledger)
genValidSequence ledger n = do
  mTx <- genTx ledger
  case mTx of
    Nothing -> genValidSequence ledger (n - 1)
    Just tx -> case applyTx ledger tx of
      Left _ -> genValidSequence ledger (n - 1) -- shouldn't happen by construction
      Right (ledger', _) -> do
        (rest, finalLedger) <- genValidSequence ledger' (n - 1)
        pure (tx : rest, finalLedger)

-- | A placeholder timestamp/idempotency-key/id/kind/amount for
-- synthetic 'LedgerEntry' values built purely to exercise 'replay' —
-- none of these fields are read by 'replay', which only looks at
-- 'entryFrom'\/'entryTo' and their balance-after fields.
dummyTime :: UTCTime
dummyTime = UTCTime (fromGregorian 2026 1 1) (secondsToDiffTime 0)

dummyIdemKey :: IdempotencyKey
dummyIdemKey = IdempotencyKey UUID.nil

-- | Fold a transaction sequence through 'applyTx', recording a
-- synthetic 'LedgerEntry' at each step the way "LambdaLedger.Db" would
-- persist one — so this list is exactly the shape 'replay' expects.
toEntries :: Ledger -> [Transaction] -> [LedgerEntry]
toEntries ledger0 = go ledger0 (0 :: Int64)
  where
    go _ _ [] = []
    go ledger n (tx : rest) = case applyTx ledger tx of
      Left _ -> [] -- unreachable for a genValidSequence-produced list
      Right (ledger', (mFromBal, mToBal)) ->
        entryFor n tx mFromBal mToBal : go ledger' (n + 1) rest

    entryFor n tx mFromBal mToBal =
      let (mFrom, mTo, amt, kind) = describeTx tx
       in LedgerEntry
            { entryId = n
            , entryIdemKey = dummyIdemKey
            , entryKind = kind
            , entryFrom = mFrom
            , entryTo = mTo
            , entryAmount = amt
            , entryFromBalanceAfter = mFromBal
            , entryToBalanceAfter = mToBal
            , entryCreatedAt = dummyTime
            }

    describeTx (Deposit acctTo amt) = (Nothing, Just acctTo, amt, TxDeposit)
    describeTx (Withdrawal acctFrom amt) = (Just acctFrom, Nothing, amt, TxWithdrawal)
    describeTx (Transfer order amt) =
      (Just (transferFrom order), Just (transferTo order), amt, TxTransfer)

spec :: Spec
spec = describe "LambdaLedger.Model properties" $ do
  it "conserves total balance across any valid sequence, net of external deposits/withdrawals" $
    property $
      forAll (genValidSequence initialLedger 20) $ \(txs, finalLedger) ->
        let deposited = sum [centsValue amt | Deposit _ amt <- txs]
            withdrawn = sum [centsValue amt | Withdrawal _ amt <- txs]
         in totalBalance finalLedger === totalBalance initialLedger + deposited - withdrawn

  it "never produces a negative balance for any account, for any valid sequence" $
    property $
      forAll (genValidSequence initialLedger 20) $ \(_, finalLedger) ->
        all (\b -> balanceValue b >= 0) (Map.elems finalLedger)

  it "mkCents accepts exactly the strictly positive integers" $
    property $ \n -> (n > (0 :: Integer)) === isRight (mkCents n)

  it "mkBalance accepts exactly the non-negative integers" $
    property $ \n -> (n >= (0 :: Integer)) === isRight (mkBalance n)

  it "mkLockOrder rejects self-transfers and otherwise always orders ascending" $
    property $ \(a :: Int64) (b :: Int64) ->
      let ai = AccountId a
          bi = AccountId b
       in if a == b
            then isLeft (mkLockOrder ai bi)
            else case mkLockOrder ai bi of
              Right lo -> lowAcct lo < highAcct lo
              Left _ -> False

  it "replay reconstructs the same final balances applyTx computed directly" $
    property $
      forAll (genValidSequence initialLedger 15) $ \(txs, finalLedger) ->
        let entries = toEntries initialLedger txs
         in replay testAccounts entries === finalLedger
