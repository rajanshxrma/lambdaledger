{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Core domain types for LambdaLedger.
--
-- The central design idea: illegal ledger states should be hard to
-- construct, not merely checked at runtime. Raw constructors for 'Cents',
-- 'Balance', and 'LockOrder' are never exported — only smart constructors
-- that enforce their invariants. In particular, 'LockOrder' always holds a
-- transfer's two accounts in ascending-id order, which is the
-- deadlock-avoidance property ferroledger enforces by convention in its
-- Rust code. The write loop in "LambdaLedger.Occ" doesn't use that order
-- yet: it updates the payer first, then the payee.
module LambdaLedger.Types
  ( -- * Identifiers
    AccountId (..)
  , IdempotencyKey (..)

    -- * Money, with enforced invariants
  , Cents
  , mkCents
  , centsValue
  , Balance
  , mkBalance
  , balanceValue
  , zeroBalance
  , applyDelta

    -- * Deadlock-safe transfer ordering
  , Direction (..)
  , LockOrder
  , mkLockOrder
  , lowAcct
  , highAcct
  , direction
  , transferFrom
  , transferTo

    -- * Transactions
  , TxKind (..)
  , Transaction (..)
  , LedgerEntry (..)

    -- * Errors
  , LedgerError (..)
  ) where

import Data.Aeson
import Data.Int (Int64)
import Data.Text (Text)
import Data.Time (UTCTime)
import Data.UUID (UUID)
import qualified Data.UUID as UUID

-- | An account's primary key. Ordering matters: it is what 'mkLockOrder'
-- uses to decide which side of a transfer is locked first.
newtype AccountId = AccountId Int64
  deriving stock (Eq, Ord, Show)

instance ToJSON AccountId where
  toJSON (AccountId i) = toJSON i

instance FromJSON AccountId where
  parseJSON v = AccountId <$> parseJSON v

-- | The idempotency key a client supplies with every mutating request.
-- Replaying the same key returns the original result instead of
-- double-applying the operation.
newtype IdempotencyKey = IdempotencyKey UUID
  deriving stock (Eq, Ord, Show)

-- | Converted through 'Text' explicitly rather than relying on 'aeson'
-- having a 'UUID' instance out of the box (it doesn't depend on the
-- @uuid@ package, so it has none) — same reasoning as the Postgres
-- marshaling in "LambdaLedger.Db".
instance ToJSON IdempotencyKey where
  toJSON (IdempotencyKey u) = toJSON (UUID.toText u)

instance FromJSON IdempotencyKey where
  parseJSON v = do
    t <- parseJSON v
    case UUID.fromText t of
      Just u -> pure (IdempotencyKey u)
      Nothing -> fail "idempotency_key must be a valid UUID"

-- | A strictly positive amount of money, in integer cents. There is no
-- 'Cents' value that means zero or negative — 'mkCents' rejects those at
-- the boundary, so every function that takes a 'Cents' can assume it is a
-- real, positive amount without re-checking.
newtype Cents = Cents Integer
  deriving stock (Eq, Ord, Show)

mkCents :: Integer -> Either LedgerError Cents
mkCents n
  | n <= 0    = Left (InvalidAmount n)
  | otherwise = Right (Cents n)

centsValue :: Cents -> Integer
centsValue (Cents n) = n

instance ToJSON Cents where
  toJSON (Cents n) = toJSON n

-- | An account balance: integer cents, never negative. Distinct from
-- 'Cents' deliberately — a balance and an amount are not interchangeable
-- even though both are "money", and keeping them as separate types means
-- you cannot accidentally pass a balance where an amount was meant, or
-- vice versa.
newtype Balance = Balance Integer
  deriving stock (Eq, Ord, Show)

mkBalance :: Integer -> Either LedgerError Balance
mkBalance n
  | n < 0     = Left (NegativeBalance n)
  | otherwise = Right (Balance n)

balanceValue :: Balance -> Integer
balanceValue (Balance n) = n

zeroBalance :: Balance
zeroBalance = Balance 0

instance ToJSON Balance where
  toJSON (Balance n) = toJSON n

-- | Apply a signed delta (positive = credit, negative = debit) to a
-- balance, rejecting the result if it would go negative.
applyDelta :: Integer -> Balance -> Either LedgerError Balance
applyDelta delta (Balance n) = mkBalance (n + delta)

-- | Which side of an ordered pair a lock order started from — kept purely
-- for bookkeeping, so the payer and payee can be recovered from the
-- sorted pair.
data Direction = LowToHigh | HighToLow
  deriving stock (Eq, Show)

-- | Two distinct account ids, always exposed in ascending-id order. The
-- only way to build one is 'mkLockOrder', which sorts the pair and
-- rejects a self-transfer — so any code that pattern-matches on
-- 'lowAcct'/'highAcct' is structurally guaranteed to update accounts in
-- an order that can never deadlock against a concurrent transfer between
-- the same two accounts run in the opposite direction.
data LockOrder = LockOrder
  { lowAcct   :: AccountId
  , highAcct  :: AccountId
  , direction :: Direction
  }
  deriving stock (Eq, Show)

mkLockOrder :: AccountId -> AccountId -> Either LedgerError LockOrder
mkLockOrder a b
  | a == b    = Left (SelfTransfer a)
  | a < b     = Right (LockOrder a b LowToHigh)
  | otherwise = Right (LockOrder b a HighToLow)

-- | The paying account, recovered from a 'LockOrder'. Lock *order* (low
-- id first) and transfer *direction* (who pays whom) are independent —
-- 'Direction' is what lets us recover the latter after 'mkLockOrder' has
-- canonicalized the former.
transferFrom :: LockOrder -> AccountId
transferFrom lo = case direction lo of
  LowToHigh -> lowAcct lo
  HighToLow -> highAcct lo

-- | The receiving account, recovered from a 'LockOrder'. See 'transferFrom'.
transferTo :: LockOrder -> AccountId
transferTo lo = case direction lo of
  LowToHigh -> highAcct lo
  HighToLow -> lowAcct lo

-- | The three shapes a mutating request can take. Because each
-- constructor only carries the fields that are actually meaningful for
-- that kind of transaction, a 'Deposit' cannot structurally have a
-- "from" account, and a 'Transfer' cannot structurally omit either side
-- — there is no nullable field standing in for an invariant the type
-- system can express directly.
data Transaction
  = Deposit
      { depositTo     :: AccountId
      , depositAmount :: Cents
      }
  | Withdrawal
      { withdrawFrom   :: AccountId
      , withdrawAmount :: Cents
      }
  | Transfer
      { transferOrder  :: LockOrder
      , transferAmount :: Cents
      }
  deriving stock (Eq, Show)

data TxKind = TxDeposit | TxWithdrawal | TxTransfer
  deriving stock (Eq, Show)

instance ToJSON TxKind where
  toJSON TxDeposit    = "deposit"
  toJSON TxWithdrawal = "withdrawal"
  toJSON TxTransfer   = "transfer"

-- | A transaction as it exists once committed to the append-only log —
-- distinct from 'Transaction' (the request shape) because a stored entry
-- also carries its assigned id, the idempotency key it was recorded
-- under, and the post-transaction balance snapshots used to prove replay
-- never diverges from the materialized view.
data LedgerEntry = LedgerEntry
  { entryId               :: Int64
  , entryIdemKey          :: IdempotencyKey
  , entryKind             :: TxKind
  , entryFrom             :: Maybe AccountId
  , entryTo               :: Maybe AccountId
  , entryAmount           :: Cents
  , entryFromBalanceAfter :: Maybe Balance
  , entryToBalanceAfter   :: Maybe Balance
  , entryCreatedAt        :: UTCTime
  }
  deriving stock (Eq, Show)

instance ToJSON LedgerEntry where
  toJSON e =
    object
      [ "id" .= entryId e
      , "idempotency_key" .= entryIdemKey e
      , "kind" .= entryKind e
      , "from_account_id" .= entryFrom e
      , "to_account_id" .= entryTo e
      , "amount_cents" .= entryAmount e
      , "from_balance_after" .= entryFromBalanceAfter e
      , "to_balance_after" .= entryToBalanceAfter e
      , "created_at" .= entryCreatedAt e
      ]

data LedgerError
  = InvalidAmount Integer
  | NegativeBalance Integer
  | SelfTransfer AccountId
  | AccountNotFound AccountId
  | InsufficientFunds AccountId
  | VersionConflictExhausted
  | AccountNameTaken Text
  deriving stock (Eq, Show)
