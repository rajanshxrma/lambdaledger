{-# LANGUAGE OverloadedStrings #-}

-- | Low-level Postgres access. Every function here works with plain
-- 'Int64'\/'Integer'\/'UUID' at the SQL boundary and converts to\/from
-- the domain newtypes explicitly — deliberately, so 'LambdaLedger.Types'
-- itself never has to depend on @postgresql-simple@.
module LambdaLedger.Db
  ( -- * Pool
    DbPool
  , mkPool
  , withConn

    -- * Accounts
  , insertAccount
  , getAccountBalance
  , getAccountForUpdate
  , casUpdateBalance
  , listAccountIds

    -- * Transactions
  , insertTransactionIfNew
  , getTransactionByIdemKey
  , getTransactionsForAccount
  , getAllTransactionsOrdered
  ) where

import Control.Exception (SomeException, try)
import Data.ByteString (ByteString)
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Pool (Pool, defaultPoolConfig, newPool, withResource)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import qualified Data.UUID as UUID
import Database.PostgreSQL.Simple

import LambdaLedger.Types

-- | Idempotency keys are stored as plain TEXT (not Postgres's native
-- @uuid@ type) so that marshaling only ever goes through the
-- unambiguous, well-supported 'Text' instances postgresql-simple ships
-- out of the box — no custom FromField\/ToField instances, no risk of
-- an OID mismatch against a column type the library doesn't natively
-- recognize.
idemKeyToText :: IdempotencyKey -> Text
idemKeyToText (IdempotencyKey u) = UUID.toText u

textToIdemKey :: Text -> IdempotencyKey
textToIdemKey t =
  IdempotencyKey (fromMaybe (error ("corrupt idempotency_key in database: " <> T.unpack t)) (UUID.fromText t))

type DbPool = Pool Connection

mkPool :: ByteString -> IO DbPool
mkPool connStr =
  newPool (defaultPoolConfig (connectPostgreSQL connStr) close 30 8)

withConn :: DbPool -> (Connection -> IO a) -> IO a
withConn = withResource

-- | Create an account, starting at a zero balance. 'Nothing' if the name
-- is already taken (unique-violation caught, not re-thrown).
insertAccount :: Connection -> Text -> IO (Maybe AccountId)
insertAccount conn name = do
  result <-
    try
      ( query
          conn
          "INSERT INTO accounts (name) VALUES (?) RETURNING id"
          (Only name)
      ) :: IO (Either SomeException [Only Int64])
  case result of
    Left _ -> pure Nothing
    Right [Only i] -> pure (Just (AccountId i))
    Right _ -> pure Nothing

getAccountBalance :: Connection -> AccountId -> IO (Maybe Balance)
getAccountBalance conn (AccountId aid) = do
  rows <-
    query conn "SELECT balance_cents FROM accounts WHERE id = ?" (Only aid) ::
      IO [Only Integer]
  case rows of
    [Only n] -> pure (either (const Nothing) Just (mkBalance n))
    _ -> pure Nothing

-- | Read an account's current balance and version, meant to be called
-- inside an open transaction right before a CAS update. Deliberately a
-- plain @SELECT@ with no @FOR UPDATE@ — optimistic concurrency means we
-- never take a row lock up front, only a targeted compare-and-swap at
-- write time.
getAccountForUpdate :: Connection -> AccountId -> IO (Maybe (Balance, Int64))
getAccountForUpdate conn (AccountId aid) = do
  rows <-
    query
      conn
      "SELECT balance_cents, version FROM accounts WHERE id = ?"
      (Only aid) ::
      IO [(Integer, Int64)]
  case rows of
    [(bal, ver)] -> pure $ either (const Nothing) (\b -> Just (b, ver)) (mkBalance bal)
    _ -> pure Nothing

-- | The compare-and-swap write. Returns 'True' iff exactly one row was
-- updated, i.e. the version we read is still current. A 'False' result
-- means someone else updated this account concurrently — the caller's
-- job (see "LambdaLedger.Occ") is to roll back and retry the whole
-- attempt, not to interpret this as an error.
casUpdateBalance :: Connection -> AccountId -> Int64 -> Balance -> IO Bool
casUpdateBalance conn (AccountId aid) expectedVersion newBal = do
  n <-
    execute
      conn
      "UPDATE accounts SET balance_cents = ?, version = version + 1 \
      \WHERE id = ? AND version = ?"
      (balanceValue newBal, aid, expectedVersion)
  pure (n == 1)

listAccountIds :: Connection -> IO [AccountId]
listAccountIds conn = do
  rows <- query_ conn "SELECT id FROM accounts ORDER BY id" :: IO [Only Int64]
  pure [AccountId i | Only i <- rows]

-- | Insert a transaction row, but only if this idempotency key hasn't
-- been recorded before (@ON CONFLICT DO NOTHING@). Returns 'Nothing' if
-- the key already existed — the caller is expected to already be inside
-- a Postgres transaction it can roll back in that case, since any
-- balance updates it tentatively made for this attempt need to be
-- undone too.
insertTransactionIfNew
  :: Connection
  -> IdempotencyKey
  -> TxKind
  -> Maybe AccountId
  -> Maybe AccountId
  -> Cents
  -> Maybe Balance
  -> Maybe Balance
  -> IO (Maybe LedgerEntry)
insertTransactionIfNew conn idemKey kind mFrom mTo amt mFromBal mToBal = do
  rows <-
    query
      conn
      "INSERT INTO transactions \
      \  (idempotency_key, kind, from_account_id, to_account_id, amount_cents, \
      \   from_account_balance_after, to_account_balance_after) \
      \VALUES (?, ?, ?, ?, ?, ?, ?) \
      \ON CONFLICT (idempotency_key) DO NOTHING \
      \RETURNING id, idempotency_key, kind, from_account_id, to_account_id, \
      \          amount_cents, from_account_balance_after, to_account_balance_after, created_at"
      ( idemKeyToText idemKey
      , kindText kind
      , unAcct <$> mFrom
      , unAcct <$> mTo
      , centsValue amt
      , balanceValue <$> mFromBal
      , balanceValue <$> mToBal
      )
  pure $ case rows of
    [row] -> Just (rowToEntry row)
    _ -> Nothing

getTransactionByIdemKey :: Connection -> IdempotencyKey -> IO (Maybe LedgerEntry)
getTransactionByIdemKey conn idemKey = do
  rows <-
    query
      conn
      ( baseTxSelect <> " WHERE idempotency_key = ?" )
      (Only (idemKeyToText idemKey))
  pure $ case rows of
    [row] -> Just (rowToEntry row)
    _ -> Nothing

getTransactionsForAccount :: Connection -> AccountId -> IO [LedgerEntry]
getTransactionsForAccount conn (AccountId aid) = do
  rows <-
    query
      conn
      ( baseTxSelect
          <> " WHERE from_account_id = ? OR to_account_id = ? ORDER BY id"
      )
      (aid, aid)
  pure (map rowToEntry rows)

-- | Every transaction ever recorded, oldest first — used by the
-- integration test's replay-and-prove-no-divergence check.
getAllTransactionsOrdered :: Connection -> IO [LedgerEntry]
getAllTransactionsOrdered conn = do
  rows <- query_ conn (baseTxSelect <> " ORDER BY id")
  pure (map rowToEntry rows)

baseTxSelect :: Query
baseTxSelect =
  "SELECT id, idempotency_key, kind, from_account_id, to_account_id, \
  \       amount_cents, from_account_balance_after, to_account_balance_after, created_at \
  \FROM transactions"

type TxRow =
  ( Int64
  , Text
  , Text
  , Maybe Int64
  , Maybe Int64
  , Integer
  , Maybe Integer
  , Maybe Integer
  , UTCTime
  )

unAcct :: AccountId -> Int64
unAcct (AccountId i) = i

kindText :: TxKind -> Text
kindText TxDeposit    = "deposit"
kindText TxWithdrawal = "withdrawal"
kindText TxTransfer   = "transfer"

textKind :: Text -> TxKind
textKind "deposit"    = TxDeposit
textKind "withdrawal" = TxWithdrawal
textKind "transfer"   = TxTransfer
textKind other        = error ("unknown transaction kind in database: " <> show other)

rowToEntry :: TxRow -> LedgerEntry
rowToEntry (tid, idemKeyText, kind, mFrom, mTo, amt, mFromBal, mToBal, ts) =
  LedgerEntry
    { entryId = tid
    , entryIdemKey = textToIdemKey idemKeyText
    , entryKind = textKind kind
    , entryFrom = AccountId <$> mFrom
    , entryTo = AccountId <$> mTo
    , entryAmount = either (error "corrupt amount_cents in database") id (mkCents amt)
    , entryFromBalanceAfter =
        either (const Nothing) Just . mkBalance =<< mFromBal
    , entryToBalanceAfter =
        either (const Nothing) Just . mkBalance =<< mToBal
    , entryCreatedAt = ts
    }
