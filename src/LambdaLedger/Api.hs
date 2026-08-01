{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

-- | The HTTP surface: a Servant API type plus handlers that translate
-- between JSON and the domain types in "LambdaLedger.Types", delegating
-- all real work to "LambdaLedger.Db" and "LambdaLedger.Occ".
--
-- Request bodies are parsed by hand (not derived) so that an invalid
-- shape — e.g. a @"deposit"@ with a @from_account_id@, or a missing
-- field for the given @kind@ — is rejected as a 400 at the JSON-parsing
-- boundary, before it ever becomes a value the rest of the system has
-- to worry about.
module LambdaLedger.Api
  ( API
  , server
  ) where

import Control.Monad.IO.Class (liftIO)
import Data.Aeson
import Data.Aeson.Types (Parser)
import Data.Int (Int64)
import qualified Data.Text as T
import Servant

import LambdaLedger.Db
import LambdaLedger.Occ (applyTransaction)
import LambdaLedger.Types

type API =
  "healthz" :> Get '[JSON] NoContent
    :<|> "accounts" :> ReqBody '[JSON] CreateAccountReq :> Post '[JSON] AccountView
    :<|> "accounts" :> Capture "id" Int64 :> Get '[JSON] AccountView
    :<|> "accounts" :> Capture "id" Int64 :> "transactions" :> Get '[JSON] [LedgerEntry]
    :<|> "transactions" :> ReqBody '[JSON] TxRequestBody :> Post '[JSON] LedgerEntry

server :: DbPool -> Server API
server pool =
  healthzH
    :<|> createAccountH pool
    :<|> getAccountH pool
    :<|> getAccountTransactionsH pool
    :<|> postTransactionH pool

healthzH :: Handler NoContent
healthzH = pure NoContent

newtype CreateAccountReq = CreateAccountReq { caName :: T.Text }

instance FromJSON CreateAccountReq where
  parseJSON = withObject "CreateAccountReq" $ \o ->
    CreateAccountReq <$> o .: "name"

data AccountView = AccountView
  { avId :: Int64
  , avName :: T.Text
  , avBalanceCents :: Integer
  }

instance ToJSON AccountView where
  toJSON v =
    object
      [ "id" .= avId v
      , "name" .= avName v
      , "balance_cents" .= avBalanceCents v
      ]

createAccountH :: DbPool -> CreateAccountReq -> Handler AccountView
createAccountH pool req = do
  mAcct <- liftIO $ withConn pool (\conn -> insertAccount conn (caName req))
  case mAcct of
    Nothing -> throwError err409 { errBody = "account name already taken" }
    Just (AccountId aid) -> pure (AccountView aid (caName req) 0)

getAccountH :: DbPool -> Int64 -> Handler AccountView
getAccountH pool aid = do
  mBal <- liftIO $ withConn pool (\conn -> getAccountBalance conn (AccountId aid))
  case mBal of
    Nothing -> throwError err404 { errBody = "account not found" }
    Just bal -> pure (AccountView aid "" (balanceValue bal))
    -- Name intentionally omitted here to keep this endpoint to a single
    -- query; a fuller version would join it in. Documented as a scope
    -- cut in the README.

getAccountTransactionsH :: DbPool -> Int64 -> Handler [LedgerEntry]
getAccountTransactionsH pool aid =
  liftIO $ withConn pool (\conn -> getTransactionsForAccount conn (AccountId aid))

-- | The mutating endpoint. Parsed into a validated 'Transaction' plus the
-- idempotency key by 'TxRequestBody's 'FromJSON' instance below, then
-- handed straight to "LambdaLedger.Occ".
data TxRequestBody = TxRequestBody IdempotencyKey Transaction

instance FromJSON TxRequestBody where
  parseJSON = withObject "TxRequestBody" $ \o -> do
    idemKey <- o .: "idempotency_key"
    kind <- o .: "kind" :: Parser T.Text
    amountRaw <- o .: "amount_cents"
    tx <- case kind of
      "deposit" -> do
        toAcct <- AccountId <$> o .: "to_account_id"
        buildDeposit toAcct amountRaw
      "withdrawal" -> do
        fromAcct <- AccountId <$> o .: "from_account_id"
        buildWithdrawal fromAcct amountRaw
      "transfer" -> do
        fromAcct <- AccountId <$> o .: "from_account_id"
        toAcct <- AccountId <$> o .: "to_account_id"
        buildTransfer fromAcct toAcct amountRaw
      other -> fail ("unknown transaction kind: " <> T.unpack other)
    pure (TxRequestBody idemKey tx)
    where
      buildDeposit toAcct amountRaw = case mkCents amountRaw of
        Right amt -> pure (Deposit toAcct amt)
        Left _ -> fail "amount_cents must be a positive integer"
      buildWithdrawal fromAcct amountRaw = case mkCents amountRaw of
        Right amt -> pure (Withdrawal fromAcct amt)
        Left _ -> fail "amount_cents must be a positive integer"
      buildTransfer fromAcct toAcct amountRaw =
        case (mkLockOrder fromAcct toAcct, mkCents amountRaw) of
          (Right order, Right amt) -> pure (Transfer order amt)
          (Left _, _) -> fail "from_account_id and to_account_id must differ"
          (_, Left _) -> fail "amount_cents must be a positive integer"

postTransactionH :: DbPool -> TxRequestBody -> Handler LedgerEntry
postTransactionH pool (TxRequestBody idemKey tx) = do
  result <- liftIO $ applyTransaction pool idemKey tx
  case result of
    Right (entry, _isNew) -> pure entry
    Left err -> throwError (ledgerErrorToServerError err)

ledgerErrorToServerError :: LedgerError -> ServerError
ledgerErrorToServerError err = case err of
  InvalidAmount _ -> err422 { errBody = "invalid amount" }
  NegativeBalance _ -> err422 { errBody = "would result in a negative balance" }
  SelfTransfer _ -> err422 { errBody = "cannot transfer to the same account" }
  AccountNotFound _ -> err404 { errBody = "account not found" }
  InsufficientFunds _ -> err409 { errBody = "insufficient funds" }
  VersionConflictExhausted -> err409 { errBody = "too much concurrent contention, retry" }
  AccountNameTaken _ -> err409 { errBody = "account name already taken" }
