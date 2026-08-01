-- LambdaLedger schema.
--
-- Mirrors ferroledger's schema shape deliberately: integer minor-unit
-- accounting (never floating point), an optimistic-concurrency
-- `version` column, and an append-only transaction log enforced by
-- triggers rather than left as an application-level convention. The
-- Haskell type system (see LambdaLedger.Types) makes most of these
-- invariants unrepresentable before a value ever reaches SQL; the CHECK
-- constraints and triggers below are deliberate defense-in-depth, not
-- the primary line of defense.

CREATE TABLE accounts (
    id            BIGSERIAL PRIMARY KEY,
    name          TEXT NOT NULL UNIQUE,
    balance_cents BIGINT NOT NULL DEFAULT 0 CHECK (balance_cents >= 0),
    version       BIGINT NOT NULL DEFAULT 0,
    created_at    TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE TABLE transactions (
    id                          BIGSERIAL PRIMARY KEY,
    idempotency_key             TEXT NOT NULL UNIQUE,
    kind                        TEXT NOT NULL CHECK (kind IN ('deposit', 'withdrawal', 'transfer')),
    from_account_id             BIGINT REFERENCES accounts(id),
    to_account_id               BIGINT REFERENCES accounts(id),
    amount_cents                BIGINT NOT NULL CHECK (amount_cents > 0),
    from_account_balance_after  BIGINT,
    to_account_balance_after    BIGINT,
    created_at                  TIMESTAMPTZ NOT NULL DEFAULT now(),
    CHECK (
        (kind = 'deposit'    AND from_account_id IS NULL     AND to_account_id IS NOT NULL) OR
        (kind = 'withdrawal' AND from_account_id IS NOT NULL AND to_account_id IS NULL)     OR
        (kind = 'transfer'   AND from_account_id IS NOT NULL AND to_account_id IS NOT NULL)
    )
);

CREATE INDEX transactions_from_account_id_idx ON transactions (from_account_id, id);
CREATE INDEX transactions_to_account_id_idx ON transactions (to_account_id, id);

-- Enforced, not just conventional: reject any attempt to mutate the
-- append-only log.
CREATE OR REPLACE FUNCTION reject_transaction_mutation() RETURNS TRIGGER AS $$
BEGIN
    RAISE EXCEPTION 'transactions is append-only: % not permitted', TG_OP;
END;
$$ LANGUAGE plpgsql;

CREATE TRIGGER transactions_no_update BEFORE UPDATE ON transactions
    FOR EACH ROW EXECUTE FUNCTION reject_transaction_mutation();
CREATE TRIGGER transactions_no_delete BEFORE DELETE ON transactions
    FOR EACH ROW EXECUTE FUNCTION reject_transaction_mutation();
