# lambdaledger

**A double-entry ledger REST API in typed Haskell: illegal states made unrepresentable, optimistic concurrency proven under real contention, and a pure model that doubles as both the QuickCheck oracle and the proof that the database never silently diverged from what its own transaction log says happened.**

[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](LICENSE)
[![Haskell](https://img.shields.io/badge/haskell-GHC%209.6-5e5086?logo=haskell)](lambdaledger.cabal)

## Why

A ledger is one of the few backend problems where "it compiles and the happy path works" isn't the bar — money has to conserve exactly, every time, including when dozens of concurrent requests are racing to update the same two accounts. This project is a companion piece to [ferroledger](https://github.com/rajanshxrma/ferroledger) (the same design in async Rust/Axum) built specifically to answer a different question: what does this design look like when the *type system*, not just the database, is doing the work of making illegal states hard to construct?

Both projects share the exact same domain rules — optimistic concurrency control with ascending-id lock ordering, idempotency keys, an append-only transaction log enforced at the database level — but lambdaledger pushes more of that enforcement into types that make the wrong thing not just checked, but unrepresentable:

- `Cents` and `Balance` are distinct newtypes with hidden constructors — there is no `Cents` value that means zero or negative, and no `Balance` value that means negative, because the smart constructors (`mkCents`, `mkBalance`) reject those at the boundary. Nothing downstream has to re-check.
- `LockOrder` is the type that actually matters here: the only way to get one is `mkLockOrder`, which sorts a pair of account ids into ascending order and rejects a self-transfer. Every place that writes a transfer's two account updates takes a `LockOrder`, not two loose `AccountId`s — so writing them out of order, the exact bug class that causes deadlocks under concurrent transfers, is a compile error, not a code-review catch.

## Design decision: `postgresql-simple`, not `Persistent`

The original plan called for Persistent. It got overridden deliberately: the core of this project *is* a raw-SQL compare-and-swap and database-level append-only triggers, and Persistent's entity Template Haskell would force nullable-field records mirroring the Postgres schema — exactly the runtime-`CHECK`-constraint design this project exists to transcend with types. `postgresql-simple` matches ferroledger's own raw-SQL approach honestly, and it compiles a lot faster, which mattered for a single-session build. Servant stayed in, both for the type-level API specification and because it's the more broadly recognized keyword.

## Architecture

```mermaid
flowchart TD
    Client[Client] -->|HTTP| Servant[Servant handlers]
    Servant --> Occ[Occ.applyTransaction]
    Occ --> Fast{Idempotency key\nseen before?}
    Fast -->|yes| Return[Return existing entry]
    Fast -->|no| Begin[BEGIN]
    Begin --> Read[Read touched account(s)\nascending id, no row lock]
    Read --> Model[Model.applyTx\npure, computes new balances]
    Model -->|domain error| RollbackFatal[ROLLBACK\nmap to 4xx]
    Model -->|ok| Cas[CAS UPDATE ... WHERE version = expected]
    Cas -->|any row unaffected| RollbackRetry[ROLLBACK\nretry with backoff]
    RollbackRetry --> Read
    Cas -->|all succeeded| Insert[INSERT transaction\nON CONFLICT idempotency_key DO NOTHING]
    Insert -->|no row returned| RollbackDup[ROLLBACK\nfetch + return existing entry]
    Insert -->|row returned| Commit[COMMIT]
    Commit --> Response[HTTP response]
```

Every transfer's two account rows are read and written in **ascending `id` order**, enforced by the `LockOrder` type rather than left as a convention — see [Why](#why).

## Domain model

Money is `Integer` cents throughout — never a floating-point type — mirrored by an `Integer`-backed `balance_cents BIGINT` column with the same non-negativity `CHECK` Postgres enforces as defense-in-depth behind the `Balance` newtype:

```sql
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
```

(`idempotency_key` is `TEXT`, not Postgres's native `uuid` type — a deliberate choice so marshaling only ever goes through `postgresql-simple`'s well-supported `Text` instances, with no custom `FromField`/`ToField` orphan instances and no risk of a type-OID mismatch.)

**Append-only, enforced, not conventional:** triggers reject any `UPDATE` or `DELETE` on `transactions` outright.

## Optimistic concurrency + idempotency

Every write runs inside one Postgres transaction. The touched account(s) are read with a plain `SELECT` — no `FOR UPDATE`, because optimistic concurrency means no row lock is taken up front, only a targeted compare-and-swap at write time: `UPDATE accounts SET balance_cents = ?, version = version + 1 WHERE id = ? AND version = ?`. If that affects zero rows, someone else won the race; the whole transaction rolls back and the attempt retries with backoff (up to 5 attempts).

Idempotency is handled by the insert itself: `INSERT INTO transactions (...) VALUES (...) ON CONFLICT (idempotency_key) DO NOTHING RETURNING ...`. No row returned means this exact request already succeeded — the tentative balance updates for *this* attempt are rolled back, and the caller gets back the entry that actually got recorded. There's no separate check-then-insert step that could race; the `UNIQUE` constraint is what actually prevents double-application.

## The proof: replay

`Model.hs` is the pure arithmetic — no IO, no Postgres, nothing — and it's used in two places that would otherwise risk quietly disagreeing about what a transaction means: the live CAS path calls into it to compute new balances, and the integration test's heaviest check folds the *entire* transaction log back through it (`replay`) and asserts the reconstructed balances match the database's materialized `balance_cents` exactly, for every account, after 40 concurrent workers fired 600 transactions at 8 shared accounts. That's the single most load-bearing test in the project — not "did the total come out right," but "does independently replaying the log from scratch reconstruct precisely what's on disk."

## Tests

- **`PropSpec`** — QuickCheck properties against the pure model: total-balance conservation net of external deposits/withdrawals, no account ever goes negative, the smart constructors accept exactly the values they should, `LockOrder` is always ascending, and `replay` reconstructs exactly what a direct fold computes.
- **`IntegrationSpec`** — against a real Postgres: the concurrent-contention replay proof described above, a duplicate-idempotency-key resubmission that proves the second call doesn't double-apply, and a direct assertion that the append-only triggers actually reject `UPDATE`/`DELETE`.

## Running it

```bash
docker-compose up db    # start Postgres
docker-compose run test # run both test suites against it
docker-compose up api   # start the API on :8080
```

```bash
curl -X POST localhost:8080/accounts -d '{"name":"alice"}'
curl -X POST localhost:8080/accounts -d '{"name":"bob"}'
curl -X POST localhost:8080/transactions -d '{
  "idempotency_key": "9b1deb4d-3b7d-4bad-9bdd-2b0d7b3dcb6d",
  "kind": "transfer",
  "from_account_id": 1,
  "to_account_id": 2,
  "amount_cents": 500
}'
curl localhost:8080/accounts/1/transactions
```

## Scope

**In:** `POST /accounts`, `GET /accounts/:id`, `POST /transactions`, `GET /accounts/:id/transactions`, `GET /healthz`; deposits, withdrawals, transfers; OCC with retry+backoff; idempotency; append-only log; QuickCheck + Postgres integration tests.

**Deliberately out**, matching ferroledger's own ceiling plus a couple of single-session simplifications: authentication, multi-currency, pagination, account closure, migration tooling beyond one `init.sql`, metrics/observability, and distinguishing a "new" vs. "duplicate" transaction submission in the HTTP response — `Occ.applyTransaction` already computes that `Bool` internally (it's how the integration test proves resubmission doesn't double-apply), but the API handler currently discards it and always responds `200` with the entry; a fuller version would surface it as `201`/`200` or a body field. `GET /accounts/:id` also omits the account name to keep that endpoint to a single query.
