# Database Access (FireDAC)

Part of the `delphi` skill ([`../SKILL.md`](../SKILL.md)); read on demand.

### 13.0 Architecture — data module only

All DB access
lives in a **data module** (`*.DM.pas`); the `.dpr` and forms hold **no** DB or business
code.

- The `TFDConnection` sits **on the data module's DFM** with a **runnable design-time
  configuration**, so the module can be opened and exercised in the IDE designer.
- `ConnectedStoredUsage = []` — the active/connected state is **never persisted** to the
  DFM (a module saved while connected must not auto-connect at load time).
- Environment-specific values (DB path/server, credentials) are **injected at runtime via
  a `Configure()` method** that overrides the DFM values before the first connect.

### 13.1 Parameter types must match the declared column/parameter type

FireDAC types a `TFDParam` at **`Prepare`** time from the server's metadata. Assigning
through *any* `AsXXX` property whose data type differs **rewrites `DataType`**, which
invalidates the prepared statement. FireDAC then aborts with:

```
[FireDAC][Phys][FB]-338. Type of parameter [GEWICHT] changed from [ftFMTBcd]
to [ftFloat]. Query must be reprepared.
```

The classic case is a **`NUMERIC`/`DECIMAL`** parameter — FireDAC maps it to
**`ftFMTBcd`**, not to a float:

```pascal
uses Data.FmtBcd;
// NUMERIC(15,2):
Qry.ParamByName('GEWICHT').AsFMTBCD := DoubleToBcd(LWert);   // correct
// Qry.ParamByName('GEWICHT').AsFloat    := LWert;   // -338: ftFMTBcd -> ftFloat
// Qry.ParamByName('GEWICHT').AsCurrency := LWert;   // -338: ftFMTBcd -> ftCurrency
```

`AsCurrency` looks like the obvious fix for a fixed-point column and is **also wrong** —
it merely swaps one mismatch for another. Either use the exactly matching `AsXXX`, or
`TFDParam.Value` (which assigns without forcing a type).

| Declared type | Correct assignment |
|---|---|
| `NUMERIC(p,s)` / `DECIMAL(p,s)` | `AsFMTBCD := DoubleToBcd(x)` (`Data.FmtBcd`) |
| `SMALLINT` | `AsSmallInt` |
| `INTEGER` | `AsInteger` |
| `VARCHAR(n)` | `AsString` |
| `DOUBLE PRECISION` / `FLOAT` | `AsFloat` |

**How to apply:** When writing or reviewing parameterised DB code, read the **declared**
type (stored procedure signature / DDL) and pick the matching `AsXXX` — do not infer it
from the Delphi-side variable type. The mismatch compiles cleanly and only fails at
runtime, on the very statement that was supposed to persist the data.

### 13.2 Checking for a stored procedure: verify the SIGNATURE, not just existence

A migration check that only asks *"does the procedure exist?"* passes on a database
carrying an **older version** of that procedure, and then fails at `ExecSQL` with
`Input parameter mismatch` — i.e. on every production record, whose row is silently lost
while the start-up "migration missing" warning never fires.

Count the input parameters instead (Firebird; `RDB$PARAMETER_TYPE = 0` means input):

```sql
SELECT COUNT(*) FROM RDB$PROCEDURE_PARAMETERS
 WHERE RDB$PROCEDURE_NAME = 'MY_PROC'
   AND RDB$PARAMETER_TYPE = 0;
```

**No `TRIM()` needed** — and on old servers not even available (see §13.4).
`RDB$PROCEDURE_NAME` is a `CHAR` column, right-padded with blanks, but SQL
compares `CHAR` blank-padded, so a plain `=` against the short literal matches
(measured: same count with and without `TRIM`).

Compare against a named constant holding the expected count, and word the warning
"missing **or outdated**". Verified the hard way: a test database sitting one migration
behind (6 of 7 parameters) passed the existence check, so the start-up warning stayed
silent and the failure surfaced only as an SQL error on the first write.

**How to apply:** Any "is the DB migrated?" probe must assert something that actually
changes between versions — parameter count, a column's presence, a version row — never
the mere existence of the object.

### 13.3 Background DB connects: serialise access to the connection

A `TFDConnection` is **not** safe for concurrent use. As soon as connecting moves to a
background thread (common for on-demand/scale-to-zero servers with retry loops), the main
thread can call queries while the connect loop still owns the connection. Guard **all**
access — connect, queries, `Connected` probes — with one `TCriticalSection` owned by the
data module.

Take the lock **per connect attempt**, not around the whole retry loop, so the UI can
still probe `Connected` during the pauses instead of blocking for the full retry window.

### 13.4 Target the OLDEST server version the customer runs, not the newest one you test on

Legacy installations often stay on an ancient engine (a Firebird **1.0** database
still in production is not unusual). Code written against a modern local server
compiles and passes every test, then fails at the customer with a bare SQL error.

Ask which engine version the **production** database runs on, note it in the
project's DB docs, and check each construct against the official language reference
(`firebirdsql.org/refdocs/` states "Added in: x.y" per feature). Common traps:

| Construct | Added in | Fallback for 1.0 |
|---|---|---|
| `TRIM()` | 2.0 | usually unnecessary — `CHAR` comparison is blank-padded; else UDF `RTRIM` |
| `CREATE OR ALTER PROCEDURE` | 1.5 | separate `CREATE` / `ALTER PROCEDURE` |
| `COALESCE`, `CASE`, `NULLIF` | 1.5 | branch in PSQL |
| `EXECUTE BLOCK` | 2.0 | individual statements |
| `RETURNING`, `ROWS`, `BOOLEAN` | 2.0+ / 3.0 | avoid |

Safe since InterBase/1.0: `CREATE`/`ALTER TABLE`, `ALTER TABLE ADD`,
`CREATE GENERATOR`/`TRIGGER`, `EXECUTE PROCEDURE`, `STARTING WITH`, `SUBSTRING`,
`SELECT FIRST n`.

**How to apply:** This cuts both ways — it also means *not* reaching for a modern
construct where a portable one is just as good. Verify the "Added in" version before
using anything beyond basic DML/DDL, and state the minimum engine version in the
migration scripts' header so the next author sees the constraint.
