# LogFold

LogFold reads web-server and application logs, keeps the entries you ask for and
folds them into one report: failures, routes, clients, busy hours and alerts.
It is written in Haskell for the Functional Programming course at the Transport
and Telecommunication Institute (TSI).

```
$ logfold examples/access.log --where 'status >= 500 and path startswith "/api"' --top 3
Entries      278
Failures     278 (100.00%)
...
ALERTS
  [CRITICAL] Failure burst: 275 failures from 2026-12-20 14:00 to 14:06 UTC
```

## Build and run

You need GHC 9.4 or newer and cabal, for example from [GHCup](https://www.haskell.org/ghcup/).

```
cabal update
cabal build all
cabal run logfold -- examples/access.log
cabal run logfold -- examples/access.log examples/app.log --json
cabal test
```

Without a file name LogFold reads standard input: `tail -n 10000 access.log | logfold`.

| Option | Meaning |
| --- | --- |
| `--where QUERY` | keep only the entries that match |
| `--top N` | length of the top lists (default 5) |
| `--json` | print JSON instead of text |
| `--parallel` | summarise chunks on several cores; add `+RTS -N` |

## Query language

```
status >= 500 and (path contains "/api" or method = POST)
level >= WARN and component = payments
not host startswith "10." and hour >= 22
```

- Number fields: `status`, `bytes`, `hour` (UTC) with `= != < <= > >=`
- Text fields: `host`, `path`, `method`, `component`, `message` with `= != contains startswith`
- `level` with `= != < <= > >=`, ordered `DEBUG < INFO < WARN < ERROR < FATAL`
- `not` binds tighter than `and`, and `and` tighter than `or`

## Supported formats

- Common and Combined Log Format (Apache, nginx)
- `2026-12-20 14:03:11 ERROR [component] message`

The two can be mixed in one file. Lines that cannot be read are counted and shown
with the column where reading stopped.

## Structure

| Module | Role |
| --- | --- |
| `LogFold.Parser` | parser combinators |
| `LogFold.Types` | log entries as algebraic data types |
| `LogFold.Format` | grammars of the log formats |
| `LogFold.Query` | the filter language: parser, compiler, printer |
| `LogFold.Stats` | the `Summary` monoid and the fold over a log |
| `LogFold.Rules` | alert rules as functions |
| `LogFold.Render` | text and JSON output |
| `LogFold.Options` | command-line options |
| `LogFold.Synthetic` | reproducible test logs |
| `app/Main.hs` | the only module with input and output |

## Test data

`examples/` holds synthetic logs. To make a larger one:

```
cabal run logfold-gen -- access 1000000 > big.log
```
