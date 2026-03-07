# Jzon Refactor Design

**Date**: 2026-03-07
**Branch**: `refactor/jzon`
**Status**: Approved

## Motivation

Replace `jonathan` JSON library with `com.inuoe.jzon` and adopt its native
hash-table-with-string-keys output. Secondary goals: consolidate duplicated
helpers, extract One Call endpoints from `client.lisp`, and clarify the
Functional Core / Imperative Shell boundary.

## Decisions

| Question | Decision |
|----------|----------|
| Hash-table helper style | Accessor functions (`ht-get`, `ht-keys`, etc.) |
| One Call endpoint location | `src/apis/onecall.lisp` (consistent with other families) |
| `client.lisp` scope | HTTP + retry + JSON parsing + shared validation; hash-table helpers in `src/hash-table.lisp` |
| Duplicated helpers | Consolidate canonical versions in `client.lisp`, delete copies |
| Public API contract | Clean break — `fetch-*` returns hash-tables, no plist compat layer |
| Execution strategy | Bottom-up (foundation first, migrate families one at a time) |
| Development method | TDD throughout |

## Design

### 1. Hash-Table Accessor API (`src/hash-table.lisp`)

Pure functions, no side effects, no I/O. Exported from `:openweathermap`.

```lisp
(ht-get hash-table &rest keys)    ; deep nested access, NIL on missing
(ht-p value)                       ; hash-table predicate
(ht-keys hash-table)               ; list of string keys
(ht-values hash-table)             ; list of values
(ht-map function hash-table)       ; map over entries, returns alist
(ht->alist hash-table)             ; shallow convert to alist
(ht->alist* hash-table)            ; recursive convert to alist
```

### 2. JSON Parsing

Replace `jonathan` with `com.inuoe.jzon` in `%parse-response-body`. The entire
`normalize-json` local function is deleted. jzon returns hash-tables with string
keys and vectors for arrays natively.

```lisp
(defun %parse-response-body (response-body endpoint)
  "Parse JSON RESPONSE-BODY using jzon, returning hash-tables with string keys."
  (handler-case
      (com.inuoe.jzon:parse response-body)
    (error (err)
      (error 'api-response-parse-error
             :status-code nil
             :endpoint endpoint
             :message (princ-to-string err)))))
```

Dependency change: `openweathermap.asd` swaps `"jonathan"` to `"com.inuoe.jzon"`.

### 3. Helper Consolidation & File Reorg

**Deduplicate helpers:**

| Keep (canonical name in `client.lisp`) | Delete |
|----------------------------------------|--------|
| `%non-empty-string-p` | `%client-non-empty-string-p` (client.lisp), `%non-empty-string-p` (geocoding.lisp) |
| `%compact-plist` | `%compact-query-plist` (client.lisp), `%compact-plist` (current.lisp), `%compact-geocoding-plist` (geocoding.lisp) |

**Extract One Call to `src/apis/onecall.lisp`:**

Move from `client.lisp`:
- `build-onecall-url`, `build-timemachine-url`, `build-day-summary-url`, `build-overview-url`
- `make-client-weather-request`, `make-onecall-request`, `make-timemachine-request`, `make-day-summary-request`, `make-overview-request`
- `fetch-onecall`, `fetch-timemachine`, `fetch-day-summary`, `fetch-overview`

**`client.lisp` after reorg:**
- Shared validation: `%ensure-coordinate-pair`, `%ensure-required-integer`, `%ensure-required-date`, `%ensure-even-plist`, `%non-empty-string-p`, `%compact-plist`
- URL building: `%normalize-param-key`, `%stringify-param-value`, `%percent-encode-uri-component`, `%query-string-from-plist`, `%build-endpoint-url`
- HTTP transport: `%http-get`, `%default-http-get`, `with-http-get-function`, `%should-retry-status-p`
- Fetch executors: `%fetch-json`, `%fetch-raw`, `%execute-json-request`, `%execute-raw-request`, `%ensure-json-mode-for-fetch`

**Updated ASDF load order:**

```
src/package
src/errors
src/config
src/hash-table          <- NEW
src/client              <- shared infra only
src/data/weather-conditions
src/weather-conditions
src/apis/onecall        <- NEW (extracted)
src/apis/current
src/apis/forecast
src/apis/geocoding
src/apis/air-pollution
src/apis/maps
src/openweathermap
```

### 4. API Contract Change

All `fetch-*` functions return hash-tables with string keys instead of keyword
plists. `build-*` and `make-*` are unaffected (they don't touch response data).
The change flows through `%parse-response-body` automatically.

Callers migrate from `(getf response :temp)` to `(ht-get response "temp")`.

### 5. Functional Core / Imperative Shell Boundary

**Functional Core (pure, no side effects):**
- `src/hash-table.lisp` — all accessor functions
- `src/errors.lisp` — condition definitions
- `src/weather-conditions.lisp` — lookup/enrich helpers
- `src/data/weather-conditions.lisp` — static data
- All `build-*` URL constructors
- All `make-*` request builders
- All validation helpers (`%ensure-*`, `%non-empty-string-p`, `%compact-plist`)
- URL encoding (`%percent-encode-uri-component`, `%query-string-from-plist`)

**Imperative Shell (I/O, side effects, mutable config):**
- `src/config.lisp` — mutable `*api-key*`, `*api-base-url*`, etc.
- `%http-get`, `%default-http-get` — network I/O
- `%fetch-json`, `%fetch-raw` — retry loops with sleep + I/O
- `%execute-json-request`, `%execute-raw-request` — orchestration
- All `fetch-*` functions — entry points that trigger I/O
- `ensure-api-key` — reads mutable state + env var

**The seam**: `make-*` returns a request descriptor (pure data). `%execute-*-request` takes that descriptor and performs I/O.

## Execution Order

Each step produces a green test suite before proceeding.

| Step | What | Files Touched |
|------|------|---------------|
| 1 | TDD hash-table accessors | `src/hash-table.lisp`, `tests/hash-table-test.lisp`, `openweathermap.asd`, `openweathermap-tests.asd`, `src/package.lisp` |
| 2 | Swap jonathan to jzon, rewrite parser | `openweathermap.asd`, `src/client.lisp` |
| 3 | Update all tests to hash-table assertions | `tests/client-test.lisp`, all `tests/*-test.lisp` |
| 4 | Consolidate duplicated helpers | `src/client.lisp`, `src/apis/current.lisp`, `src/apis/geocoding.lisp` |
| 5 | Extract One Call to `src/apis/onecall.lisp` | `src/client.lisp`, `src/apis/onecall.lisp`, `tests/onecall-test.lisp`, `tests/client-test.lisp`, `openweathermap.asd`, `openweathermap-tests.asd` |
| 6 | Update examples, integration tests, README, CHANGELOG | `examples/`, `integration-tests/`, `README.org`, `CHANGELOG.md` |
