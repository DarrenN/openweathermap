# Quicklisp Readiness Design

**Date:** 2026-03-19
**Status:** Draft

## Goal

Prepare the `openweathermap` Common Lisp library for inclusion in the Quicklisp distribution by establishing multi-implementation CI, fixing any portability issues, and performing release housekeeping.

## Approach

CI-first: set up GitHub Actions across SBCL, CCL, and ECL to surface portability issues before submission.

## Phase 1: GitHub Actions CI

### Workflow: `.github/workflows/ci.yml`

**Triggers:**
- Push to `main`
- Pull requests targeting `main`

**Matrix:**
- `lisp: [sbcl-bin, ccl-bin, ecl]`
- `os: [ubuntu-latest]`

**Job steps:**
1. `actions/checkout@v4` — checkout the repo
2. `40ants/setup-lisp` — install CL implementation + Quicklisp (verify latest action version tag before implementation)
3. Register project with ASDF: `ln -s $GITHUB_WORKSPACE ~/quicklisp/local-projects/openweathermap`
4. Load the system and dependencies: `(ql:quickload :openweathermap)` — both `dexador` and `com.inuoe.jzon` are already in Quicklisp
5. Load test system: `(ql:quickload :openweathermap-tests)`
6. Run unit tests: `(asdf:test-system :openweathermap-tests)` — uses existing FiveAM test-op with `:perform` clause
7. Job fails if tests fail (test runner signals condition on failure)

**Not included in CI:**
- Integration tests (require `OPENWEATHER_API_KEY`, not relevant to Quicklisp)
- Multi-OS matrix (Quicklisp builds on Linux; `ubuntu-latest` is sufficient)

**ECL note:** If ECL fails due to dependency issues (e.g., `dexador`/`cl+ssl` compatibility) rather than this library's code, it is acceptable to mark ECL as `allow-failure` or drop it from the matrix and document this limitation.

### Portability Fixes

Any issues surfaced by CCL or ECL will be fixed before proceeding. Common areas to watch:
- SBCL-specific extensions or reader conditionals
- Package lock behavior differences
- Floating-point representation differences
- Thread/concurrency assumptions (unlikely — library is synchronous)

## Phase 2: Housekeeping

After CI is green on all three implementations:

- **Version bump:** Update `:version` in `openweathermap.asd` from `"0.1.0"` to `"0.2.0"` (aligning with existing `v0.2.0` tag)
- **ASDF metadata:** Add `:homepage`, `:bug-tracker`, and `:source-control` fields to `openweathermap.asd`
- **test-op delegation:** Add `:in-order-to ((test-op (test-op "openweathermap-tests")))` to `openweathermap.asd` so `(asdf:test-system :openweathermap)` works as users expect
- **README.org:**
  - Remove "early bootstrap" language from project status
  - Fix Consumer Quickstart: replace `(require :asdf)` / `(asdf:load-asd ...)` with `(ql:quickload :openweathermap)`
  - Fix Consumer Quickstart: replace `getf`/plist examples with `ht-get`/hash-table examples and update the "decoded to plists" text
  - Add CI status badge
- **CHANGELOG.md:** Add entries for CI setup, housekeeping changes, and version alignment

## Phase 3: Quicklisp Submission

Open a GitHub issue at `quicklisp/quicklisp-projects` with:

```
project name: openweathermap
project url: https://github.com/DarrenN/openweathermap
project description: Common Lisp client library for OpenWeatherMap APIs
  (One Call 3.0, Current Weather, Forecast, Geocoding, Air Pollution, Maps)
```

### Release strategy

Quicklisp pulls `HEAD` of the default branch (`main`) at dist build time. Tags are not pinnable in Quicklisp infrastructure. Strategy:
- Keep `main` always releasable (CI enforces this)
- Use tags (`v0.2.0`, `v0.3.0`, etc.) for user-facing versioning
- Develop on branches, merge to `main` only when ready

## Out of Scope

- Multi-OS CI (Linux-only is sufficient)
- Integration test automation in CI
- Code changes beyond portability fixes
- New features or API surface changes
