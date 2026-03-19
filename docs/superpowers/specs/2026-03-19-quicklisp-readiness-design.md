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
2. `40ants/setup-lisp@v4` — install CL implementation + Quicklisp
3. Register project with ASDF via symlink into `~/quicklisp/local-projects/`
4. Load the system: `(ql:quickload :openweathermap)`
5. Run unit tests: `(asdf:test-system :openweathermap)` — uses existing FiveAM test-op
6. Job fails if tests fail (test runner signals condition on failure)

**Not included in CI:**
- Integration tests (require `OPENWEATHER_API_KEY`, not relevant to Quicklisp)
- Multi-OS matrix (Quicklisp builds on Linux; `ubuntu-latest` is sufficient)

### Portability Fixes

Any issues surfaced by CCL or ECL will be fixed before proceeding. Common areas to watch:
- SBCL-specific extensions or reader conditionals
- Package lock behavior differences
- Floating-point representation differences
- Thread/concurrency assumptions (unlikely — library is synchronous)

## Phase 2: Housekeeping

After CI is green on all three implementations:

- **Version bump:** Update `:version` in `openweathermap.asd` from `"0.1.0"` to `"0.2.0"` (aligning with existing `v0.2.0` tag)
- **README.org:** Remove "early bootstrap" language from project status
- **CHANGELOG.md:** Add entries for CI setup and version alignment

## Phase 3: Quicklisp Submission

Open a GitHub issue at `quicklisp/quicklisp-projects` with:
- Project name: `openweathermap`
- Project URL: `https://github.com/DarrenN/openweathermap`
- Brief description of the library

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
