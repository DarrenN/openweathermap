# Quicklisp Readiness Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Prepare the openweathermap library for Quicklisp distribution by adding multi-implementation CI, fixing housekeeping issues, and aligning the README with the current API.

**Architecture:** CI-first approach — GitHub Actions workflow with SBCL/CCL/ECL matrix surfaces portability issues before housekeeping changes. All changes go on a feature branch, merged to main via PR.

**Tech Stack:** GitHub Actions, 40ants/setup-lisp@v4, SBCL, CCL, ECL, FiveAM, ASDF

---

### Task 1: Create Working Branch

**Files:**
- None (git operation only)

- [ ] **Step 1: Sync main and create branch**

```bash
git checkout main
git pull origin main
git checkout -b feat/quicklisp-readiness
```

- [ ] **Step 2: Verify clean state**

Run: `git status`
Expected: clean working tree on `feat/quicklisp-readiness`

---

### Task 2: Create GitHub Actions CI Workflow

**Files:**
- Create: `.github/workflows/ci.yml`

- [ ] **Step 1: Create the workflow directory and file**

```bash
mkdir -p .github/workflows
```

```yaml
name: CI

on:
  push:
    branches: [main]
  pull_request:
    branches: [main]

jobs:
  test:
    name: ${{ matrix.lisp }}
    runs-on: ubuntu-latest
    strategy:
      fail-fast: false
      matrix:
        lisp: [sbcl-bin, ccl-bin, ecl]

    steps:
      - uses: actions/checkout@v4

      - name: Setup Lisp
        uses: 40ants/setup-lisp@v4

      - name: Register project with ASDF
        run: ln -s $GITHUB_WORKSPACE ~/quicklisp/local-projects/openweathermap

      - name: Load library
        run: |
          ros -e '(handler-case (progn (ql:quickload :openweathermap) (format t "~%LOAD SUCCESS~%") (uiop:quit 0)) (error (c) (format *error-output* "~%LOAD FAILED: ~A~%" c) (uiop:quit 1)))'
        shell: bash

      - name: Run unit tests
        run: |
          ros -e '(handler-case (progn (ql:quickload :openweathermap-tests) (asdf:test-system :openweathermap-tests) (format t "~%TESTS PASSED~%") (uiop:quit 0)) (error (c) (format *error-output* "~%TESTS FAILED: ~A~%" c) (uiop:quit 1)))'
        shell: bash
```

Note: `40ants/setup-lisp` installs Roswell (`ros`) as the CL launcher. The `ros -e` command runs Lisp expressions using whichever implementation the matrix selected. `fail-fast: false` ensures all implementations run even if one fails. The `handler-case` wrapper ensures reliable non-zero exit across all three implementations (SBCL, CCL, ECL have different unhandled-error behavior). The `asdf-system` parameter is intentionally omitted — the library is not yet in Quicklisp, so the symlink approach is used instead.

- [ ] **Step 2: Verify the file is valid YAML**

Run: `python3 -c "import yaml; yaml.safe_load(open('.github/workflows/ci.yml'))"`
Expected: no output (valid YAML). If PyYAML is not installed, skip — GitHub Actions will validate the YAML on push.

- [ ] **Step 3: Commit**

```bash
git add .github/workflows/ci.yml
git commit -m "ci: add multi-implementation test workflow (SBCL, CCL, ECL)"
```

---

### Task 3: Push Branch and Verify CI

**Files:**
- None (git/GitHub operations)

- [ ] **Step 1: Push the branch**

```bash
git push -u origin feat/quicklisp-readiness
```

- [ ] **Step 2: Open a draft PR to trigger CI**

```bash
gh pr create --draft --title "feat: Quicklisp readiness" --body "Multi-implementation CI + housekeeping for Quicklisp submission"
```

- [ ] **Step 3: Monitor CI results**

```bash
gh run list --branch feat/quicklisp-readiness --limit 1
gh run watch          # watch the latest run
```

Expected: all three matrix jobs (sbcl-bin, ccl-bin, ecl) pass. If ECL fails due to dependency issues (dexador/cl+ssl), not this library's code, that is acceptable — add `continue-on-error: true` for the ECL job and document the limitation.

- [ ] **Step 4: If CI fails, fix portability issues**

Common fixes to check:
- SBCL-specific reader conditionals (e.g., `#+sbcl`)
- Package lock behavior differences
- Floating-point representation in format strings
- Any `sb-ext:` or SBCL-internal package references

After each fix, run `make unit-report` locally to confirm no regressions, then commit, push, and re-check CI until green.

---

### Task 4: Add test-op Delegation to Main System

**Files:**
- Modify: `openweathermap.asd`

- [ ] **Step 1: Add `:in-order-to` clause**

In `openweathermap.asd`, add the following after the `:components` form:

```lisp
;; SPDX-License-Identifier: MIT
(asdf:defsystem "openweathermap"
  :description "Common Lisp client for OpenWeatherMap APIs"
  :author "DarrenN"
  :license "MIT"
  :version "0.1.0"
  :serial t
  :depends-on ("dexador" "com.inuoe.jzon")
  :components
  ((:file "src/package")
   (:file "src/errors")
   (:file "src/config")
   (:file "src/hash-table")
   (:file "src/client")
   (:file "src/data/weather-conditions")
   (:file "src/weather-conditions")
   (:file "src/apis/onecall")
   (:file "src/apis/current")
   (:file "src/apis/forecast")
   (:file "src/apis/geocoding")
   (:file "src/apis/air-pollution")
   (:file "src/apis/maps")
   (:file "src/openweathermap"))
  :in-order-to ((test-op (test-op "openweathermap-tests"))))
```

- [ ] **Step 2: Verify test-op delegation works locally**

Run: `sbcl --noinform --non-interactive --eval '(ql:quickload :openweathermap :silent t)' --eval '(asdf:test-system :openweathermap)' --eval '(format t "~%DELEGATION OK~%")'`
Expected: tests run and print `DELEGATION OK`

- [ ] **Step 3: Run full unit suite to confirm no regression**

Run: `make unit-report`
Expected: `TOTAL: N passed, 0 failed` (0 failed is what matters)

- [ ] **Step 4: Commit**

```bash
git add openweathermap.asd
git commit -m "feat: add test-op delegation to main system definition"
```

---

### Task 5: Update ASDF Metadata and Version

**Files:**
- Modify: `openweathermap.asd`

- [ ] **Step 1: Add metadata fields and bump version**

Update `openweathermap.asd` to include `:homepage`, `:bug-tracker`, `:source-control`, and version `"0.2.0"`:

```lisp
;; SPDX-License-Identifier: MIT
(asdf:defsystem "openweathermap"
  :description "Common Lisp client for OpenWeatherMap APIs"
  :author "DarrenN"
  :license "MIT"
  :version "0.2.0"
  :homepage "https://github.com/DarrenN/openweathermap"
  :bug-tracker "https://github.com/DarrenN/openweathermap/issues"
  :source-control (:git "https://github.com/DarrenN/openweathermap.git")
  :serial t
  :depends-on ("dexador" "com.inuoe.jzon")
  :components
  ((:file "src/package")
   (:file "src/errors")
   (:file "src/config")
   (:file "src/hash-table")
   (:file "src/client")
   (:file "src/data/weather-conditions")
   (:file "src/weather-conditions")
   (:file "src/apis/onecall")
   (:file "src/apis/current")
   (:file "src/apis/forecast")
   (:file "src/apis/geocoding")
   (:file "src/apis/air-pollution")
   (:file "src/apis/maps")
   (:file "src/openweathermap"))
  :in-order-to ((test-op (test-op "openweathermap-tests"))))
```

- [ ] **Step 2: Verify the system still loads**

Run: `sbcl --noinform --non-interactive --eval '(ql:quickload :openweathermap :silent t)' --eval '(format t "~%LOAD OK version=~A~%" (asdf:component-version (asdf:find-system :openweathermap)))'`
Expected: `LOAD OK version=0.2.0`

- [ ] **Step 3: Run unit tests**

Run: `make unit-report`
Expected: `TOTAL: N passed, 0 failed` (0 failed is what matters)

- [ ] **Step 4: Commit**

```bash
git add openweathermap.asd
git commit -m "feat: bump version to 0.2.0, add ASDF metadata for Quicklisp"
```

---

### Task 6: Fix README.org

**Files:**
- Modify: `README.org`

- [ ] **Step 1: Remove "early bootstrap" from Status section**

Change line 11 from:
```org
This repository is in early bootstrap.
```
To:
```org
Active development. Targeting Quicklisp inclusion.
```

- [ ] **Step 2: Fix Consumer Quickstart — loading section**

Replace lines 25-30 (the `require`/`load-asd` block) with:
```org
Load the library via Quicklisp:
#+begin_src lisp
(ql:quickload :openweathermap)
#+end_src
```

- [ ] **Step 3: Fix Consumer Quickstart — example code**

Replace lines 33-39 (the `getf`/plist example) with:
```org
Configure API key and make a first request:
#+begin_src lisp
(openweathermap:configure-api-key (uiop:getenv "OPENWEATHER_API_KEY"))

(let ((current (openweathermap:fetch-current-weather :q "London" :units :metric)))
  (format t "~&City: ~A~%" (openweathermap:ht-get current "name"))
  (format t "Temp (C): ~F~%" (openweathermap:ht-get current "main" "temp")))
#+end_src
```

- [ ] **Step 4: Fix Consumer Quickstart — description text**

Replace line 41:
```org
All JSON fetch responses are decoded to plists using normalized keyword keys (for example =:name=, =:weather=, =:dt_txt=).
```
With:
```org
All JSON fetch responses are decoded to hash-tables with string keys (via =com.inuoe.jzon=). Use =ht-get= to read fields: =(openweathermap:ht-get result "name")=.
```

- [ ] **Step 5: Add CI badge after the title**

After line 5 (`Common Lisp client library...`), add:
```org

[[https://github.com/DarrenN/openweathermap/actions/workflows/ci.yml][https://github.com/DarrenN/openweathermap/actions/workflows/ci.yml/badge.svg]]
```

- [ ] **Step 6: Review changes**

Run: `git diff README.org`
Verify: org-mode syntax is correct, no broken `#+begin_src`/`#+end_src` blocks, badge URL is well-formed.

Note: Steps 1-5 reference line numbers from the original file. Apply steps 1-4 first (they modify lines 11+), then step 5 (inserts after line 5, shifting everything down). If using content-based matching (Edit tool `old_string`), order does not matter.

- [ ] **Step 7: Commit**

```bash
git add README.org
git commit -m "docs: update README for Quicklisp — fix quickstart, add CI badge, update status"
```

---

### Task 7: Update CHANGELOG.md

**Files:**
- Modify: `CHANGELOG.md`

- [ ] **Step 1: Add new section at top (after header)**

Insert after line 6 (`All notable changes...`):

```markdown
## 2026-03-19
### Added
- GitHub Actions CI workflow with SBCL, CCL, and ECL matrix testing.
- ASDF metadata: `:homepage`, `:bug-tracker`, `:source-control` fields.
- test-op delegation on main system (enables `(asdf:test-system :openweathermap)`).
- CI status badge in README.org.

### Changed
- Version bumped from 0.1.0 to 0.2.0 (aligning with v0.2.0 tag).
- README: removed "early bootstrap" status; updated Consumer Quickstart to use
  `ql:quickload` and hash-table API (`ht-get`) instead of deprecated plist style.
```

- [ ] **Step 2: Commit**

```bash
git add CHANGELOG.md
git commit -m "docs: add changelog entry for Quicklisp readiness work"
```

---

### Task 8: Push, Verify CI, and Finalize PR

**Files:**
- None (git/GitHub operations)

- [ ] **Step 1: Run local tests one final time**

Run: `make unit-report`
Expected: `TOTAL: N passed, 0 failed` (0 failed is what matters)

- [ ] **Step 2: Push all commits**

```bash
git push
```

- [ ] **Step 3: Wait for CI and verify all jobs pass**

```bash
gh run list --branch feat/quicklisp-readiness --limit 1
gh run watch
```

Expected: all three matrix jobs green.

- [ ] **Step 4: Mark PR as ready for review**

```bash
gh pr ready
```

- [ ] **Step 5: After merge — open Quicklisp submission issue**

This is a manual step after the PR is merged to main:

```bash
gh issue create --repo quicklisp/quicklisp-projects \
  --title "Add openweathermap" \
  --body "project name: openweathermap
project url: https://github.com/DarrenN/openweathermap
project description: Common Lisp client library for OpenWeatherMap APIs (One Call 3.0, Current Weather, Forecast, Geocoding, Air Pollution, Maps)"
```
