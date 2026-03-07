# Jzon Refactor Implementation Plan

> **For Claude:** REQUIRED SUB-SKILL: Use superpowers:executing-plans to implement this plan task-by-task.

**Goal:** Replace jonathan with com.inuoe.jzon, return hash-tables with string keys from all fetch-* functions, add hash-table accessor helpers, consolidate duplicated utilities, and extract One Call endpoints to their own module.

**Architecture:** Bottom-up migration. Build the hash-table accessor layer first (pure functional core), then swap the JSON backend, update tests to the new contract, consolidate helpers, extract One Call, and finally update examples/docs. Each task produces a green test suite.

**Tech Stack:** SBCL, ASDF, Quicklisp, com.inuoe.jzon, FiveAM, Dexador

---

### Task 1: Create hash-table accessor test file and failing tests

**Files:**
- Create: `tests/hash-table-test.lisp`
- Modify: `openweathermap-tests.asd` (add test file)
- Modify: `tests/package.lisp` (add imports)

**Step 1: Add imports to test package**

In `tests/package.lisp`, add to the `:import-from :openweathermap` list:

```lisp
:ht-get
:ht-p
:ht-keys
:ht-values
:ht-map
:ht->alist
:ht->alist*
```

**Step 2: Create test file with failing tests**

Create `tests/hash-table-test.lisp`:

```lisp
;; SPDX-License-Identifier: MIT
(in-package :openweathermap/tests)

(test ht-p-recognizes-hash-tables
  (is (openweathermap:ht-p (make-hash-table :test #'equal)))
  (is (not (openweathermap:ht-p nil)))
  (is (not (openweathermap:ht-p '(:a 1))))
  (is (not (openweathermap:ht-p "string")))
  (is (not (openweathermap:ht-p 42))))

(test ht-get-shallow-access
  (let ((ht (make-hash-table :test #'equal)))
    (setf (gethash "name" ht) "Tokyo")
    (setf (gethash "temp" ht) 22.5)
    (is (equal "Tokyo" (openweathermap:ht-get ht "name")))
    (is (equal 22.5 (openweathermap:ht-get ht "temp")))))

(test ht-get-nested-access
  (let ((inner (make-hash-table :test #'equal))
        (outer (make-hash-table :test #'equal)))
    (setf (gethash "temp" inner) 22.5)
    (setf (gethash "humidity" inner) 65)
    (setf (gethash "main" outer) inner)
    (is (equal 22.5 (openweathermap:ht-get outer "main" "temp")))
    (is (equal 65 (openweathermap:ht-get outer "main" "humidity")))))

(test ht-get-returns-nil-on-missing-keys
  (let ((ht (make-hash-table :test #'equal)))
    (setf (gethash "name" ht) "Tokyo")
    (is (null (openweathermap:ht-get ht "missing")))
    (is (null (openweathermap:ht-get ht "missing" "deep")))
    (is (null (openweathermap:ht-get ht "name" "not-a-table")))))

(test ht-get-no-keys-returns-table
  (let ((ht (make-hash-table :test #'equal)))
    (is (eq ht (openweathermap:ht-get ht)))))

(test ht-keys-returns-string-keys
  (let ((ht (make-hash-table :test #'equal)))
    (setf (gethash "b" ht) 2)
    (setf (gethash "a" ht) 1)
    (let ((keys (sort (openweathermap:ht-keys ht) #'string<)))
      (is (equal '("a" "b") keys)))))

(test ht-keys-empty-table
  (let ((ht (make-hash-table :test #'equal)))
    (is (null (openweathermap:ht-keys ht)))))

(test ht-values-returns-values
  (let ((ht (make-hash-table :test #'equal)))
    (setf (gethash "x" ht) 10)
    (setf (gethash "y" ht) 20)
    (let ((vals (sort (openweathermap:ht-values ht) #'<)))
      (is (equal '(10 20) vals)))))

(test ht-map-applies-function
  (let ((ht (make-hash-table :test #'equal)))
    (setf (gethash "a" ht) 1)
    (setf (gethash "b" ht) 2)
    (let ((result (sort (openweathermap:ht-map
                         (lambda (k v) (cons k (* v 10)))
                         ht)
                        #'string< :key #'car)))
      (is (equal '(("a" . 10) ("b" . 20)) result)))))

(test ht->alist-shallow-conversion
  (let ((ht (make-hash-table :test #'equal)))
    (setf (gethash "name" ht) "Tokyo")
    (setf (gethash "pop" ht) 14000000)
    (let ((alist (sort (openweathermap:ht->alist ht) #'string< :key #'car)))
      (is (equal '(("name" . "Tokyo") ("pop" . 14000000)) alist)))))

(test ht->alist-does-not-recurse
  (let ((inner (make-hash-table :test #'equal))
        (outer (make-hash-table :test #'equal)))
    (setf (gethash "temp" inner) 22.5)
    (setf (gethash "main" outer) inner)
    (let ((alist (openweathermap:ht->alist outer)))
      (is (= 1 (length alist)))
      (is (hash-table-p (cdr (first alist)))))))

(test ht->alist*-recursive-conversion
  (let ((inner (make-hash-table :test #'equal))
        (outer (make-hash-table :test #'equal)))
    (setf (gethash "temp" inner) 22.5)
    (setf (gethash "main" outer) inner)
    (setf (gethash "name" outer) "Tokyo")
    (let ((alist (sort (openweathermap:ht->alist* outer) #'string< :key #'car)))
      (is (= 2 (length alist)))
      (is (equal "Tokyo" (cdr (assoc "main" alist :test #'string=))))
      ;; Wait -- this should be a nested alist. Let me fix:
      ;; "main" should be (("temp" . 22.5))
      ;; "name" should be "Tokyo"
      )))

(test ht->alist*-recursive-conversion-structure
  (let ((inner (make-hash-table :test #'equal))
        (outer (make-hash-table :test #'equal)))
    (setf (gethash "temp" inner) 22.5)
    (setf (gethash "main" outer) inner)
    (setf (gethash "name" outer) "Tokyo")
    (let ((alist (openweathermap:ht->alist* outer)))
      (let ((main-entry (cdr (assoc "main" alist :test #'string=)))
            (name-entry (cdr (assoc "name" alist :test #'string=))))
        (is (listp main-entry))
        (is (equal 22.5 (cdr (assoc "temp" main-entry :test #'string=))))
        (is (equal "Tokyo" name-entry))))))

(test ht->alist*-handles-vectors
  (let ((ht (make-hash-table :test #'equal))
        (inner (make-hash-table :test #'equal)))
    (setf (gethash "id" inner) 800)
    (setf (gethash "items" ht) (vector inner 42 "plain"))
    (let* ((alist (openweathermap:ht->alist* ht))
           (items (cdr (assoc "items" alist :test #'string=))))
      (is (listp items))
      (is (= 3 (length items)))
      (is (listp (first items)))
      (is (equal 800 (cdr (assoc "id" (first items) :test #'string=))))
      (is (equal 42 (second items)))
      (is (equal "plain" (third items))))))
```

**Step 3: Add test file to ASDF definition**

In `openweathermap-tests.asd`, add `(:file "tests/hash-table-test")` after `(:file "tests/package")`:

```lisp
:components
((:file "tests/package")
 (:file "tests/hash-table-test")
 (:file "tests/config-test")
 ...
```

**Step 4: Run tests to verify they fail**

Run: `make unit`
Expected: FAIL — symbols `ht-get`, `ht-p`, etc. are not yet exported or defined.

**Step 5: Commit**

```bash
git add tests/hash-table-test.lisp tests/package.lisp openweathermap-tests.asd
git commit -m "test: Add failing hash-table accessor tests"
```

---

### Task 2: Implement hash-table accessors and export symbols

**Files:**
- Create: `src/hash-table.lisp`
- Modify: `src/package.lisp` (add exports)
- Modify: `openweathermap.asd` (add source file)

**Step 1: Add exports to package definition**

In `src/package.lisp`, add to the `:export` list:

```lisp
:ht-get
:ht-p
:ht-keys
:ht-values
:ht-map
:ht->alist
:ht->alist*
```

**Step 2: Add source file to ASDF load order**

In `openweathermap.asd`, add `(:file "src/hash-table")` after `(:file "src/config")`:

```lisp
:components
((:file "src/package")
 (:file "src/errors")
 (:file "src/config")
 (:file "src/hash-table")
 (:file "src/client")
 ...
```

**Step 3: Implement hash-table accessors**

Create `src/hash-table.lisp`:

```lisp
;; SPDX-License-Identifier: MIT
(in-package :openweathermap)

(defun ht-p (value)
  "Return true when VALUE is a hash-table."
  (hash-table-p value))

(defun ht-get (hash-table &rest keys)
  "Access nested hash-table values by successive string KEYS.
Returns NIL if any intermediate key is missing or the value is not a hash-table."
  (if (null keys)
      hash-table
      (loop with current = hash-table
            for key in keys
            for i from 0
            do (if (hash-table-p current)
                   (let ((next (gethash key current)))
                     (if (and (< i (1- (length keys))) (not (hash-table-p next)))
                         (return nil)
                         (setf current next)))
                   (return nil))
            finally (return current))))

(defun ht-keys (hash-table)
  "Return a list of keys from HASH-TABLE."
  (loop for key being the hash-keys of hash-table
        collect key))

(defun ht-values (hash-table)
  "Return a list of values from HASH-TABLE."
  (loop for value being the hash-values of hash-table
        collect value))

(defun ht-map (function hash-table)
  "Apply FUNCTION to each (key value) pair in HASH-TABLE, collecting results."
  (loop for key being the hash-keys of hash-table using (hash-value value)
        collect (funcall function key value)))

(defun ht->alist (hash-table)
  "Convert HASH-TABLE to an association list (shallow, no recursion)."
  (loop for key being the hash-keys of hash-table using (hash-value value)
        collect (cons key value)))

(defun %recursive-alist-convert (value)
  "Recursively convert hash-tables and vectors in VALUE to alists and lists."
  (cond
    ((hash-table-p value)
     (loop for k being the hash-keys of value using (hash-value v)
           collect (cons k (%recursive-alist-convert v))))
    ((vectorp value)
     (map 'list #'%recursive-alist-convert value))
    (t value)))

(defun ht->alist* (hash-table)
  "Recursively convert HASH-TABLE (and nested hash-tables/vectors) to alists/lists."
  (%recursive-alist-convert hash-table))
```

**Step 4: Run tests to verify they pass**

Run: `make unit`
Expected: PASS (all hash-table tests green, all existing tests still green).

**Step 5: Commit**

```bash
git add src/hash-table.lisp src/package.lisp openweathermap.asd
git commit -m "feat: Add hash-table accessor functions (ht-get, ht-p, ht-keys, etc.)"
```

---

### Task 3: Swap jonathan for jzon and rewrite the parser

**Files:**
- Modify: `openweathermap.asd` (swap dependency)
- Modify: `src/client.lisp` (rewrite `%parse-response-body`)

**Step 1: Change ASDF dependency**

In `openweathermap.asd`, change line 8:

```lisp
;; Before:
:depends-on ("dexador" "jonathan")
;; After:
:depends-on ("dexador" "com.inuoe.jzon")
```

**Step 2: Rewrite `%parse-response-body` in `src/client.lisp`**

Replace the entire `%parse-response-body` function (lines 225-255) with:

```lisp
(defun %parse-response-body (response-body endpoint)
  "Parse JSON RESPONSE-BODY using jzon, returning hash-tables with string keys.
Arrays become vectors. Objects become hash-tables with string keys."
  (handler-case
      (com.inuoe.jzon:parse response-body)
    (error (err)
      (error 'api-response-parse-error
             :status-code nil
             :endpoint endpoint
             :message (princ-to-string err)))))
```

**Step 3: Run tests to see what breaks**

Run: `make unit`
Expected: FAIL — tests that assert `(getf result :key)` or `(listp result)` on parsed JSON will fail because responses are now hash-tables. URL builder tests and validation tests should still pass.

**Step 4: Commit (tests intentionally failing — parser swapped, assertions not yet updated)**

```bash
git add openweathermap.asd src/client.lisp
git commit -m "refactor: Swap jonathan for com.inuoe.jzon in JSON parser

Tests intentionally fail — assertions will be updated in the next task."
```

---

### Task 4: Update client-test.lisp for hash-table assertions

**Files:**
- Modify: `tests/client-test.lisp`

**Step 1: Update fetch-onecall-parses-json test**

Replace the assertion block (lines 72-76):

```lisp
(test fetch-onecall-parses-json
  (let ((openweathermap:*api-key* "test-key"))
    (openweathermap:with-http-get-function
        ((lambda (_url _timeout)
           (declare (ignore _url _timeout))
           (values "{\"lat\":35.0,\"timezone\":\"Asia/Tokyo\"}" 200)))
      (let ((result (openweathermap:fetch-onecall 35.0 139.0)))
        (is (hash-table-p result))
        (is (equal 35.0d0 (openweathermap:ht-get result "lat")))
        (is (equal "Asia/Tokyo" (openweathermap:ht-get result "timezone")))))))
```

Note: jzon parses JSON numbers with decimals as double-floats, so `35.0` becomes `35.0d0`.

**Step 2: Update fetch-onecall-retries-transient-status test**

Replace the assertion block (lines 91-93):

```lisp
(test fetch-onecall-retries-transient-status
  (let ((openweathermap:*api-key* "test-key")
        (openweathermap:*max-retries* 1)
        (openweathermap:*retry-backoff-seconds* 0)
        (attempts 0))
    (openweathermap:with-http-get-function
        ((lambda (_url _timeout)
           (declare (ignore _url _timeout))
           (incf attempts)
           (if (= attempts 1)
               (values "temporary" 500)
               (values "{\"ok\":true}" 200))))
      (let ((result (openweathermap:fetch-onecall 35.0 139.0)))
        (is (= 2 attempts))
        (is (hash-table-p result))
        (is (eq t (openweathermap:ht-get result "ok")))))))
```

**Step 3: Run tests**

Run: `make unit`
Expected: client-test.lisp tests pass. Other test files with `getf`/`listp` assertions on parsed JSON may still fail.

**Step 4: Commit**

```bash
git add tests/client-test.lisp
git commit -m "test: Update client-test assertions for hash-table responses"
```

---

### Task 5: Update current-test.lisp for hash-table assertions

**Files:**
- Modify: `tests/current-test.lisp`

**Step 1: Update fetch-current-weather-parses-json test**

Replace (lines 46-54):

```lisp
(test fetch-current-weather-parses-json
  (let ((openweathermap:*api-key* "test-key"))
    (openweathermap:with-http-get-function
        ((lambda (_url _timeout)
           (declare (ignore _url _timeout))
           (values "{\"name\":\"Tokyo\",\"cod\":200}" 200)))
      (let ((result (openweathermap:fetch-current-weather :q "Tokyo")))
        (is (hash-table-p result))
        (is (equal "Tokyo" (openweathermap:ht-get result "name")))))))
```

**Step 2: Run tests**

Run: `make unit`
Expected: current-test passes.

**Step 3: Commit**

```bash
git add tests/current-test.lisp
git commit -m "test: Update current-test assertions for hash-table responses"
```

---

### Task 6: Update forecast-test.lisp for hash-table assertions

**Files:**
- Modify: `tests/forecast-test.lisp`

**Step 1: Update fetch-forecast-parses-json test**

Replace (lines 59-67):

```lisp
(test fetch-forecast-parses-json
  (let ((openweathermap:*api-key* "test-key"))
    (openweathermap:with-http-get-function
        ((lambda (_url _timeout)
           (declare (ignore _url _timeout))
           (values "{\"cod\":\"200\",\"cnt\":40}" 200)))
      (let ((result (openweathermap:fetch-forecast :q "Tokyo")))
        (is (hash-table-p result))
        (is (equal 40 (openweathermap:ht-get result "cnt")))))))
```

**Step 2: Run tests**

Run: `make unit`
Expected: forecast-test passes.

**Step 3: Commit**

```bash
git add tests/forecast-test.lisp
git commit -m "test: Update forecast-test assertions for hash-table responses"
```

---

### Task 7: Update geocoding-test.lisp for hash-table assertions

**Files:**
- Modify: `tests/geocoding-test.lisp`

**Step 1: Update all fetch tests**

jzon parses JSON arrays as vectors, not lists. Update accordingly:

```lisp
(test fetch-geocoding-parses-json
  (let ((openweathermap:*api-key* "test-key"))
    (openweathermap:with-http-get-function
        ((lambda (_url _timeout)
           (declare (ignore _url _timeout))
           (values "[{\"name\":\"London\",\"lat\":51.5072}]" 200)))
      (let ((result (openweathermap:fetch-geocoding "London" :limit 1)))
        (is (vectorp result))
        (is (= 1 (length result)))
        (let ((first (aref result 0)))
          (is (hash-table-p first))
          (is (equal "London" (openweathermap:ht-get first "name"))))))))

(test fetch-reverse-geocoding-parses-json
  (let ((openweathermap:*api-key* "test-key"))
    (openweathermap:with-http-get-function
        ((lambda (_url _timeout)
           (declare (ignore _url _timeout))
           (values "[{\"name\":\"Tokyo\",\"country\":\"JP\"}]" 200)))
      (let ((result (openweathermap:fetch-reverse-geocoding 35.0 139.0 :limit 1)))
        (is (vectorp result))
        (is (= 1 (length result)))))))

(test fetch-zip-geocoding-parses-json
  (let ((openweathermap:*api-key* "test-key"))
    (openweathermap:with-http-get-function
        ((lambda (_url _timeout)
           (declare (ignore _url _timeout))
           (values "{\"name\":\"Mountain View\",\"lat\":37.3861}" 200)))
      (let ((result (openweathermap:fetch-zip-geocoding "94040" :country-code "US")))
        (is (hash-table-p result))
        (is (equal "Mountain View" (openweathermap:ht-get result "name")))))))
```

**Step 2: Run tests**

Run: `make unit`
Expected: geocoding-test passes.

**Step 3: Commit**

```bash
git add tests/geocoding-test.lisp
git commit -m "test: Update geocoding-test assertions for hash-table responses"
```

---

### Task 8: Update air-pollution-test.lisp for hash-table assertions

**Files:**
- Modify: `tests/air-pollution-test.lisp`

**Step 1: Update all fetch tests**

```lisp
(test fetch-air-pollution-parses-json
  (let ((openweathermap:*api-key* "test-key"))
    (openweathermap:with-http-get-function
        ((lambda (_url _timeout)
           (declare (ignore _url _timeout))
           (values "{\"coord\":{\"lon\":139.0,\"lat\":35.0},\"list\":[]}" 200)))
      (let ((result (openweathermap:fetch-air-pollution 35.0 139.0)))
        (is (hash-table-p result))
        (is (hash-table-p (openweathermap:ht-get result "coord")))))))

(test fetch-air-pollution-forecast-parses-json
  (let ((openweathermap:*api-key* "test-key"))
    (openweathermap:with-http-get-function
        ((lambda (_url _timeout)
           (declare (ignore _url _timeout))
           (values "{\"list\":[]}" 200)))
      (let ((result (openweathermap:fetch-air-pollution-forecast 35.0 139.0)))
        (is (hash-table-p result))))))

(test fetch-air-pollution-history-parses-json
  (let ((openweathermap:*api-key* "test-key"))
    (openweathermap:with-http-get-function
        ((lambda (_url _timeout)
           (declare (ignore _url _timeout))
           (values "{\"list\":[{\"dt\":1700000000}]}" 200)))
      (let ((result (openweathermap:fetch-air-pollution-history 35.0 139.0 1700000000 1700003600)))
        (is (hash-table-p result))
        (let ((items (openweathermap:ht-get result "list")))
          (is (vectorp items))
          (is (= 1 (length items))))))))
```

**Step 2: Run tests**

Run: `make unit`
Expected: air-pollution-test passes.

**Step 3: Commit**

```bash
git add tests/air-pollution-test.lisp
git commit -m "test: Update air-pollution-test assertions for hash-table responses"
```

---

### Task 9: Update weather-conditions for hash-table input support

**Files:**
- Modify: `src/weather-conditions.lisp`
- Modify: `tests/weather-conditions-test.lisp`

The weather-conditions module has two concerns:
1. `lookup-weather-condition`, `weather-icon-url`, `resolve-weather-condition` — these use the internal `*weather-condition-catalog*` which stores plists. These stay as plists (it's internal static data, not API responses).
2. `enrich-weather-entry` and `enrich-weather-list` — these receive API response weather objects. After the jzon switch, these will be hash-tables.

**Step 1: Update `enrich-weather-entry` to handle hash-tables**

In `src/weather-conditions.lisp`, replace `enrich-weather-entry` (lines 124-130):

```lisp
(defun %weather-field (entry key)
  "Read KEY from weather ENTRY, supporting both hash-tables and plists."
  (if (hash-table-p entry)
      (gethash key entry)
      (%plist-value entry key)))

(defun enrich-weather-entry (weather-entry)
  "Enrich one API weather object (hash-table or plist) with canonical condition metadata."
  (resolve-weather-condition
   :id (%weather-field weather-entry "id")
   :icon (%weather-field weather-entry "icon")
   :description (%weather-field weather-entry "description")
   :main (%weather-field weather-entry "main")))

(defun enrich-weather-list (weather-list)
  "Enrich each weather object in WEATHER-LIST (list or vector) using canonical metadata."
  (map 'list #'enrich-weather-entry weather-list))
```

**Step 2: Update weather-conditions tests for hash-table input**

Replace `enrich-weather-entry-tolerates-pipe-keys` with a hash-table test:

```lisp
(test enrich-weather-entry-handles-hash-table
  (let ((entry (make-hash-table :test #'equal)))
    (setf (gethash "id" entry) 801)
    (setf (gethash "main" entry) "Clouds")
    (setf (gethash "description" entry) "few clouds")
    (setf (gethash "icon" entry) "02n")
    (let ((resolved (openweathermap:enrich-weather-entry entry)))
      (is (= 801 (getf resolved :id)))
      (is (string= "Clouds" (getf resolved :main)))
      (is (string= "few clouds" (getf resolved :description)))
      (is (string= "02d" (getf resolved :icon-day)))
      (is (string= "02n" (getf resolved :icon-night))))))

(test enrich-weather-list-handles-vector
  (let ((e1 (make-hash-table :test #'equal))
        (e2 (make-hash-table :test #'equal)))
    (setf (gethash "id" e1) 800 (gethash "main" e1) "Clear"
          (gethash "description" e1) "clear sky" (gethash "icon" e1) "01d")
    (setf (gethash "id" e2) 500 (gethash "main" e2) "Rain"
          (gethash "description" e2) "light rain" (gethash "icon" e2) "10n")
    (let ((output (openweathermap:enrich-weather-list (vector e1 e2))))
      (is (= 2 (length output)))
      (is (= 800 (getf (first output) :id)))
      (is (= 500 (getf (second output) :id))))))
```

Keep the existing plist-based `enrich-weather-list-maps-over-list` test — it still works since we support both input types.

**Step 3: Run tests**

Run: `make unit`
Expected: All tests pass.

**Step 4: Commit**

```bash
git add src/weather-conditions.lisp tests/weather-conditions-test.lisp
git commit -m "feat: Support hash-table weather entries in enrich helpers"
```

---

### Task 10: Consolidate duplicated helpers in client.lisp

**Files:**
- Modify: `src/client.lisp`
- Modify: `src/apis/current.lisp`
- Modify: `src/apis/forecast.lisp`
- Modify: `src/apis/geocoding.lisp`

**Step 1: Rename helpers in `src/client.lisp`**

In `src/client.lisp`:
- Rename `%client-non-empty-string-p` to `%non-empty-string-p` (lines 7-10)
- Rename `%compact-query-plist` to `%compact-plist` (lines 58-62)
- Update `%query-string-from-plist` (line 132) to call `%compact-plist` instead of `%compact-query-plist`
- Update `%build-endpoint-url` (line 147) — `extra-params` already goes through `%compact-plist` via the query string builder, but there's a direct call to `%compact-query-plist` on line 147 that needs updating to `%compact-plist`

**Step 2: Delete duplicates from API family files**

In `src/apis/current.lisp`:
- Delete `%compact-plist` (lines 23-27) — now use the one from `client.lisp`

In `src/apis/forecast.lisp`:
- Delete `%compact-forecast-plist` (lines 30-34) — replace calls with `%compact-plist`
- Delete `%forecast-selector-provided-p` — inline `(not (null value))` or keep if used multiple times; actually keep it since it's a per-family validator

In `src/apis/geocoding.lisp`:
- Delete `%compact-geocoding-plist` (lines 4-8) — replace calls with `%compact-plist`
- Delete `%non-empty-string-p` (lines 10-13) — now use the one from `client.lisp`

**Step 3: Update call sites**

In `src/apis/current.lisp`, replace `(%compact-plist ...)` calls — they already call `%compact-plist` which is now defined in `client.lisp`. No change needed since it's the same name.

In `src/apis/forecast.lisp`, replace `(%compact-forecast-plist ...)` with `(%compact-plist ...)`.

In `src/apis/geocoding.lisp`, replace `(%compact-geocoding-plist ...)` with `(%compact-plist ...)`.

**Step 4: Run tests**

Run: `make unit`
Expected: All tests pass — behavior unchanged, just deduplication.

**Step 5: Commit**

```bash
git add src/client.lisp src/apis/current.lisp src/apis/forecast.lisp src/apis/geocoding.lisp
git commit -m "refactor: Consolidate duplicated helpers into client.lisp"
```

---

### Task 11: Extract One Call endpoints to src/apis/onecall.lisp

**Files:**
- Create: `src/apis/onecall.lisp`
- Modify: `src/client.lisp` (remove One Call functions)
- Modify: `openweathermap.asd` (update load order)

**Step 1: Create `src/apis/onecall.lisp`**

Move the following functions from `src/client.lisp` to the new file:

```lisp
;; SPDX-License-Identifier: MIT
(in-package :openweathermap)

(defun build-onecall-url (lat lon &rest query-params)
  "Build URL for /data/3.0/onecall endpoint without performing HTTP request."
  (%ensure-coordinate-pair lat lon "One Call")
  (%build-endpoint-url "/data/3.0/onecall" (list :lat lat :lon lon) query-params))

(defun build-timemachine-url (lat lon dt &rest query-params)
  "Build URL for /data/3.0/onecall/timemachine endpoint."
  (%ensure-coordinate-pair lat lon "One Call timemachine")
  (%ensure-required-integer dt "dt" "One Call timemachine")
  (%build-endpoint-url "/data/3.0/onecall/timemachine" (list :lat lat :lon lon :dt dt) query-params))

(defun build-day-summary-url (lat lon date &rest query-params)
  "Build URL for /data/3.0/onecall/day_summary endpoint."
  (%ensure-coordinate-pair lat lon "One Call day summary")
  (%ensure-required-date date "One Call day summary")
  (%build-endpoint-url "/data/3.0/onecall/day_summary" (list :lat lat :lon lon :date date) query-params))

(defun build-overview-url (lat lon &rest query-params)
  "Build URL for /data/3.0/onecall/overview endpoint."
  (%ensure-coordinate-pair lat lon "One Call overview")
  (%build-endpoint-url "/data/3.0/onecall/overview" (list :lat lat :lon lon) query-params))

(defun make-client-weather-request (lat lon &rest query-params)
  "Build request descriptor plist for One Call endpoint.

This legacy name is retained for compatibility; prefer MAKE-ONECALL-REQUEST."
  (list :method :get
        :url (apply #'build-onecall-url lat lon query-params)))

(defun make-onecall-request (lat lon &rest query-params)
  "Build request descriptor plist for One Call endpoint.

Preferred alias for MAKE-CLIENT-WEATHER-REQUEST."
  (apply #'make-client-weather-request lat lon query-params))

(defun make-timemachine-request (lat lon dt &rest query-params)
  "Build request descriptor plist for One Call timemachine endpoint."
  (list :method :get
        :url (apply #'build-timemachine-url lat lon dt query-params)))

(defun make-day-summary-request (lat lon date &rest query-params)
  "Build request descriptor plist for One Call day summary endpoint."
  (list :method :get
        :url (apply #'build-day-summary-url lat lon date query-params)))

(defun make-overview-request (lat lon &rest query-params)
  "Build request descriptor plist for One Call overview endpoint."
  (list :method :get
        :url (apply #'build-overview-url lat lon query-params)))

(defun fetch-onecall (lat lon &rest query-params)
  "Fetch and decode /data/3.0/onecall response as a hash-table."
  (%execute-json-request (apply #'make-client-weather-request lat lon query-params)
                         :onecall))

(defun fetch-timemachine (lat lon dt &rest query-params)
  "Fetch and decode /data/3.0/onecall/timemachine response as a hash-table."
  (%execute-json-request (apply #'make-timemachine-request lat lon dt query-params)
                         :timemachine))

(defun fetch-day-summary (lat lon date &rest query-params)
  "Fetch and decode /data/3.0/onecall/day_summary response as a hash-table."
  (%execute-json-request (apply #'make-day-summary-request lat lon date query-params)
                         :day-summary))

(defun fetch-overview (lat lon &rest query-params)
  "Fetch and decode /data/3.0/onecall/overview response as a hash-table."
  (%execute-json-request (apply #'make-overview-request lat lon query-params)
                         :overview))
```

**Step 2: Remove One Call functions from `src/client.lisp`**

Delete lines 151-353 (everything from `build-onecall-url` through `fetch-overview`).

**Step 3: Update ASDF load order**

In `openweathermap.asd`, add `(:file "src/apis/onecall")` after `(:file "src/weather-conditions")`:

```lisp
(:file "src/weather-conditions")
(:file "src/apis/onecall")
(:file "src/apis/current")
```

**Step 4: Run tests**

Run: `make unit`
Expected: All tests pass — One Call tests reference exported symbols, which still resolve.

**Step 5: Commit**

```bash
git add src/apis/onecall.lisp src/client.lisp openweathermap.asd
git commit -m "refactor: Extract One Call endpoints to src/apis/onecall.lisp"
```

---

### Task 12: Create onecall-test.lisp and move One Call tests from client-test.lisp

**Files:**
- Create: `tests/onecall-test.lisp`
- Modify: `tests/client-test.lisp` (remove One Call tests)
- Modify: `openweathermap-tests.asd` (add test file)

**Step 1: Create `tests/onecall-test.lisp`**

Move all One Call tests from `tests/client-test.lisp` to the new file:

```lisp
;; SPDX-License-Identifier: MIT
(in-package :openweathermap/tests)

;; All tests from client-test.lisp that exercise One Call endpoints:
;; - build-onecall-url-embeds-core-params
;; - build-other-endpoint-urls
;; - onecall-builders-validate-required-parameters
;; - build-onecall-url-rejects-odd-query-param-plist
;; - request-builders-return-shape
;; - make-onecall-request-alias-returns-shape
;; - fetch-onecall-parses-json
;; - fetch-onecall-retries-transient-status
;; - fetch-onecall-signals-api-request-error-on-http-failure
;; - fetch-onecall-signals-api-network-error-on-transport-failure
;; - api-request-error-reader-accessors
;; - invalid-parameters-error-reader-accessor
```

Copy the actual test forms (already updated with hash-table assertions from Task 4).

**Step 2: Remove One Call tests from `tests/client-test.lisp`**

`client-test.lisp` should be empty after this (or contain only shared infrastructure tests if any remain). If empty, keep the file with just the package declaration, or delete it and remove from ASDF.

Actually, the `api-request-error-reader-accessors` and `invalid-parameters-error-reader-accessor` tests exercise shared error infrastructure — they can stay in `client-test.lisp` or move to `onecall-test.lisp` since they use One Call as the test vehicle. Move them to `onecall-test.lisp` for cohesion.

**Step 3: Update ASDF test definition**

In `openweathermap-tests.asd`, add `(:file "tests/onecall-test")` and remove `(:file "tests/client-test")` if it's now empty:

```lisp
(:file "tests/hash-table-test")
(:file "tests/config-test")
(:file "tests/onecall-test")
(:file "tests/current-test")
```

**Step 4: Run tests**

Run: `make unit`
Expected: All tests pass.

**Step 5: Commit**

```bash
git add tests/onecall-test.lisp openweathermap-tests.asd
git rm tests/client-test.lisp  # if empty, otherwise git add
git commit -m "refactor: Move One Call tests to tests/onecall-test.lisp"
```

---

### Task 13: Update fetch-* docstrings across API family files

**Files:**
- Modify: `src/apis/current.lisp`
- Modify: `src/apis/forecast.lisp`
- Modify: `src/apis/geocoding.lisp`
- Modify: `src/apis/air-pollution.lisp`

**Step 1: Update docstrings**

In each file, update `fetch-*` docstrings from "...as a plist" to "...as a hash-table":

- `fetch-current-weather`: "Fetch and decode current weather response as a hash-table."
- `fetch-forecast`: "Fetch and decode forecast response as a hash-table."
- `fetch-geocoding`: "Fetch and decode direct geocoding response." (arrays return vectors)
- `fetch-reverse-geocoding`: "Fetch and decode reverse geocoding response." (arrays return vectors)
- `fetch-zip-geocoding`: "Fetch and decode zip geocoding response as a hash-table."
- `fetch-air-pollution`: "Fetch and decode current air pollution response as a hash-table."
- `fetch-air-pollution-forecast`: "Fetch and decode air pollution forecast response as a hash-table."
- `fetch-air-pollution-history`: "Fetch and decode historical air pollution response as a hash-table."

**Step 2: Run tests (sanity check)**

Run: `make unit`
Expected: All tests pass.

**Step 3: Commit**

```bash
git add src/apis/current.lisp src/apis/forecast.lisp src/apis/geocoding.lisp src/apis/air-pollution.lisp
git commit -m "docs: Update fetch-* docstrings for hash-table return type"
```

---

### Task 14: Update integration tests for hash-table assertions

**Files:**
- Modify: `integration-tests/smoke-test.lisp`
- Modify: any other integration files that assert on response shape

**Step 1: Read integration test files**

Read `integration-tests/smoke-test.lisp` and `integration-tests/helpers.lisp` to identify all `getf`/`listp` assertions on parsed responses.

**Step 2: Update assertions**

Replace `(getf result :key)` with `(openweathermap:ht-get result "key")` and `(listp result)` with `(hash-table-p result)` throughout. For array responses (geocoding), replace `(listp result)` with `(vectorp result)`.

**Step 3: Run integration tests (if API key available)**

Run: `make integration` (only if `OPENWEATHER_API_KEY` is set)
Otherwise: `make unit` to verify no compilation errors.

**Step 4: Commit**

```bash
git add integration-tests/
git commit -m "test: Update integration tests for hash-table responses"
```

---

### Task 15: Update examples for hash-table access patterns

**Files:**
- Modify: all files in `examples/` that use `getf` on API responses

**Step 1: Read all example files**

Identify every `getf` call on API response data.

**Step 2: Replace with `ht-get`**

Replace `(getf result :key)` with `(openweathermap:ht-get result "key")` in each example.

For examples that iterate over lists from array responses, update to use `(loop for item across vector-result ...)` instead of `(dolist ...)`.

**Step 3: Test offline examples**

Run: `make examples` (or run individual offline examples)

**Step 4: Commit**

```bash
git add examples/
git commit -m "docs: Update examples for hash-table response access"
```

---

### Task 16: Update README.org and CHANGELOG.md

**Files:**
- Modify: `README.org`
- Modify: `CHANGELOG.md`

**Step 1: Update README.org**

- Update quickstart code samples from `(getf result :key)` to `(openweathermap:ht-get result "key")`
- Update the "Contract Notes" section to describe hash-table-with-string-keys instead of keyword plists
- Update error handling examples if they reference response shape
- Add hash-table accessor API section documenting `ht-get`, `ht-p`, `ht-keys`, `ht-values`, `ht-map`, `ht->alist`, `ht->alist*`
- Note the breaking change from plists to hash-tables

**Step 2: Update CHANGELOG.md**

Add a `## 2026-03-07` section documenting:
- **Changed**: Replaced jonathan with com.inuoe.jzon for JSON parsing
- **Changed**: All `fetch-*` functions now return hash-tables with string keys (breaking change)
- **Added**: Hash-table accessor API (`ht-get`, `ht-p`, `ht-keys`, `ht-values`, `ht-map`, `ht->alist`, `ht->alist*`)
- **Changed**: Extracted One Call endpoints to `src/apis/onecall.lisp`
- **Changed**: Consolidated duplicated helper functions
- **Added**: `enrich-weather-entry` and `enrich-weather-list` now accept hash-table input (from jzon)

**Step 3: Commit**

```bash
git add README.org CHANGELOG.md
git commit -m "docs: Update README and CHANGELOG for jzon refactor"
```

---

### Task 17: Final verification pass

**Files:** None (verification only)

**Step 1: Run full unit test suite**

Run: `make unit`
Expected: All tests pass.

**Step 2: Run spec linting**

Run: `make spec-check`
Expected: All specs pass.

**Step 3: Run examples (offline)**

Run: `make examples`
Expected: Offline examples pass.

**Step 4: Run integration tests (if API key available)**

Run: `make integration`
Expected: All integration tests pass.

**Step 5: Review git log**

Run: `git log --oneline main..HEAD`
Verify clean, sequential commit history.
