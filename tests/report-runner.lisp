;; SPDX-License-Identifier: MIT
;; Concise test report runner for CI and tooling.
;; Outputs: TOTAL line + failure explanations.
(in-package :openweathermap/tests)

(defun run-tests-report ()
  "Run the test suite and print a concise pass/fail report."
  (let* ((results (run 'openweathermap-suite))
         (status (results-status results))
         (pass-count 0)
         (fail-count 0))
    (labels ((walk (r)
               (cond
                 ((listp r) (mapc #'walk r))
                 ((string= "TEST-PASSED" (symbol-name (type-of r)))
                  (incf pass-count))
                 ((search "FAILURE" (symbol-name (type-of r)))
                  (incf fail-count)))))
      (walk results))
    (format t "~&TOTAL: ~D passed, ~D failed~%" pass-count fail-count)
    (unless status
      (let ((explanation (with-output-to-string (*test-dribble*)
                           (explain! results))))
        (write-string explanation))
      (uiop:quit 1))))
