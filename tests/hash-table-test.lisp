;; SPDX-License-Identifier: MIT
(in-package :openweathermap/tests)

(in-suite openweathermap-suite)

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

(test ht-get-nil-value-is-ambiguous
  ;; ht-get returns NIL for both a missing key and a key storing NIL (JSON null).
  ;; Use GETHASH directly when presence must be distinguished from null.
  (let ((ht (make-hash-table :test #'equal)))
    (setf (gethash "present" ht) nil)
    (is (null (openweathermap:ht-get ht "present")))
    (is (null (openweathermap:ht-get ht "absent")))))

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
