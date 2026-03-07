;; SPDX-License-Identifier: MIT
(in-package :openweathermap)

(defun ht-p (value)
  "Return true when VALUE is a hash-table."
  (hash-table-p value))

(defun ht-get (hash-table &rest keys)
  "Access nested hash-table values by successive string KEYS.
Returns NIL when any key is missing or when an intermediate value is not a hash-table.
NOTE: Returns NIL for both a missing key and a key whose value is NIL (JSON null).
Use GETHASH directly with its second return value when you must distinguish these cases."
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
    ((stringp value) value)
    ((vectorp value)
     (map 'list #'%recursive-alist-convert value))
    (t value)))

(defun ht->alist* (hash-table)
  "Recursively convert HASH-TABLE (and nested hash-tables/vectors) to alists/lists."
  (%recursive-alist-convert hash-table))
