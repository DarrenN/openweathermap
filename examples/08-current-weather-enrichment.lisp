;; SPDX-License-Identifier: MIT
(load (merge-pathnames "common-loader.lisp" *load-truename*))

(in-package :openweathermap)

(let ((api-key (uiop:getenv "OPENWEATHER_API_KEY")))
  (unless (and api-key (> (length api-key) 0))
    (error "Set OPENWEATHER_API_KEY before running this example."))
  (configure-api-key api-key))

(let* ((current (fetch-current-weather :q "London" :units :metric :lang "en"))
       (weather-vec (ht-get current "weather")))
  (unless (and (vectorp weather-vec) (> (length weather-vec) 0))
    (error "Current weather response did not include a non-empty weather vector. Top-level keys: ~S"
           (ht-keys current)))
  (let* ((primary (aref weather-vec 0))
         (enriched (enrich-weather-entry primary)))
    (format t "~&Current weather primary entry: ~S~%~%" primary)
    (format t "Enriched primary entry: ~S~%" enriched)))
