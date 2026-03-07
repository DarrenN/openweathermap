;; SPDX-License-Identifier: MIT
(load (merge-pathnames "common-loader.lisp" *load-truename*))

(in-package :openweathermap)

(let ((api-key (uiop:getenv "OPENWEATHER_API_KEY")))
  (unless (and api-key (> (length api-key) 0))
    (error "Set OPENWEATHER_API_KEY before running this example."))
  (configure-api-key api-key))

(let* ((result (fetch-geocoding "New York" :limit 1))
       (first-item (aref result 0)))
  (format t "~&Name: ~A~%"
          (ht-get first-item "name"))
  (format t "Lat/Lon: ~F, ~F~%"
          (ht-get first-item "lat")
          (ht-get first-item "lon")))
