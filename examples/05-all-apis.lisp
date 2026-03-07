;; SPDX-License-Identifier: MIT
(load (merge-pathnames "common-loader.lisp" *load-truename*))

(in-package :openweathermap)

(let ((api-key (uiop:getenv "OPENWEATHER_API_KEY")))
  (unless (and api-key (> (length api-key) 0))
    (error "Set OPENWEATHER_API_KEY before running this example."))
  (configure-api-key api-key))

(format t "~&Running all API examples...~%")

(let ((current (fetch-current-weather :q "London" :units :metric :lang "en")))
  (format t "Current: city=~A~%" (ht-get current "name")))

(let ((forecast (fetch-forecast :q "London" :units :metric :cnt 2)))
  (format t "Forecast: entries=~A~%"
          (length (ht-get forecast "list"))))

(let* ((geocoding (fetch-geocoding "New York" :limit 1))
       (first-item (aref geocoding 0)))
  (format t "Geocoding: name=~A lat=~F lon=~F~%"
          (ht-get first-item "name")
          (ht-get first-item "lat")
          (ht-get first-item "lon")))

(let ((air (fetch-air-pollution 40.7128 -74.0060)))
  (format t "Air Pollution: list-count=~A~%"
          (length (ht-get air "list"))))

(let ((onecall (fetch-onecall 40.7128 -74.0060 :units :metric :exclude "minutely,alerts")))
  (format t "OneCall: timezone=~A~%" (ht-get onecall "timezone")))

(let ((tile (fetch-weather-tile :temp_new 3 2 3 :opacity 0.9)))
  (format t "Maps: tile-bytes/chars=~A~%" (length tile)))

(format t "~&Done.~%")
