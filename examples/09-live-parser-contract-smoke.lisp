;; SPDX-License-Identifier: MIT
(load (merge-pathnames "common-loader.lisp" *load-truename*))

(in-package :openweathermap)

(defun %fail (control &rest args)
  "Signal a formatted error using CONTROL and ARGS."
  (error (apply #'format nil control args)))

(defun %assert (condition control &rest args)
  "Signal an error when CONDITION is false."
  (unless condition
    (apply #'%fail control args)))

(defun %ensure-hash-table-json-shape (value label)
  "Recursively validate decoded JSON uses hash-tables (objects) and vectors (arrays)."
  (cond
    ((hash-table-p value)
     (maphash (lambda (k v)
                (%assert (stringp k)
                         "~A contains non-string key ~S."
                         label k)
                (%ensure-hash-table-json-shape v (format nil "~A[\"~A\"]" label k)))
              value))
    ((stringp value) t)
    ((vectorp value)
     (loop for item across value
           for index from 0
           do (%ensure-hash-table-json-shape item (format nil "~A[~D]" label index))))
    (t t))
  t)

(defun %require-string (value label)
  "Ensure VALUE is a non-empty string."
  (%assert (and (stringp value) (> (length value) 0))
           "~A must be a non-empty string, got ~S."
           label
           value))

(defun %run-live-step (label thunk)
  "Execute THUNK and provide structured API error output on failure."
  (format t "~&[LIVE] ~A~%" label)
  (handler-case
      (funcall thunk)
    (api-request-error (err)
      (%fail "~A failed (status=~A endpoint=~A): ~A"
             label
             (api-request-error-status-code err)
             (api-request-error-endpoint err)
             (api-request-error-message err)))))

(let ((api-key (uiop:getenv "OPENWEATHER_API_KEY")))
  (%assert (and api-key (> (length api-key) 0))
           "Set OPENWEATHER_API_KEY before running this example.")
  (configure-api-key api-key))

(let* ((lat 40.7128)
       (lon -74.0060)
       (onecall-request (make-onecall-request lat lon
                                              :units :metric
                                              :exclude "minutely,alerts"))
       (onecall-url (getf onecall-request :url)))
  (format t "~&One Call request URL (make-onecall-request): ~A~%" onecall-url)
  (%assert (search "appid=" onecall-url)
           "One Call request URL does not include appid query parameter."))

(let* ((current (%run-live-step
                 "Current Weather"
                 (lambda ()
                   (fetch-current-weather :q "London" :units :metric :lang "en"))))
       (weather-vec (ht-get current "weather"))
       (primary-weather (aref weather-vec 0))
       (enriched (enrich-weather-entry primary-weather)))
  (%ensure-hash-table-json-shape current "current")
  (%require-string (ht-get current "name") "current[\"name\"]")
  (%assert (vectorp weather-vec) "current[\"weather\"] must be a vector, got ~S." weather-vec)
  (%assert (> (length weather-vec) 0) "current[\"weather\"] must be non-empty.")
  (%require-string (ht-get primary-weather "description") "current[\"weather\"][0][\"description\"]")
  (%require-string (ht-get primary-weather "icon") "current[\"weather\"][0][\"icon\"]")
  (%assert (numberp (ht-get current "main" "temp"))
           "current[\"main\"][\"temp\"] must be numeric.")
  (%require-string (getf enriched :icon-url) "enriched.:icon-url")
  (format t "  City: ~A, Temp: ~A C, Icon: ~A~%"
          (ht-get current "name")
          (ht-get current "main" "temp")
          (ht-get primary-weather "icon")))

(let* ((forecast (%run-live-step
                  "Forecast"
                  (lambda ()
                    (fetch-forecast :q "London" :units :metric :cnt 2))))
       (entries (ht-get forecast "list"))
       (first-entry (aref entries 0)))
  (%ensure-hash-table-json-shape forecast "forecast")
  (%assert (vectorp entries) "forecast[\"list\"] must be a vector, got ~S." entries)
  (%assert (> (length entries) 0) "forecast[\"list\"] must be non-empty.")
  (%assert (integerp (ht-get first-entry "dt"))
           "forecast[\"list\"][0][\"dt\"] must be an integer.")
  (%require-string (ht-get first-entry "dt_txt") "forecast[\"list\"][0][\"dt_txt\"]")
  (%assert (numberp (ht-get first-entry "main" "temp"))
           "forecast[\"list\"][0][\"main\"][\"temp\"] must be numeric.")
  (format t "  Forecast entries: ~D, First dt_txt: ~A~%"
          (length entries)
          (ht-get first-entry "dt_txt")))

(let* ((geocoding (%run-live-step
                   "Direct Geocoding"
                   (lambda ()
                     (fetch-geocoding "New York" :limit 1))))
       (first-item (aref geocoding 0)))
  (%assert (and (vectorp geocoding) (> (length geocoding) 0))
           "geocoding response must be a non-empty vector.")
  (%require-string (ht-get first-item "name") "geocoding[0][\"name\"]")
  (%assert (realp (ht-get first-item "lat"))
           "geocoding[0][\"lat\"] must be numeric.")
  (%assert (realp (ht-get first-item "lon"))
           "geocoding[0][\"lon\"] must be numeric.")
  (format t "  Geocoding top match: ~A (~A, ~A)~%"
          (ht-get first-item "name")
          (ht-get first-item "lat")
          (ht-get first-item "lon")))

(let* ((onecall (%run-live-step
                 "One Call"
                 (lambda ()
                   (fetch-onecall 40.7128 -74.0060
                                  :units :metric
                                  :exclude "minutely,alerts"))))
       (current-block (ht-get onecall "current"))
       (current-weather (ht-get current-block "weather"))
       (primary-weather (aref current-weather 0)))
  (%ensure-hash-table-json-shape onecall "onecall")
  (%require-string (ht-get onecall "timezone") "onecall[\"timezone\"]")
  (%assert (hash-table-p current-block)
           "onecall[\"current\"] must be a hash-table, got ~S."
           current-block)
  (%assert (and (vectorp current-weather) (> (length current-weather) 0))
           "onecall[\"current\"][\"weather\"] must be a non-empty vector.")
  (%require-string (ht-get primary-weather "description")
                   "onecall[\"current\"][\"weather\"][0][\"description\"]")
  (format t "  One Call timezone: ~A~%" (ht-get onecall "timezone")))

(let* ((air (%run-live-step
             "Air Pollution"
             (lambda ()
               (fetch-air-pollution 40.7128 -74.0060))))
       (air-list (ht-get air "list"))
       (first-item (aref air-list 0)))
  (%ensure-hash-table-json-shape air "air")
  (%assert (and (vectorp air-list) (> (length air-list) 0))
           "air[\"list\"] must be a non-empty vector.")
  (%assert (hash-table-p (ht-get first-item "components"))
           "air[\"list\"][0][\"components\"] must be a hash-table.")
  (%assert (integerp (ht-get first-item "main" "aqi"))
           "air[\"list\"][0][\"main\"][\"aqi\"] must be an integer.")
  (format t "  AQI: ~A~%" (ht-get first-item "main" "aqi")))

(format t "~&Live parser and ergonomics smoke checks passed.~%")
