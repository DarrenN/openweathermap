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
