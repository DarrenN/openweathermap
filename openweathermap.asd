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
