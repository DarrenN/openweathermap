;; SPDX-License-Identifier: MIT
(asdf:defsystem "openweathermap"
  :description "Common Lisp client for OpenWeatherMap APIs"
  :author "DarrenN"
  :license "MIT"
  :version "0.1.0"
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
   (:file "src/openweathermap")))
