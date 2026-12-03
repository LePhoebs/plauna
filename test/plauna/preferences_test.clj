(ns plauna.preferences-test
  (:require [plauna.preferences :as sut]
            [plauna.settings :as settings]
            [clojure.core.cache :as c]
            [clojure.test :as t]))

(defn return-fn-for-preferences
  "Make every setting read return returns from now on (until the next call or the end of the test run)."
  [returns]
  (alter-var-root #'settings/fetch-setting (constantly (fn [_] returns))))

(def ^:private real-fetch-setting settings/fetch-setting)

(t/use-fixtures :each (fn [test]
                        (try (test)
                             (finally (alter-var-root #'settings/fetch-setting (constantly real-fetch-setting))
                                      (swap! sut/cache (fn [_] (c/ttl-cache-factory {} :ttl 6000)))))))

(t/deftest fetch-returns-default
  (swap! sut/cache (fn [_] (c/ttl-cache-factory {} :ttl 1)))
  (return-fn-for-preferences nil)
  (t/is (= (sut/log-level) :info)))

(t/deftest fetch-returns-string
  (swap! sut/cache (fn [_] (c/ttl-cache-factory {} :ttl 1)))
  (return-fn-for-preferences ":debug")
  (t/is (= (sut/log-level) :debug)))

(t/deftest fetch-returns-double
  (swap! sut/cache (fn [_] (c/ttl-cache-factory {} :ttl 1)))
  (return-fn-for-preferences "0.01")
  (t/is (= (sut/categorization-threshold) 0.01)))

(t/deftest categorization-model-supports-new-and-legacy-setting-values
  (t/is (= "naive-bayes" (sut/canonical-categorization-model nil)))
  (t/is (= "naive-bayes" (sut/canonical-categorization-model "NAIVEBAYES")))
  (t/is (= "maxent" (sut/canonical-categorization-model "MAXENT")))
  (t/is (= "maxent-qn" (sut/canonical-categorization-model "MAXENT_QN")))
  (t/is (= "maxent-qn" (sut/canonical-categorization-model "maxent-qn"))))

(t/deftest scheduled-training-preferences-return-validated-string-values
  (swap! sut/cache (fn [_] (c/ttl-cache-factory {} :ttl 1)))
  (return-fn-for-preferences "03:30")
  (t/is (= "03:30" (sut/automatic-training-time)))
  (swap! sut/cache (fn [_] (c/ttl-cache-factory {} :ttl 1)))
  (return-fn-for-preferences "Europe/Berlin")
  (t/is (= "Europe/Berlin" (sut/time-zone)))
  (t/is (= (java.time.ZoneId/of "Europe/Berlin") (sut/zone-id))))

(t/deftest category-folder-scan-interval-defaults-to-five-minutes-and-can-be-turned-off
  (swap! sut/cache (fn [_] (c/ttl-cache-factory {} :ttl 1)))
  (return-fn-for-preferences nil)
  (t/is (= 300 (sut/category-folder-scan-interval)))
  (swap! sut/cache (fn [_] (c/ttl-cache-factory {} :ttl 1)))
  (return-fn-for-preferences "0")
  (t/is (= 0 (sut/category-folder-scan-interval)) "0 is a value, not a missing setting"))

(t/deftest settings-json-is-readable-by-its-owner-only
  ;; It holds the session-cookie key and the mTLS proxy secret.
  (let [dir (java.nio.file.Files/createTempDirectory "plauna-settings" (make-array java.nio.file.attribute.FileAttribute 0))
        path (str dir "/settings.json")
        permissions #(java.nio.file.attribute.PosixFilePermissions/toString
                      (java.nio.file.Files/getPosixFilePermissions (.toPath (java.io.File. ^String path)) (make-array java.nio.file.LinkOption 0)))]
    (with-redefs-fn {#'plauna.settings/settings-path (constantly path)}
      (fn []
        (spit path "{}")
        (java.nio.file.Files/setPosixFilePermissions (.toPath (java.io.File. path)) (java.nio.file.attribute.PosixFilePermissions/fromString "rw-r--r--"))
        (plauna.settings/save-settings! {:session-key "k"})
        (t/is (= "rw-------" (permissions)))
        (t/is (= {:session-key "k"} (cheshire.core/parse-string (slurp path) true)))
        (t/is (= ["settings.json"] (vec (.list (.toFile dir)))) "No temporary file is left behind")))))
