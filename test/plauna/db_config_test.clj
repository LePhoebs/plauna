(ns plauna.db-config-test
  (:require [clojure.test :refer :all]
            [clojure.java.io :as io]
            [plauna.db-config :as db-cfg]))

(deftest a-configuration-that-asks-for-sqlite-stops-the-start
  (with-redefs [db-cfg/read-file (constantly {:type :sqlite})]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"SQLite is no longer supported" (db-cfg/load-config))))
  (with-redefs [db-cfg/read-file (constantly nil)
                db-cfg/env-str {"PLAUNA_DB_TYPE" " SQLite "}]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"PLAUNA_DB_TYPE" (db-cfg/load-config)))))

(deftest environment-variables-override-the-file
  (with-redefs [db-cfg/read-file (constantly {:type :mariadb :host "from-file" :name "mail" :port 3307})
                db-cfg/env-str {"PLAUNA_DB_HOST" "from-env"}]
    (is (= {:host "from-env" :port 3307 :name "mail" :user "plauna" :password ""
            :startup-timeout-seconds nil :ssl-mode nil}
           (db-cfg/load-config))))
  (with-redefs [db-cfg/read-file (constantly nil)
                db-cfg/env-str {}]
    (is (= "localhost" (:host (db-cfg/load-config))) "Without any configuration the defaults apply")))

(deftest an-unreadable-configuration-is-an-error-not-a-missing-file
  (let [file (java.io.File/createTempFile "db-config" ".edn")]
    (try
      (spit file "{:host")
      (with-redefs [db-cfg/config-file-path (constantly (str file))]
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"cannot be read" (db-cfg/read-file))))
      (finally (io/delete-file file true)))))

(deftest the-configuration-is-replaced-in-one-step
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory "db-config" (make-array java.nio.file.attribute.FileAttribute 0)))
        path (str (io/file dir "db-config.edn"))]
    (try
      (with-redefs [db-cfg/config-file-path (constantly path)]
        (db-cfg/save-config! {:host "db" :port 3306 :unrelated true})
        (is (= {:host "db" :port 3306} (db-cfg/read-file)) "Only the connection settings are written")
        (is (= ["db-config.edn"] (map #(.getName ^java.io.File %) (.listFiles dir))) "No temporary file is left behind"))
      (finally (run! #(io/delete-file % true) (reverse (file-seq dir)))))))
