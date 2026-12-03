(ns plauna.test-db
  "A throwaway MariaDB database for the tests that need a real one. The server comes from
   scripts/test-with-mariadb.sh (or any MariaDB named by the PLAUNA_TEST_DB_* variables); every
   fixture run gets an empty database of its own, migrated by Flyway and dropped afterwards."
  (:require [next.jdbc :as jdbc]
            [plauna.database :as db]))

(defn- env [k default]
  (let [v (System/getenv k)]
    (if (or (nil? v) (= "" v)) default v)))

(defn- server-config []
  {:type :mariadb
   :host (env "PLAUNA_TEST_DB_HOST" "127.0.0.1")
   :port (parse-long (env "PLAUNA_TEST_DB_PORT" "3306"))
   :user (env "PLAUNA_TEST_DB_USER" "plauna")
   :password (env "PLAUNA_TEST_DB_PASSWORD" "plauna")
   :startup-timeout-seconds 5})

(defn- execute-on-server! [cfg sql]
  (jdbc/execute! (jdbc/get-datasource {:jdbcUrl (db/mariadb-jdbc-url (assoc cfg :name ""))
                                       :user (:user cfg) :password (:password cfg)})
                 [sql]))

(defn with-fresh-db
  "Run f against an empty, migrated database of its own, dropped afterwards."
  [f]
  (let [cfg (server-config)
        name (str "plauna_test_" (subs (str (random-uuid)) 0 8))]
    (execute-on-server! cfg (str "CREATE DATABASE " name " CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci"))
    (try
      (db/setup-db! (assoc cfg :name name))
      (db/create-db)
      (f)
      (finally
        (db/close-pool!)
        (execute-on-server! cfg (str "DROP DATABASE IF EXISTS " name))))))
