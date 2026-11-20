(ns plauna.db-migration
  "Copy SQLite into a staged, empty MariaDB database and publish the new startup configuration.
   Flyway prepares the schema first. The data copy and row counts run in one InnoDB transaction,
   with rows streamed from a single SQLite snapshot and inserted in chunks."
  (:require [clojure.java.io :as io]
            [clojure.string :as string]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs :refer [as-unqualified-lower-maps]]
            [plauna.core.email :as core-email]
            [plauna.database :as db]
            [plauna.db-config :as db-cfg]
            [plauna.files :as files]
            [taoensso.telemere :as t])
  (:import (org.flywaydb.core Flyway)
           (com.zaxxer.hikari HikariDataSource HikariConfig)))

(set! *warn-on-reflection* true)

;; Tables in insertion order — parents before children. Every table both migration sets create must be
;; listed here, or its data silently stays behind in SQLite.
(def migration-order
  ["preferences" "contacts" "categories" "category_training_preferences"
   "auth_providers" "headers" "connections" "bodies" "communications"
   "metadata" "oauth_tokens" "parse_batches" "parse_batch_emails" "parse_failures"
   "category_folder_watermarks"
   "training_tokens" "category_scores"])

(def insert-batch-rows 200)

(def insert-batch-chars
  "Characters of row data per INSERT statement: MariaDB refuses statements above max_allowed_packet
   (16 MB by default), and bodies rows can be large."
  (* 3 1024 1024))

(defn sqlite-ds
  ([] (sqlite-ds (files/path-to-db-file)))
  ([path]
   (jdbc/get-datasource
    {:jdbcUrl (str "jdbc:sqlite:" path "?busy_timeout=10000&journal_mode=WAL")})))

(defn- mariadb-ds ^HikariDataSource [{:keys [user password] :as cfg}]
  (let [hcfg (HikariConfig.)]
    (.setJdbcUrl hcfg (db/mariadb-jdbc-url cfg))
    (.setUsername hcfg user)
    (.setPassword hcfg (or password ""))
    (.setMaximumPoolSize hcfg 5)
    (.setConnectionTimeout hcfg 15000)
    (HikariDataSource. hcfg)))

(defn- run-flyway! [^HikariDataSource pool]
  (.migrate
   (.load (doto (Flyway/configure)
            (.dataSource pool)
            (.locations ^"[Ljava.lang.String;"
                        (into-array String ["classpath:db/migration/mariadb"]))))))

(defn insert-sql
  "Insert a batch. A duplicate key or rejected row aborts the transaction."
  [table cols row-count]
  (let [placeholders (str "(" (string/join ", " (repeat (count cols) "?")) ")")]
    (str "INSERT INTO " table
         " (" (string/join ", " cols) ")"
         " VALUES " (string/join ", " (repeat row-count placeholders)))))

(defn row-values
  "The values of row for cols. A Message-ID that SQLite stored with non-ASCII characters (before
   core-email/storable-message-id existed) is converted, so MariaDB's ASCII columns accept it - in every
   table alike, which keeps the references between them intact."
  [cols row]
  (map (fn [col] (let [value (get row (keyword col))]
                   (if (= "message_id" col) (core-email/storable-message-id value) value)))
       cols))

(def ^:private source-row-options
  ;; Unqualified, lower-case column keys. next.jdbc builds plan rows with the builder given to `plan`
  ;; itself (datafiable-row ignores a builder in its own opts), so the SAME options go to both calls.
  {:builder-fn as-unqualified-lower-maps})

(defn source-rows
  "Stream the rows of table from ds as plain maps with unqualified lower-case keys, without holding
   the table in memory: `reduce` over the result to process them."
  [ds table]
  (eduction (map (fn [row] (rs/datafiable-row row ds source-row-options)))
            (jdbc/plan ds [(str "SELECT * FROM " table)] source-row-options)))

(defn- table-count [ds table]
  (long (or (:count (jdbc/execute-one! ds [(str "SELECT COUNT(*) AS count FROM " table)] {:builder-fn as-unqualified-lower-maps})) 0)))

(defn table-counts
  "Row counts of the given tables in ds, as {table count}. A table that cannot be counted (missing in
   an old schema) maps to nil."
  [ds tables]
  (into {} (for [table tables]
             [table (try (table-count ds table) (catch Exception _ nil))])))

(defn- row-chars [row]
  (reduce + 0 (map #(count (str %)) (vals row))))

(defn- migrate-table!
  "Stream one source table into the empty destination and verify its row count."
  [src dst table]
  (t/log! :info ["Migrating" table])
  (let [total (volatile! 0)
        flush! (fn [rows]
                 (when (seq rows)
                   (let [cols (map name (keys (first rows)))]
                     (jdbc/execute! dst (into [(insert-sql table cols (count rows))]
                                              (mapcat #(row-values cols %) rows))))))
        pending (reduce (fn [{:keys [rows chars]} m]
                          (let [rows (conj rows m)
                                chars (+ chars (row-chars m))]
                            (vswap! total inc)
                            (if (or (>= (count rows) insert-batch-rows) (>= chars insert-batch-chars))
                              (do (flush! rows) {:rows [] :chars 0})
                              {:rows rows :chars chars})))
                        {:rows [] :chars 0}
                        (source-rows src table))]
    (flush! (:rows pending))
    (let [inserted (table-count dst table)]
      (when-not (= @total inserted)
        (throw (ex-info (str "Row count verification failed for " table ": expected " @total ", found " inserted ".")
                        {:table table :source-count @total :target-count inserted})))
      {:total @total :inserted inserted})))

(defn- require-empty-target! [dst]
  (when-let [table (some (fn [table]
                           (when (jdbc/execute-one! dst [(str "SELECT 1 FROM " table " LIMIT 1")])
                             table))
                         migration-order)]
    (throw (ex-info (str "MariaDB already contains data in " table ". Use an empty database for the copy.")
                    {:table table}))))

(defn- require-transactional-target! [dst]
  (let [engines (into {} (map (juxt :table_name :engine))
                      (jdbc/execute! dst ["SELECT TABLE_NAME, ENGINE FROM information_schema.TABLES WHERE TABLE_SCHEMA = DATABASE()"]
                                     source-row-options))]
    (when-let [table (first (remove #(= "InnoDB" (get engines %)) migration-order))]
      (throw (ex-info (str "MariaDB table " table " must use InnoDB for the migration.")
                      {:table table})))))

(defn- copy-and-verify! [dst]
  (jdbc/with-transaction [src (sqlite-ds)]
    (jdbc/with-transaction [target dst {:isolation :serializable}]
      ;; Reject silent truncation and keep foreign-key checks on even with relaxed server defaults.
      (jdbc/execute! target ["SET SESSION sql_mode = CONCAT_WS(',', NULLIF(@@SESSION.sql_mode, ''), 'STRICT_ALL_TABLES', 'NO_AUTO_VALUE_ON_ZERO'), foreign_key_checks = 1, unique_checks = 1"])
      (require-empty-target! target)
      (reduce (fn [counts table]
                (assoc counts table (migrate-table! src target table)))
              {}
              migration-order))))

(defn migrate!
  "Prepare the staged target, pause SQLite writers, then copy, verify and publish in that order.
   Startup remains on SQLite until the atomic config update after the MariaDB commit."
  [pause!]
  (try
    (when-not (= :sqlite (db/db-type))
      (throw (ex-info "Migration requires SQLite to be the active database." {})))
    (let [cfg (db-cfg/migration-target)]
      (when-not cfg
        (throw (ex-info "Save a MariaDB migration target first." {})))
      (when-not (.isFile (io/file (files/path-to-db-file)))
        (throw (ex-info "The SQLite source file does not exist." {})))
      (t/log! :info "Starting SQLite → MariaDB migration.")
      (let [counts (with-open [dst (mariadb-ds cfg)]
                     (run-flyway! dst)
                     (require-transactional-target! dst)
                     (require-empty-target! dst)
                     (pause!)
                     (copy-and-verify! dst))]
        (db-cfg/activate-migration! cfg)
        (t/log! :info ["Migration verified. MariaDB will be used on the next start. Row counts:" counts])
        {:ok true :counts counts}))
    (catch Exception e
      (t/log! :error ["Migration failed:" (.getMessage e)])
      {:ok false :error (.getMessage e)})))

(defn test-connection!
  "Try to open one connection to the configured MariaDB. Returns {:ok true} or {:ok false :error message}."
  [{:keys [host port name user password ssl-mode]}]
  (try
    ;; With the configured sslMode: a test without it would pass for a config that fails at startup.
    (with-open [ds (mariadb-ds {:host host :port port :name name :user user :password password :ssl-mode ssl-mode})]
      (jdbc/execute-one! ds ["SELECT 1"])
      {:ok true})
    (catch Exception e
      {:ok false :error (.getMessage e)})))
