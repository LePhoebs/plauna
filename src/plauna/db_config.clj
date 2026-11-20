(ns plauna.db-config
  "Reads and writes the database configuration from {data-dir}/db-config.edn.
   A web migration stages its target in the file and publishes it only after a verified copy.
   For direct database configuration, environment variables override the file.
   The config file must live outside the database (no chicken-and-egg problem)."
  (:require [clojure.java.io :as io]
            [clojure.tools.reader.edn :as edn]
            [plauna.files :as files]
            [taoensso.telemere :as t])
  (:import [java.io FileOutputStream]
           [java.nio.charset StandardCharsets]
           [java.nio.file CopyOption Files StandardCopyOption]
           [java.nio.file.attribute FileAttribute]))

(def ^:private config-filename "db-config.edn")
(def ^:private config-lock (Object.))

(defn config-file-path []
  (str (io/file (files/file-dir) config-filename)))

(defn read-file
  "The settings stored in db-config.edn, without the environment overrides, or nil when there is no
   such file. A file that exists but cannot be read is an error, not a missing file: treating it as
   missing would start Plauna on SQLite - an old or empty data set - instead of the configured MariaDB."
  []
  (let [f (io/file (config-file-path))]
    (when (.exists f)
      (let [parsed (try (edn/read-string (slurp f))
                        (catch Exception e
                          (throw (ex-info (str "The database configuration " (config-file-path) " cannot be read (" (.getMessage e) "). Fix or remove it, then start Plauna again.")
                                          {:path (config-file-path)} e))))]
        (when-not (or (nil? parsed) (map? parsed))
          (throw (ex-info (str "The database configuration " (config-file-path) " must contain a map.") {:path (config-file-path)})))
        parsed))))

(defn- env-str [k] (let [v (System/getenv k)] (when-not (clojure.string/blank? v) v)))

(defn- database-type [value source]
  (when-let [type (some-> value name clojure.string/trim clojure.string/lower-case not-empty keyword)]
    (if (#{:sqlite :mariadb} type)
      type
      (throw (ex-info (str "Unknown database type \"" (name value) "\" in " source " - use mariadb or sqlite.")
                      {:type value})))))

(defn- mariadb-config [cfg env]
  {:type :mariadb
   :host (or (env "PLAUNA_DB_HOST") (:host cfg) "localhost")
   :port (or (some-> (env "PLAUNA_DB_PORT") Integer/parseInt) (:port cfg) 3306)
   :name (or (env "PLAUNA_DB_NAME") (:name cfg) "plauna")
   :user (or (env "PLAUNA_DB_USER") (:user cfg) "plauna")
   :password (or (env "PLAUNA_DB_PASSWORD") (:password cfg) "")
   :startup-timeout-seconds (or (some-> (env "PLAUNA_DB_STARTUP_TIMEOUT") Integer/parseInt)
                               (:startup-timeout-seconds cfg))
   :ssl-mode (or (env "PLAUNA_DB_SSL_MODE") (:ssl-mode cfg))})

(defn- staged-target [file]
  (when (contains? file :migration-target)
    (let [target (:migration-target file)]
      (when-not (and (= :sqlite (:type file)) (map? target) (= :mariadb (:type target)))
        (throw (ex-info "Invalid staged MariaDB migration configuration." {:path (config-file-path)})))
      (mariadb-config target (constantly nil)))))

(defn migration-target
  "The saved MariaDB destination for a pending web migration."
  []
  (staged-target (read-file)))

(defn verified-migration? []
  (true? (:migration-verified? (read-file))))

(defn load-config
  "Select the startup database. During a staged web migration it is SQLite. After publication
   it is the exact MariaDB configuration that was used for the copy. Direct configuration keeps
   the usual environment overrides."
  []
  (let [file (read-file)]
    (cond
      (staged-target file) {:type :sqlite}
      (true? (:migration-verified? file))
      (do (when-not (= :mariadb (:type file))
            (throw (ex-info "Invalid verified MariaDB migration configuration." {:path (config-file-path)})))
          (mariadb-config file (constantly nil)))
      (= :mariadb (or (database-type (env-str "PLAUNA_DB_TYPE") "PLAUNA_DB_TYPE")
                      (database-type (:type file) (config-file-path))))
      (mariadb-config file env-str)
      :else {:type :sqlite})))

(defn- write-config! [cfg]
  (let [file (io/file (config-file-path))
        path (.toAbsolutePath (.toPath file))]
    (io/make-parents file)
    (let [temp (Files/createTempFile (.getParent path) ".db-config-" ".tmp" (make-array FileAttribute 0))]
      (try
        (with-open [out (FileOutputStream. (.toFile temp))]
          (.write out (.getBytes (pr-str cfg) StandardCharsets/UTF_8))
          (.sync (.getFD out)))
        (Files/move temp path (into-array CopyOption [StandardCopyOption/REPLACE_EXISTING
                                                     StandardCopyOption/ATOMIC_MOVE]))
        (finally (Files/deleteIfExists temp))))))

(defn save-config!
  "Persist the configuration of an installation already using MariaDB."
  [{:keys [type] :as cfg}]
  (when (= :mariadb type)
    (locking config-lock
      (write-config! cfg)
      (t/log! :info ["MariaDB configuration saved to" (config-file-path)]))))

(defn save-migration-target! [target]
  (locking config-lock
    (when (verified-migration?)
      (throw (ex-info "A verified migration is ready. Restart Plauna to use it." {})))
    (write-config! {:type :sqlite :migration-target (assoc target :type :mariadb)})))

(defn activate-migration!
  "Publish the verified destination after the copy commits. A changed target requires a new copy."
  [target]
  (locking config-lock
    (when-not (and target (= target (migration-target)))
      (throw (ex-info "The saved migration target changed during the copy." {})))
    (write-config! (assoc target :migration-verified? true))))

(defn mariadb-configured?
  "True if a MariaDB host is recorded (file or env), regardless of current active DB."
  []
  (or (some? (migration-target)) (= :mariadb (:type (load-config)))))
