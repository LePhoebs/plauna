(ns plauna.db-config
  "Reads and writes the MariaDB configuration in {data-dir}/db-config.edn. Environment variables
   override the file. The config file must live outside the database (no chicken-and-egg problem)."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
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
   such file. A file that exists but cannot be read is an error, not a missing file: Plauna would
   otherwise try the default connection instead of the configured one."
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

(defn- env-str [k] (let [v (System/getenv k)] (when-not (str/blank? v) v)))

(defn- reject-sqlite!
  "Stop with the reason when a configuration still asks for SQLite, which Plauna no longer supports."
  [value source]
  (when (= "sqlite" (some-> value name str/trim str/lower-case))
    (throw (ex-info (str "SQLite is no longer supported (" source "). Configure MariaDB instead.")
                    {:source source}))))

(defn load-config
  "The MariaDB connection: db-config.edn, overridden by the PLAUNA_DB_* environment variables, with
   defaults for what neither sets."
  []
  (let [cfg (or (read-file) {})]
    (reject-sqlite! (env-str "PLAUNA_DB_TYPE") "PLAUNA_DB_TYPE")
    (reject-sqlite! (:type cfg) (config-file-path))
    {:host (or (env-str "PLAUNA_DB_HOST") (:host cfg) "localhost")
     :port (or (some-> (env-str "PLAUNA_DB_PORT") Integer/parseInt) (:port cfg) 3306)
     :name (or (env-str "PLAUNA_DB_NAME") (:name cfg) "plauna")
     :user (or (env-str "PLAUNA_DB_USER") (:user cfg) "plauna")
     :password (or (env-str "PLAUNA_DB_PASSWORD") (:password cfg) "")
     :startup-timeout-seconds (or (some-> (env-str "PLAUNA_DB_STARTUP_TIMEOUT") Integer/parseInt)
                                  (:startup-timeout-seconds cfg))
     :ssl-mode (or (env-str "PLAUNA_DB_SSL_MODE") (:ssl-mode cfg))}))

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
  "Persist the MariaDB configuration; it takes effect at the next start."
  [cfg]
  (locking config-lock
    (write-config! (select-keys cfg [:host :port :name :user :password :startup-timeout-seconds :ssl-mode]))
    (t/log! :info ["MariaDB configuration saved to" (config-file-path)])))
