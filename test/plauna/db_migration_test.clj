(ns plauna.db-migration-test
  (:require [clojure.test :refer :all]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [next.jdbc]
            [plauna.core.email]
            [plauna.db-migration :as migration]))

(deftest every-table-of-the-schema-is-migrated
  (let [tables (->> (file-seq (io/file "resources/db/migration/mariadb"))
                    (filter #(.isFile ^java.io.File %))
                    (mapcat #(re-seq #"(?i)CREATE TABLE (?:IF NOT EXISTS )?(\w+)" (slurp %)))
                    (map (comp str/lower-case second))
                    set)]
    (is (= tables (set migration/migration-order))
        "A table created by the migrations but missing here would silently stay behind in SQLite"))
  "The SQLite -> MariaDB copy covers every table of the schema")

(deftest multi-row-insert-does-not-ignore-duplicate-keys
  (is (= "INSERT INTO t (a, b) VALUES (?, ?), (?, ?)"
         (migration/insert-sql "t" ["a" "b"] 2))))

(deftest a-row-count-mismatch-aborts-the-copy
  (let [file (java.io.File/createTempFile "plauna-migration-count-" ".db")
        ds (migration/sqlite-ds (.getAbsolutePath file))]
    (try
      (next.jdbc/execute! ds ["CREATE TABLE messages (id INTEGER PRIMARY KEY)"])
      (next.jdbc/execute! ds ["CREATE TRIGGER omit_row BEFORE INSERT ON messages WHEN NEW.id = 2 BEGIN SELECT RAISE(IGNORE); END"])
      (with-redefs [migration/source-rows (fn [_ _] [{:id 1} {:id 2}])]
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"expected 2, found 1"
                              (next.jdbc/with-transaction [target ds]
                                (#'migration/migrate-table! nil target "messages")))))
      (is (= [] (next.jdbc/execute! ds ["SELECT id FROM messages"])))
      (finally (io/delete-file file true)))))

(deftest source-rows-stream-plain-unqualified-maps
  ;; next.jdbc's plan builds rows with the builder passed to `plan`; a builder passed only to
  ;; datafiable-row is ignored and would leave table-qualified keys, so every value looked up by column
  ;; name would be nil and the migration would copy NULLs.
  (let [file (java.io.File/createTempFile "plauna-migration-source-" ".db")
        ds (migration/sqlite-ds (.getAbsolutePath file))]
    (try
      (next.jdbc/execute! ds ["CREATE TABLE headers (message_id TEXT PRIMARY KEY, subject TEXT, date INTEGER)"])
      (next.jdbc/execute! ds ["INSERT INTO headers (message_id, subject, date) VALUES ('m-1', 'Hello', 42), ('m-2', NULL, 43)"])
      (let [rows (into [] (migration/source-rows ds "headers"))
            cols (map name (keys (first rows)))]
        (is (= [{:message_id "m-1" :subject "Hello" :date 42} {:message_id "m-2" :subject nil :date 43}] rows))
        (is (= ["m-1" "Hello" 42] (migration/row-values cols (first rows)))
            "Column names derived from the first row read every value of a row"))
      (finally
        (io/delete-file file true)))))

(deftest copied-message-ids-fit-mariadb
  (is (= [(plauna.core.email/storable-message-id "<ü@x>") "s"]
         (migration/row-values ["message_id" "subject"] {:message_id "<ü@x>" :subject "s"}))))

(deftest no-insert-statement-grows-past-the-limit
  (let [file (java.io.File/createTempFile "plauna-migration-batch-" ".db")
        ds (migration/sqlite-ds (.getAbsolutePath file))
        statements (atom [])
        insert-sql migration/insert-sql]
    (try
      (next.jdbc/execute! ds ["CREATE TABLE notes (id INTEGER PRIMARY KEY, t TEXT)"])
      (with-redefs [migration/insert-batch-chars 10
                    migration/source-rows (fn [_ _] (for [i (range 1 6)] {:id i :t "aaaa"}))
                    migration/insert-sql (fn [table cols n] (swap! statements conj n) (insert-sql table cols n))]
        (#'migration/migrate-table! nil ds "notes"))
      (is (= [2 2 1] @statements) "Each row has 5 characters: a third one would carry the statement past 10")
      (finally (io/delete-file file true)))))

(deftest old-body-rows-are-fitted-to-mariadb
  (let [row (migration/fit-source-row "bodies" {:id 1 :mime_type (str "text/plain; ü" (apply str (repeat 200 "x")))
                                               :charset (apply str (repeat 80 "c")) :transfer_encoding "8bit"
                                               :content "short" :message_id "<m@x>"})]
    (is (= 100 (count (:mime_type row))))
    (is (every? #(<= 32 (int %) 126) (:mime_type row)))
    (is (= 50 (count (:charset row))))
    (is (= ["8bit" "short" "<m@x>" 1] ((juxt :transfer_encoding :content :message_id :id) row))))
  (is (= {:id 1 :name "x"} (migration/fit-source-row "categories" {:id 1 :name "x"}))))

(deftest orphan-rows-are-repaired-before-the-copy
  ;; Before July 2026 SQLite never enforced foreign keys: deleted categories and accounts left rows
  ;; behind that MariaDB refuses.
  (let [file (java.io.File/createTempFile "plauna-migration-orphans-" ".db")
        ds (migration/sqlite-ds (.getAbsolutePath file))
        rows (fn [sql] (next.jdbc/execute! ds [sql] {:builder-fn next.jdbc.result-set/as-unqualified-lower-maps}))]
    (try
      (next.jdbc/execute! ds ["CREATE TABLE categories (id INTEGER PRIMARY KEY, name TEXT)"])
      (next.jdbc/execute! ds ["CREATE TABLE connections (id TEXT PRIMARY KEY)"])
      (next.jdbc/execute! ds ["CREATE TABLE metadata (message_id TEXT PRIMARY KEY, category REFERENCES categories(id))"])
      (next.jdbc/execute! ds ["CREATE TABLE oauth_tokens (id INTEGER PRIMARY KEY, connection_id TEXT NOT NULL, FOREIGN KEY (connection_id) REFERENCES connections(id) ON DELETE CASCADE)"])
      (next.jdbc/execute! ds ["INSERT INTO categories VALUES (1, 'kept')"])
      (next.jdbc/execute! ds ["INSERT INTO connections VALUES ('c1')"])
      (next.jdbc/execute! ds ["INSERT INTO metadata VALUES ('a', 1), ('b', 7), ('c', NULL)"])
      (next.jdbc/execute! ds ["INSERT INTO oauth_tokens VALUES (1, 'c1'), (2, 'gone')"])
      (is (= {"metadata" 1 "oauth_tokens" 1} (migration/repair-orphans! ds)))
      (is (= [{:message_id "a" :category 1} {:message_id "b" :category nil} {:message_id "c" :category nil}]
             (rows "SELECT * FROM metadata ORDER BY message_id")))
      (is (= [{:id 1 :connection_id "c1"}] (rows "SELECT * FROM oauth_tokens")))
      (is (= {} (migration/repair-orphans! ds)) "Nothing left to repair")
      (finally (io/delete-file file true)))))
