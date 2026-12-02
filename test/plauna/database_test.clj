(ns plauna.database-test
  (:require [clojure.test :refer :all]
            [clojure.core.async :as async]
            [next.jdbc]
            [plauna.database :as db]
            [plauna.application :as app]
            [plauna.analysis :as analysis]
            [plauna.preferences :as preferences]
            [plauna.server :as server]
            [taoensso.telemere :as t]
            [plauna.files :as files]))

(t/set-min-level! :error)

(defn setup-clean-db [f]
  (swap! files/plauna-config (fn [_] {:data-folder "tmp/"}))
  (files/check-and-create-database-file)
  (db/create-db)
  (alter-var-root #'db/batch-size (fn [_] 2))
  (f)
  (files/delete-database-file))

(use-fixtures :once setup-clean-db)

(defn- ensure-category
  "Create (or reuse) a category and return its id: metadata.category is a real foreign key, so
   tests can no longer write metadata rows pointing at made-up category ids."
  [category-name]
  (or (:id (db/category-by-name category-name))
      (do (db/create-category category-name)
          (:id (db/category-by-name category-name)))))

(deftest convert-to-count-ignores-subquery-select-from
  ;; A WHERE EXISTS (SELECT ... FROM ...) subquery (e.g. the "From" e-mail filter) has its own
  ;; "SELECT ... FROM" later in the SQL string. convert-to-count must rewrite only the outer
  ;; projection; rewriting the subquery's too leaves a second "%s" with no argument to fill it,
  ;; which throws a MissingFormatArgumentException at query time.
  (let [sql-result ["SELECT headers.message_id, subject FROM headers WHERE EXISTS (SELECT 1 FROM communications WHERE communications.message_id = headers.message_id) ORDER BY headers.date DESC" "param1"]
        [count-sql & params] (db/convert-to-count sql-result :enriched-email)]
    (is (= "SELECT COUNT(headers.message_id) as count FROM headers WHERE EXISTS (SELECT 1 FROM communications WHERE communications.message_id = headers.message_id)" count-sql))
    (is (= ["param1"] params))))

(deftest save-email-batch
  (let [example {:type :parsed-email :payload {:header {:message-id "test" :date 0 :subject "Test" :in-reply-to nil :mime-type "text/plain"} :body [{:message-id "test" :mime-type "text/plain" :charset "fake" :transfer-encoding "fake" :content "Test" :sanitized-content "Test"}] :participants [{:type :sender :message-id "test" :name "fake" :address "fake" :contact-key "fake"} {:type :receiver :message-id "test" :name "fake" :address "fake" :contact-key "fake"}]}}
        to-insert (repeatedly 6 (fn [] example))
        test-channel (async/chan)
        test-publisher (async/pub test-channel :type)]
    (db/database-event-loop test-publisher)
    (doseq [test-event to-insert] (async/>!! test-channel test-event))
    (Thread/sleep 1000)
    (async/close! test-channel)))

(deftest database-event-loop-flushes-a-partial-buffer-when-input-closes
  (let [event {:type :parsed-email
               :payload {:header {:message-id "shutdown-buffer"}
                         :body [] :participants []}}
        input (async/chan)
        publisher (async/pub input :type)
        saved (atom [])]
    (with-redefs [db/save-emails-in-buffer (fn [buffer] (swap! saved conj buffer))]
      (let [worker (db/database-event-loop publisher)]
        (async/>!! input event)
        (async/close! input)
        (is (= :stopped (async/<!! worker)))
        (is (= ["shutdown-buffer"]
               (mapv #(get-in % [:headers 0 :message-id]) @saved))))))
  "Shutdown waits for JDBC work on its dedicated thread and saves the final partial batch")

(deftest enriched-email-simple
  (let [sql (db/data->sql {:entity :enriched-email :strict false})]
    (is (=  "SELECT headers.message_id, in_reply_to, subject, mime_type, date FROM headers LEFT JOIN metadata ON headers.message_id = metadata.message_id"
            (first sql)))))

(deftest enriched-email-simple-2
  (let [sql (db/data->sql {:entity :enriched-email :strict true})]
    (is (=  "SELECT headers.message_id, in_reply_to, subject, mime_type, date FROM headers INNER JOIN metadata ON headers.message_id = metadata.message_id"
            (first sql)))))

(deftest enriched-email-simple-3
  (let [sql (db/data->sql {:entity :enriched-email :strict true} {:where [:= :message-id "123"]})]
    (is (=  "SELECT headers.message_id, in_reply_to, subject, mime_type, date FROM headers INNER JOIN metadata ON headers.message_id = metadata.message_id WHERE headers.message_id = ?"
            (first sql)))))

(deftest enriched-email-simple-4
  (let [sql (db/data->sql {:entity :enriched-email :strict true} {:where [:and [:= :message-id "123"] [:<> :language nil] [:<> :category nil]]})]
    (is (= "SELECT headers.message_id, in_reply_to, subject, mime_type, date FROM headers INNER JOIN metadata ON headers.message_id = metadata.message_id WHERE (headers.message_id = ?) AND (metadata.language IS NOT NULL) AND (metadata.category IS NOT NULL)"
           (first sql)))))

(deftest email-folder-round-trip
  (db/save-headers [{:mime-type "text/plain" :subject "f" :message-id "folder-rt" :date 0 :in-reply-to nil}])
  (db/update-metadata-category "folder-rt" nil 1.0)
  (db/update-email-folder "folder-rt" "Archive/Projects")
  (is (= "Archive/Projects" (db/email-folder "folder-rt")) "Recorded folder is persisted and read back through metadata.folder")
  (is (nil? (db/email-folder "no-such-message")) "Unknown message has no recorded folder"))

(deftest distinct-subjects-excludes-duplicates-and-blanks
  (db/save-headers [{:mime-type "text/plain" :subject "Unique Subject A" :message-id "subj-1" :date 0 :in-reply-to nil}
                     {:mime-type "text/plain" :subject "Unique Subject A" :message-id "subj-2" :date 0 :in-reply-to nil}
                     {:mime-type "text/plain" :subject "Unique Subject B" :message-id "subj-3" :date 0 :in-reply-to nil}
                     {:mime-type "text/plain" :subject "" :message-id "subj-4" :date 0 :in-reply-to nil}
                     {:mime-type "text/plain" :subject nil :message-id "subj-5" :date 0 :in-reply-to nil}])
  (let [subjects (set (map :subject (db/distinct-subjects)))]
    (is (contains? subjects "Unique Subject A"))
    (is (contains? subjects "Unique Subject B"))
    (is (not (contains? subjects "")) "A blank subject is excluded")
    (is (not (contains? subjects nil)) "A NULL subject is excluded")))

(deftest distinct-senders-and-recipients-are-split-by-participant-type
  (db/save-headers [{:mime-type "text/plain" :subject "s" :message-id "contact-msg" :date 0 :in-reply-to nil}])
  (db/save-contacts [{:contact-key "sender-key" :name "Alice" :address "alice@example.com"}
                      {:contact-key "recipient-key" :name "Bob" :address "bob@example.com"}])
  (db/save-communications [{:message-id "contact-msg" :contact-key "sender-key" :type :sender}
                            {:message-id "contact-msg" :contact-key "recipient-key" :type :receiver}])
  (let [sender-keys (set (map :contact_key (db/distinct-senders)))
        recipient-keys (set (map :contact_key (db/distinct-recipients)))]
    (is (contains? sender-keys "sender-key"))
    (is (not (contains? sender-keys "recipient-key")) "A receiver is not listed as a sender")
    (is (contains? recipient-keys "recipient-key"))
    (is (not (contains? recipient-keys "sender-key")) "A sender is not listed as a recipient")))

(deftest distinct-subjects-scoped-by-other-filters-where
  ;; Faceted filtering: once another column filter (here, category) is active, the Subject
  ;; checklist should only offer subjects that actually occur under that filter.
  (db/save-headers [{:mime-type "text/plain" :subject "Facet Subject In Category" :message-id "facet-subj-1" :date 0 :in-reply-to nil}
                     {:mime-type "text/plain" :subject "Facet Subject Elsewhere" :message-id "facet-subj-2" :date 0 :in-reply-to nil}])
  (let [cat-id (ensure-category "facet-subject-category")]
    (db/update-metadata-category "facet-subj-1" cat-id 1.0)
    (db/update-metadata-category "facet-subj-2" nil 1.0)
    (let [scoped (set (map :subject (db/distinct-subjects [:= :metadata.category cat-id])))]
      (is (contains? scoped "Facet Subject In Category"))
      (is (not (contains? scoped "Facet Subject Elsewhere")) "A subject outside the scoping filter is excluded"))))

(deftest distinct-senders-scoped-by-other-filters-where
  (db/save-headers [{:mime-type "text/plain" :subject "s" :message-id "facet-sender-1" :date 0 :in-reply-to nil}
                     {:mime-type "text/plain" :subject "s" :message-id "facet-sender-2" :date 0 :in-reply-to nil}])
  (db/save-contacts [{:contact-key "facet-sender-key-a" :name "A" :address "a@example.com"}
                      {:contact-key "facet-sender-key-b" :name "B" :address "b@example.com"}])
  (db/save-communications [{:message-id "facet-sender-1" :contact-key "facet-sender-key-a" :type :sender}
                            {:message-id "facet-sender-2" :contact-key "facet-sender-key-b" :type :sender}])
  (let [cat-id (ensure-category "facet-sender-category")]
    (db/update-metadata-category "facet-sender-1" cat-id 1.0)
    (db/update-metadata-category "facet-sender-2" nil 1.0)
    (let [scoped (set (map :contact_key (db/distinct-senders [:= :metadata.category cat-id])))]
      (is (contains? scoped "facet-sender-key-a"))
      (is (not (contains? scoped "facet-sender-key-b")) "A sender outside the scoping filter is excluded"))))

(deftest capped-distinct-senders-keep-the-newest-and-sort-by-address
  ;; A mailbox with more senders than the cap used to show the alphabetically first ones, so a
  ;; sender who just wrote was missing from the From filter whenever their address sorted late.
  (db/save-headers [{:mime-type "text/plain" :subject "Cap Old" :message-id "cap-old" :date 100 :in-reply-to nil}
                     {:mime-type "text/plain" :subject "Cap New" :message-id "cap-new" :date 300 :in-reply-to nil}
                     {:mime-type "text/plain" :subject "Cap Mid" :message-id "cap-mid" :date 200 :in-reply-to nil}])
  (db/save-contacts [{:contact-key "cap-a" :name "A" :address "aaa-cap@example.com"}
                      {:contact-key "cap-z" :name "Z" :address "zzz-cap@example.com"}
                      {:contact-key "cap-m" :name "M" :address "mmm-cap@example.com"}])
  (db/save-communications [{:message-id "cap-old" :contact-key "cap-a" :type :sender}
                            {:message-id "cap-new" :contact-key "cap-z" :type :sender}
                            {:message-id "cap-mid" :contact-key "cap-m" :type :sender}])
  (let [scope [:in :headers.message-id ["cap-old" "cap-new" "cap-mid"]]]
    (with-redefs [db/distinct-value-limit 2]
      (is (= ["mmm-cap@example.com" "zzz-cap@example.com"] (mapv :address (db/distinct-senders scope)))
          "The two senders with the newest mail are kept, listed by address")
      (is (= ["Cap Mid" "Cap New"] (mapv :subject (db/distinct-subjects scope)))
          "Subjects are capped the same way"))
    (is (= ["aaa-cap@example.com" "mmm-cap@example.com" "zzz-cap@example.com"] (mapv :address (db/distinct-senders scope)))
        "Below the cap, every sender is listed by address")
    (is (= [{:contact_key "cap-z" :name "Z" :address "zzz-cap@example.com"}]
           (db/distinct-senders [:and scope [:or [:> [:instr [:lower :contacts.address] "zzz"] 0]
                                                 [:> [:instr [:lower :contacts.name] "zzz"] 0]]]))
        "The rows hold only the contact columns, and the checklist search condition works on SQLite")))

(deftest distinct-header-categories-returns-reachable-categories
  (db/save-headers [{:mime-type "text/plain" :subject "s" :message-id "facet-cat-1" :date 0 :in-reply-to nil}
                     {:mime-type "text/plain" :subject "s" :message-id "facet-cat-2" :date 0 :in-reply-to nil}])
  (db/save-contacts [{:contact-key "facet-cat-sender" :name "A" :address "a@example.com"}])
  (db/save-communications [{:message-id "facet-cat-1" :contact-key "facet-cat-sender" :type :sender}])
  (let [cat-a (ensure-category "facet-reachable-category-a")
        cat-b (ensure-category "facet-reachable-category-b")]
    (db/update-metadata-category "facet-cat-1" cat-a 1.0)
    (db/update-metadata-category "facet-cat-2" cat-b 1.0)
    (let [scoping-where [:in :headers.message-id
                         {:select [:communications.message-id] :from [:communications]
                          :where [:= :communications.contact-key "facet-cat-sender"]}]
          reachable (set (map :category (db/distinct-header-categories scoping-where)))
          unscoped (set (map :category (db/distinct-header-categories nil)))]
      (is (= #{cat-a} reachable) "Only the category reachable through the sender-scoped where-clause is returned")
      (is (contains? unscoped cat-a))
      (is (contains? unscoped cat-b) "Without a scoping where-clause, every category is reachable"))))

(deftest parse-batch-round-trip
  (db/create-parse-batch! {:id "batch-1" :connection-id "conn-1" :folder "Old" :batch-size 100})
  (db/save-headers [{:mime-type "text/plain" :subject "in batch" :message-id "batch-mail-1" :date 0 :in-reply-to nil}
                    {:mime-type "text/plain" :subject "in batch too" :message-id "batch-mail-2" :date 0 :in-reply-to nil}])
  (db/record-parse-batch-email! "batch-1" "batch-mail-1")
  (db/record-parse-batch-email! "batch-1" "batch-mail-1")
  (db/record-parse-batch-email! "batch-1" "batch-mail-2")
  (let [running (db/parse-batch "batch-1")]
    (is (= "running" (:status running)))
    (is (some? (:started-at running)))
    (is (nil? (:finished-at running))))
  (is (= ["batch-mail-1" "batch-mail-2"] (sort (db/parse-batch-message-ids "batch-1"))) "Recording the same e-mail twice stores it once")
  (db/finish-parse-batch! "batch-1" {:processed 2 :skipped 5 :errors 1 :remaining 40})
  (let [finished (db/parse-batch "batch-1")]
    (is (= "finished" (:status finished)))
    (is (= [2 5 1 40] ((juxt :processed :skipped :errors :remaining) finished)))
    (is (some? (:finished-at finished))))
  (is (= ["batch-1"] (mapv :id (db/parse-batches-for-connection "conn-1" 10))))
  (is (empty? (db/parse-batches-for-connection "other-conn" 10)))
  ;; The e-mail list's batch filter is a subquery on parse_batch_emails.
  (is (= ["batch-mail-1" "batch-mail-2"]
         (sort (map :message-id (db/fetch-headers {:entity :enriched-email :strict false}
                                                   {:where [:in :headers.message-id {:select [:parse-batch-emails.message-id]
                                                                                     :from [:parse-batch-emails]
                                                                                     :where [:= :parse-batch-emails.batch-id "batch-1"]}]}))))))

(deftest abort-running-parse-batches-marks-only-running-runs
  (db/create-parse-batch! {:id "batch-running" :connection-id "conn-2" :folder "A" :batch-size nil})
  (db/create-parse-batch! {:id "batch-done" :connection-id "conn-2" :folder "B" :batch-size 10})
  (db/finish-parse-batch! "batch-done" {:processed 1})
  (db/abort-running-parse-batches!)
  (is (= "aborted" (:status (db/parse-batch "batch-running"))))
  (is (= "finished" (:status (db/parse-batch "batch-done")))))

(deftest metadata-keeps-a-known-connection-id
  (db/save-headers [{:mime-type "text/plain" :subject "conn" :message-id "conn-rt" :date 0 :in-reply-to nil}])
  (db/update-metadata-batch [{:message-id "conn-rt" :language "eng" :language-confidence 0.9 :category-id nil :category-confidence 0 :connection-id "conn-1"}])
  (is (= "conn-1" (:connection-id (db/fetch-metadata "conn-rt"))))
  (is (= "conn-1" (db/email-connection-id "conn-rt")))
  ;; A later save that does not know the account (mbox import, re-enrichment) must not blank it.
  (db/update-metadata-batch [{:message-id "conn-rt" :language "deu" :language-confidence 0.8 :category-id nil :category-confidence 0 :connection-id nil}])
  (let [metadata (db/fetch-metadata "conn-rt")]
    (is (= "deu" (:language metadata)) "Other columns are still updated")
    (is (= "conn-1" (:connection-id metadata)) "A NULL never overwrites a known account"))
  (db/update-email-connection "conn-rt" "conn-2")
  (is (= "conn-2" (db/email-connection-id "conn-rt")))
  (is (= "conn-2" (:connection-id (first (db/fetch-metadata-for ["conn-rt"])))) "The batch fetch exposes the account too")
  (is (nil? (db/email-connection-id "no-such-message"))))

(deftest parse-failures-are-recorded-updated-and-resolved
  (db/record-parse-failure! {:connection-id "conn-f" :folder "INBOX" :uid 501 :message-number 7 :message-id nil :subject "first" :error "Failed to load IMAP envelope"})
  (db/record-parse-failure! {:connection-id "conn-f" :folder "INBOX" :uid 501 :message-number 6 :message-id "<m-501>" :subject nil :error "again"})
  (db/record-parse-failure! {:connection-id "conn-f" :folder "Archive" :uid nil :message-number 1 :message-id nil :subject nil :error "no uid"})
  (db/record-parse-failure! {:connection-id "conn-f" :folder "Archive" :uid nil :message-number 2 :message-id nil :subject nil :error "no uid either"})
  (let [failures (db/parse-failures-for-connection "conn-f" 100)
        inbox (first (filter #(= "INBOX" (:folder %)) failures))]
    (is (= 3 (count failures)) "Two failures without UID stay separate; the same UID is one entry")
    (is (= 2 (:attempts inbox)))
    (is (= 6 (:message-number inbox)))
    (is (= "<m-501>" (:message-id inbox)) "A later attempt fills in the Message-ID")
    (is (= "first" (:subject inbox)) "A later attempt without subject keeps the known one")
    (is (= "again" (:error inbox))))
  (is (= 1 (count (db/parse-failures-for-folder "conn-f" "INBOX"))))
  (db/resolve-parse-failures! "conn-f" "INBOX" nil "<m-501>")
  (is (empty? (db/parse-failures-for-folder "conn-f" "INBOX")) "Resolving by Message-ID removes the entry")
  (let [archive (db/parse-failures-for-folder "conn-f" "Archive")]
    (db/delete-parse-failure! (:id (first archive)))
    (is (= 1 (count (db/parse-failures-for-folder "conn-f" "Archive")))))
  (db/resolve-parse-failures! "conn-f" "Archive" nil nil)
  (is (= 1 (count (db/parse-failures-for-folder "conn-f" "Archive"))) "Nothing to match on: nothing is deleted"))

(deftest training-tokens-are-cached-replaced-and-invalidated
  (db/save-headers [{:mime-type "text/plain" :subject "t1" :message-id "tok-1" :date 0 :in-reply-to nil}
                    {:mime-type "text/plain" :subject "t2" :message-id "tok-2" :date 0 :in-reply-to nil}])
  (is (= {} (db/fetch-training-tokens-for [] 1)))
  (is (= {} (db/fetch-training-tokens-for ["tok-1"] 1)))
  (db/save-training-tokens! {"tok-1" "subject:a body:b" "tok-2" "subject:c"} 1)
  (is (= {"tok-1" "subject:a body:b" "tok-2" "subject:c"} (db/fetch-training-tokens-for ["tok-1" "tok-2" "tok-missing"] 1)))
  (is (= {} (db/fetch-training-tokens-for ["tok-1" "tok-2"] 2)) "Rows of an older tokenizer version are ignored")
  (db/save-training-tokens! {"tok-1" "subject:new"} 2)
  (is (= "subject:new" (get (db/fetch-training-tokens-for ["tok-1"] 2) "tok-1")) "Saving again replaces the cached tokens")
  (is (nil? (get (db/fetch-training-tokens-for ["tok-1"] 1) "tok-1")) "The replaced row carries the new version")
  (db/delete-training-tokens! "tok-1")
  (is (= {"tok-2" "subject:c"} (db/fetch-training-tokens-for ["tok-1" "tok-2"] 1)))
  (db/delete-email-by-message-id "tok-2")
  (is (= {} (db/fetch-training-tokens-for ["tok-2"] 1)) "Deleting the e-mail removes its cached tokens")
  (db/save-training-tokens! {"tok-1" "subject:again" "tok-2" "subject:deleted meanwhile"} 2)
  (is (= {"tok-1" "subject:again"} (db/fetch-training-tokens-for ["tok-1" "tok-2"] 2))
      "Tokens of an e-mail deleted while its page was computed are left out instead of failing the run"))

(deftest a-category-change-and-its-clean-up-marks-are-saved-together
  (let [a (ensure-category "atomic-a")
        b (ensure-category "atomic-b")]
    (db/save-headers [{:mime-type "text/plain" :subject "atomic" :message-id "atomic-1" :date 100 :in-reply-to nil}])
    (db/update-metadata-batch [{:message-id "atomic-1" :language "eng" :language-confidence 0.9 :category-id a :category-confidence 0.9 :connection-id "conn-at"}])
    (db/update-email-folder "atomic-1" "Categories/Atomic-a")
    (db/mark-email-archived! "atomic-1" "Temporary")
    (with-redefs-fn {#'db/category-changed-on (fn [& _] (throw (ex-info "connection lost" {})))}
      (fn [] (is (thrown? Exception (db/save-metadata! "atomic-1" b 1.0 "eng" 1.0 true)))))
    (is (= a (:category-id (db/email-category-state "atomic-1"))) "Nothing was saved when the second write failed")
    (is (db/held? "atomic-1"))
    (db/save-metadata! "atomic-1" b 1.0 "eng" 1.0 true)
    (is (= b (:category-id (db/email-category-state "atomic-1"))))
    (is (not (db/held? "atomic-1")) "The holding folder mark of the old category is gone with it")))

(deftest parse-failures-without-uid-are-deduplicated-by-message-number
  (db/record-parse-failure! {:connection-id "conn-nu" :folder "INBOX" :uid nil :message-number 42 :message-id nil :subject nil :error "store gone"})
  (db/record-parse-failure! {:connection-id "conn-nu" :folder "INBOX" :uid nil :message-number 42 :message-id nil :subject nil :error "store still gone"})
  (db/record-parse-failure! {:connection-id "conn-nu" :folder "INBOX" :uid nil :message-number 43 :message-id nil :subject nil :error "store gone"})
  (let [failures (db/parse-failures-for-folder "conn-nu" "INBOX")]
    (is (= 2 (count failures)) "The same sequence number without UID is one entry")
    (is (= 2 (:attempts (first (filter #(= 42 (:message-number %)) failures))))))
  (is (= [{:folder "INBOX" :count 2}] (db/parse-failure-counts "conn-nu")))
  (is (= 1 (count (db/parse-failures-for-connection "conn-nu" 1))) "The display query honours its limit")
  (is (= {:uids #{} :message-ids #{}} (db/parse-failure-keys "conn-nu" "INBOX")))
  (db/record-parse-failure! {:connection-id "conn-nu" :folder "INBOX" :uid 900 :message-number 44 :message-id "<k@x>" :subject nil :error "e"})
  (is (= {:uids #{900} :message-ids #{"<k@x>"}} (db/parse-failure-keys "conn-nu" "INBOX"))))

(deftest folder-email-counts-and-categorized-ids-follow-the-recorded-location
  (let [cat (ensure-category "loc-cat")]
    (db/save-headers [{:mime-type "text/plain" :subject "a" :message-id "loc-1" :date 3 :in-reply-to nil}
                      {:mime-type "text/plain" :subject "b" :message-id "loc-2" :date 2 :in-reply-to nil}
                      {:mime-type "text/plain" :subject "c" :message-id "loc-3" :date 1 :in-reply-to nil}])
    (db/update-metadata-batch [{:message-id "loc-1" :language "eng" :language-confidence 0.9 :category-id cat :category-confidence 0.9 :connection-id "conn-loc"}
                               {:message-id "loc-2" :language "eng" :language-confidence 0.9 :category-id nil :category-confidence 0 :connection-id "conn-loc"}
                               {:message-id "loc-3" :language "eng" :language-confidence 0.9 :category-id cat :category-confidence 0.9 :connection-id "conn-loc"}])
    (db/update-email-folder "loc-1" "Old")
    (db/update-email-folder "loc-2" "Old")
    (db/update-email-folder "loc-3" "Archive")
    (is (= {:folder "Old" :connection-id "conn-loc"} (db/email-location "loc-1")))
    (is (nil? (db/email-location "no-such")))
    (is (= [{:folder "Archive" :categorized 1 :uncategorized 0} {:folder "Old" :categorized 1 :uncategorized 1}]
           (db/folder-email-counts "conn-loc")))
    (is (= ["loc-1"] (db/categorized-message-ids-in-folder "conn-loc" "Old")))
    (is (= [] (db/categorized-message-ids-in-folder "other" "Old")))))

(deftest finish-parse-batch-stores-the-skip-breakdown
  (db/create-parse-batch! {:id "batch-skip" :connection-id "conn-s" :folder "Old" :batch-size 100})
  (db/finish-parse-batch! "batch-skip" {:processed 1 :skipped 10 :skipped-elsewhere 4 :errors 0 :remaining 0})
  (is (= [10 4] ((juxt :skipped :skipped-elsewhere) (db/parse-batch "batch-skip")))))

(deftest body-inserts-are-chunked-by-rows-and-size
  (let [small (repeat 250 {:message-id "m" :content "x"})
        chunks (db/chunk-bodies small)]
    (is (= [100 100 50] (mapv count chunks)))
    (is (= 250 (reduce + (map count chunks)))))
  (let [big-content (apply str (repeat (* 2 1024 1024) "y"))
        chunks (db/chunk-bodies [{:content big-content} {:content big-content} {:content "small"}])]
    (is (= [1 2] (mapv count chunks)) "Two 2M bodies never share one statement (MariaDB max_allowed_packet); a small one still joins"))
  (is (= [] (db/chunk-bodies [])))
  "One multi-row INSERT never grows beyond what MariaDB accepts")

(deftest a-failed-batch-is-retried-email-by-email
  (let [saved (atom [])
        attempts (atom 0)
        buffer (->> (db/empty-buffer)
                    (db/add-to-buffer {:header {:message-id "ok-1"} :body [{:message-id "ok-1" :content "a"}] :participants [] :metadata {:message-id "ok-1"}})
                    (db/add-to-buffer {:header {:message-id "bad"} :body [] :participants []})
                    (db/add-to-buffer {:header {:message-id "ok-2"} :body [] :participants []}))]
    (with-redefs [db/save-emails-in-buffer (fn [b]
                                             (swap! attempts inc)
                                             (when (some #(= "bad" (:message-id %)) (:headers b))
                                               (throw (ex-info "column too long" {})))
                                             (swap! saved conj (mapv :message-id (:headers b))))]
      (#'db/save-buffer-logging-errors! buffer))
    (is (= [["ok-1"] ["ok-2"]] @saved) "The two good e-mails are saved individually; only the rejected one is lost")
    (is (= 4 @attempts) "One batch attempt plus one attempt per e-mail"))
  "A row the database rejects costs that e-mail, not the other 499 of the batch")

(deftest metadata-only-events-buffer-nothing-but-metadata
  (let [buffer (db/add-to-buffer {:header {:message-id "m"} :body [{:message-id "m"}] :participants [{:message-id "m"}] :metadata {:message-id "m" :language "eng"}}
                                 (db/empty-buffer)
                                 true)]
    (is (empty? (:headers buffer)))
    (is (empty? (:bodies buffer)))
    (is (empty? (:metadata buffer)) "The whole metadata row is not rewritten: it would undo a category change made meanwhile")
    (is (= [{:message-id "m" :language "eng"}] (:languages buffer)))
    (is (= 1 (db/buffer-size buffer)))
    (is (= [{:headers [] :bodies [] :participants [] :metadata [] :languages [{:message-id "m" :language "eng"}] :count 1}]
           (db/buffer->single-email-buffers buffer))))
  "Re-enriching a stored e-mail writes only its language, without re-inserting bodies (and duplicating attachment rows)")

(deftest unknown-connection-id-yields-nil
  (is (nil? (db/get-connection "no-such-connection"))))

(deftest content-search-ids-are-resolved-literally
  (db/save-emails-in-buffer
   (db/add-to-buffer {:header {:message-id "search-1" :subject "s" :date 1 :mime-type "text/plain" :in-reply-to nil}
                      :body [{:message-id "search-1" :mime-type "text/plain" :charset "utf-8" :transfer-encoding nil
                              :content "the needle_in a haystack" :filename nil :content-disposition nil}]
                      :participants []}
                     (db/empty-buffer)))
  (is (= ["search-1"] (db/content-match-message-ids "needle_in")))
  (is (= [] (db/content-match-message-ids "needle%in")) "LIKE wildcards in the search text are literal")
  "The one-time body search resolution finds exactly the bodies containing the text")

(deftest retry-until-connected-waits-for-the-database
  (let [calls (atom 0)
        pauses (atom [])
        attempt! (fn [] (if (< (swap! calls inc) 4) (throw (ex-info "Connection refused" {})) :pool))]
    (is (= :pool (db/retry-until-connected attempt! nil #(swap! pauses conj %) (constantly 0)))
        "Without a timeout the attempts go on until the database answers")
    (is (= 4 @calls))
    (is (= [2000 4000 8000] @pauses) "The pause doubles after every failure")))

(deftest retry-until-connected-caps-the-pause
  (let [calls (atom 0)
        pauses (atom [])
        attempt! (fn [] (if (< (swap! calls inc) 7) (throw (ex-info "down" {})) :pool))]
    (db/retry-until-connected attempt! nil #(swap! pauses conj %) (constantly 0))
    (is (= [2000 4000 8000 16000 30000 30000] @pauses))))

(deftest retry-until-connected-gives-up-after-the-timeout
  (let [clock (atom 0)
        calls (atom 0)
        attempt! (fn [] (swap! calls inc) (throw (ex-info "still down" {})))]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"still down"
                          (db/retry-until-connected attempt! 10 #(swap! clock + %) (fn [] @clock)))
        "The last failure is rethrown once the startup timeout is used up")
    (is (= 3 @calls) "Attempts at 0 s, 2 s and 6 s; the next pause would end after the 10 s deadline")))

(deftest email-category-state-reports-category-and-location
  (let [cat (ensure-category "state-cat")]
    (db/save-headers [{:mime-type "text/plain" :subject "s" :message-id "state-1" :date 1 :in-reply-to nil}
                      {:mime-type "text/plain" :subject "t" :message-id "state-2" :date 1 :in-reply-to nil}])
    (db/update-metadata-batch [{:message-id "state-1" :language "eng" :language-confidence 0.9 :category-id cat :category-confidence 0.7 :connection-id "conn-state"}])
    (db/update-email-folder "state-1" "Categories/State-cat")
    (is (= {:category-id cat :category-confidence 0.7 :folder "Categories/State-cat" :connection-id "conn-state"} (db/email-category-state "state-1")))
    (is (= {:category-id nil :category-confidence nil :folder nil :connection-id nil} (db/email-category-state "state-2"))
        "A stored e-mail without metadata is still reported as stored")
    (is (nil? (db/email-category-state "no-such-state")))))

(deftest category-folder-watermarks-round-trip-and-follow-their-connection
  (db/add-connection {:id "conn-wm" :host "h" :user "u" :secret "s" :folder "INBOX" :debug false :security "ssl" :port 993 :check-ssl-certs true :auth-type "basic"})
  (is (nil? (db/category-folder-watermark "conn-wm" "Categories/Work")))
  (db/save-category-folder-watermark! "conn-wm" "Categories/Work" 77 10)
  (is (= {:uid-validity 77 :last-uid 10} (db/category-folder-watermark "conn-wm" "Categories/Work")))
  (db/save-category-folder-watermark! "conn-wm" "Categories/Work" 77 25)
  (is (= {:uid-validity 77 :last-uid 25} (db/category-folder-watermark "conn-wm" "Categories/Work")) "Saving again moves the mark")
  (is (nil? (db/category-folder-watermark "conn-wm" "Categories/Other")))
  (db/delete-connection "conn-wm")
  (is (nil? (db/category-folder-watermark "conn-wm" "Categories/Work")) "Deleting the connection drops its marks"))

(deftest mariadb-url-keeps-the-unencrypted-default-of-driver-3-unless-configured
  (is (= "jdbc:mariadb://db:3306/plauna?sslMode=disable"
         (db/mariadb-jdbc-url {:host "db" :port 3306 :name "plauna"}))
      "Driver 4 would otherwise require a CA-verified TLS certificate")
  (is (= "jdbc:mariadb://db:3306/plauna?sslMode=disable"
         (db/mariadb-jdbc-url {:host "db" :port 3306 :name "plauna" :ssl-mode "  "})))
  (is (= "jdbc:mariadb://db:3306/plauna?sslMode=verify-full"
         (db/mariadb-jdbc-url {:host "db" :port 3306 :name "plauna" :ssl-mode " verify-full "}))))

(deftest expired-emails-are-old-located-and-not-yet-trashed
  (let [cat (ensure-category "retention-cat")
        other (ensure-category "retention-other")]
    (db/save-headers [{:mime-type "text/plain" :subject "old" :message-id "ret-old" :date 100 :in-reply-to nil}
                      {:mime-type "text/plain" :subject "new" :message-id "ret-new" :date 1000 :in-reply-to nil}
                      {:mime-type "text/plain" :subject "nowhere" :message-id "ret-nowhere" :date 50 :in-reply-to nil}
                      {:mime-type "text/plain" :subject "other" :message-id "ret-other" :date 10 :in-reply-to nil}])
    (db/update-metadata-batch [{:message-id "ret-old" :language "eng" :language-confidence 0.9 :category-id cat :category-confidence 0.9 :connection-id "conn-ret"}
                               {:message-id "ret-new" :language "eng" :language-confidence 0.9 :category-id cat :category-confidence 0.9 :connection-id "conn-ret"}
                               {:message-id "ret-nowhere" :language "eng" :language-confidence 0.9 :category-id cat :category-confidence 0.9 :connection-id "conn-ret"}
                               {:message-id "ret-other" :language "eng" :language-confidence 0.9 :category-id other :category-confidence 0.9 :connection-id "conn-ret"}])
    (db/update-email-folder "ret-old" "INBOX")
    (db/update-email-folder "ret-new" "INBOX")
    (db/update-email-folder "ret-other" "INBOX")
    ;; Rows saved before categorized_at existed: their retention counts from the e-mail's date.
    (next.jdbc/execute! (db/ds) ["UPDATE metadata SET categorized_at = NULL"])
    (is (= [{:message-id "ret-old" :folder "INBOX" :connection-id "conn-ret" :archived-at nil :archived-folder nil}] (db/expired-emails cat 500))
        "Only e-mails of the category, older than the cutoff and with a known folder")
    (is (= #{"ret-old" "ret-new"} (set (map :message-id (db/categorized-email-locations cat)))))
    (db/mark-email-expired! "ret-old" "Trash")
    (is (= [] (db/expired-emails cat 500)) "A trashed e-mail is not trashed again")
    (is (= "Trash" (db/email-folder "ret-old")))
    (is (= #{"ret-new"} (set (map :message-id (db/categorized-email-locations cat)))))))

(deftest categories-keep-their-flag-color-and-retention
  (db/create-category "flagged-cat" "INBOX" "#112233" "orange" 30)
  (let [{:keys [id flag_color retention_days destination_folder]} (db/category-by-name "flagged-cat")]
    (is (= ["orange" 30 "INBOX"] [flag_color retention_days destination_folder]))
    (db/update-category id nil "#112233" nil nil)
    (is (= [nil nil] ((juxt :flag_color :retention_days) (db/category-by-id id))))))

(deftest trashed-emails-are-left-out-of-batch-and-folder-moves
  (let [cat (ensure-category "batch-ret-cat")]
    (db/save-headers [{:mime-type "text/plain" :subject "a" :message-id "bt-kept" :date 5 :in-reply-to nil}
                      {:mime-type "text/plain" :subject "b" :message-id "bt-trashed" :date 4 :in-reply-to nil}])
    (db/update-metadata-batch [{:message-id "bt-kept" :language "eng" :language-confidence 0.9 :category-id cat :category-confidence 0.9 :connection-id "conn-bt"}
                               {:message-id "bt-trashed" :language "eng" :language-confidence 0.9 :category-id cat :category-confidence 0.9 :connection-id "conn-bt"}])
    (db/update-email-folder "bt-kept" "Trash")
    (db/create-parse-batch! {:id "batch-ret" :connection-id "conn-bt" :folder "INBOX" :batch-size 10})
    (db/record-parse-batch-email! "batch-ret" "bt-kept")
    (db/record-parse-batch-email! "batch-ret" "bt-trashed")
    (db/mark-email-expired! "bt-trashed" "Trash")
    (is (= ["bt-kept"] (db/parse-batch-message-ids "batch-ret")) "Moving the batch must not pull a trashed e-mail back out")
    (is (= ["bt-kept"] (db/categorized-message-ids-in-folder "conn-bt" "Trash")))))

(deftest retention-counts-from-when-an-e-mail-got-its-category
  (let [cat (ensure-category "retention-later")]
    (db/save-headers [{:mime-type "text/plain" :subject "old but filed now" :message-id "ret-filed" :date 100 :in-reply-to nil}])
    (db/update-metadata-batch [{:message-id "ret-filed" :language "eng" :language-confidence 0.9 :category-id nil :category-confidence 0 :connection-id "conn-ret"}])
    (db/update-email-folder "ret-filed" "INBOX")
    (db/update-metadata-category "ret-filed" cat 1.0)
    (is (= [] (db/expired-emails cat 500))
        "An old e-mail that only now got the category is not trashed for its date")
    (is (= ["ret-filed"] (map :message-id (db/expired-emails cat (+ 10 (quot (System/currentTimeMillis) 1000)))))
        "Its days count from the moment it got the category")))

(deftest categories-keep-their-holding-folder
  (db/create-category "temp-cat" nil "#112233" nil 30 {:archive-days 3 :archive-folder "Temporary"})
  (let [{:keys [id archive_days archive_folder retention_days]} (db/category-by-name "temp-cat")]
    (is (= [3 "Temporary" 30] [archive_days archive_folder retention_days]))
    (db/update-category id nil "#112233" nil 30 {})
    (is (= [nil nil] ((juxt :archive_days :archive_folder) (db/category-by-id id))))))

(deftest a-holding-folder-takes-e-mails-first-and-the-trash-counts-from-there
  (let [cat (ensure-category "archive-cat")
        now (quot (System/currentTimeMillis) 1000)]
    (db/save-headers [{:mime-type "text/plain" :subject "old" :message-id "arc-old" :date 100 :in-reply-to nil}
                      {:mime-type "text/plain" :subject "new" :message-id "arc-new" :date 1000 :in-reply-to nil}])
    (db/update-metadata-batch [{:message-id "arc-old" :language "eng" :language-confidence 0.9 :category-id cat :category-confidence 0.9 :connection-id "conn-arc"}
                               {:message-id "arc-new" :language "eng" :language-confidence 0.9 :category-id cat :category-confidence 0.9 :connection-id "conn-arc"}])
    (db/update-email-folder "arc-old" "Categories/Archive-cat")
    (db/update-email-folder "arc-new" "Categories/Archive-cat")
    (next.jdbc/execute! (db/ds) ["UPDATE metadata SET categorized_at = NULL WHERE message_id = 'arc-old'"])
    (is (= [{:message-id "arc-old" :folder "Categories/Archive-cat" :connection-id "conn-arc" :archived-folder nil}] (db/archive-due-emails cat 500)))
    (is (= [] (db/expired-emails cat 500 true)) "With a holding folder nothing is trashed before it went there")
    (is (= ["arc-old"] (map :message-id (db/expired-emails cat 500 false))) "Without one the category's days count")
    (db/mark-email-archived! "arc-old" "Temporary")
    (is (= [] (db/archive-due-emails cat 500)) "An e-mail is moved to the holding folder once")
    (is (= "Temporary" (db/email-folder "arc-old")))
    (is (= [] (db/expired-emails cat 500 true)) "Its days start anew with the move")
    (let [[expired] (db/expired-emails cat (+ now 10) true)]
      (is (= "arc-old" (:message-id expired)))
      (is (some? (:archived-at expired)))
      (is (= "Temporary" (:archived-folder expired)) "The folder it was moved to is remembered"))
    (is (= {"arc-old" "Temporary" "arc-new" nil}
           (into {} (map (juxt :message-id :archived-folder)) (db/categorized-email-locations cat)))
        "Flagging knows which e-mails Plauna put into a holding folder")
    (db/update-category cat nil nil nil 1 {:archive-days 3 :archive-folder "Temporary"})
    (next.jdbc/execute! (db/ds) ["UPDATE metadata SET archived_at = ? WHERE message_id = 'arc-old'" (- now (* 2 86400))])
    (is (db/still-expired? {:message-id "arc-old" :category-id cat :cutoff (+ now 10) :archived-only? true
                            :connection-id "conn-arc" :folder "Temporary"}))
    (db/update-category cat nil nil nil 30 {:archive-days 3 :archive-folder "Temporary"})
    (is (not (db/still-expired? {:message-id "arc-old" :category-id cat :cutoff (+ now 10) :archived-only? true
                                 :connection-id "conn-arc" :folder "Temporary"}))
        "Days lengthened while the run goes on: the e-mail is no longer due")
    (db/update-category cat nil nil nil nil {:archive-days 3 :archive-folder "Temporary"})
    (is (not (db/still-expired? {:message-id "arc-old" :category-id cat :cutoff (+ now 10) :archived-only? true
                                 :connection-id "conn-arc" :folder "Temporary"}))
        "Retention switched off meanwhile")
    (is (not (db/still-archive-due? {:message-id "arc-old" :category-id cat :cutoff 500
                                     :connection-id "conn-arc" :folder "Categories/Archive-cat"})))
    (next.jdbc/execute! (db/ds) ["UPDATE metadata SET categorized_at = ? WHERE message_id = 'arc-new'" (- now (* 10 86400))])
    (db/update-category cat nil nil nil 30 {:archive-days 3 :archive-folder "Temporary"})
    (is (db/still-archive-due? {:message-id "arc-new" :category-id cat :cutoff now
                                :connection-id "conn-arc" :folder "Categories/Archive-cat"}))
    (db/update-category cat nil nil nil 30 {:archive-days 30 :archive-folder "Temporary"})
    (is (not (db/still-archive-due? {:message-id "arc-new" :category-id cat :cutoff now
                                     :connection-id "conn-arc" :folder "Categories/Archive-cat"}))
        "Archive days lengthened while the run goes on")
    (is (db/placed-by-clean-up? "arc-old"))
    (is (not (db/placed-by-clean-up? "arc-new")))
    (is (db/held? "arc-old"))
    (db/mark-email-expired! "arc-old" "Trash")
    (is (not (db/held? "arc-old")) "In the trash it is no longer held")
    (is (db/placed-by-clean-up? "arc-old"))))

(deftest a-new-category-takes-an-e-mail-out-of-the-holding-state
  (let [cat (ensure-category "archive-from")
        other (ensure-category "archive-to")]
    (db/save-headers [{:mime-type "text/plain" :subject "s" :message-id "arc-move" :date 100 :in-reply-to nil}])
    (db/update-metadata-batch [{:message-id "arc-move" :language "eng" :language-confidence 0.9 :category-id cat :category-confidence 0.9 :connection-id "conn-arc"}])
    (db/mark-email-archived! "arc-move" "Temporary")
    (db/create-parse-batch! {:id "batch-arc" :connection-id "conn-arc" :folder "INBOX" :batch-size 10})
    (db/record-parse-batch-email! "batch-arc" "arc-move")
    (is (= [] (db/parse-batch-message-ids "batch-arc")) "Moving the batch must not pull it out of the holding folder")
    (is (= [] (db/categorized-message-ids-in-folder "conn-arc" "Temporary")))
    (db/update-metadata-batch [{:message-id "arc-move" :language "eng" :language-confidence 0.9 :category-id cat :category-confidence 0.9}])
    (is (some? (:archived-at (next.jdbc/execute-one! (db/ds) ["SELECT archived_at FROM metadata WHERE message_id = 'arc-move'"] db/builder-function-kebab)))
        "Saving it again with the same category keeps the mark")
    (db/update-metadata-category "arc-move" other 1.0)
    (is (nil? (:archived-at (next.jdbc/execute-one! (db/ds) ["SELECT archived_at FROM metadata WHERE message_id = 'arc-move'"] db/builder-function-kebab))))
    (db/mark-email-archived! "arc-move" "Temporary")
    (db/category-changed! "arc-move")
    (is (nil? (:archived-at (next.jdbc/execute-one! (db/ds) ["SELECT archived_at FROM metadata WHERE message_id = 'arc-move'"] db/builder-function-kebab))))))

(deftest metadata-only-saves-write-only-the-language
  (let [cat (ensure-category "redetect-cat")]
    (db/save-headers [{:mime-type "text/plain" :subject "s" :message-id "redetect-1" :date 1 :in-reply-to nil}])
    (db/update-metadata-batch [{:message-id "redetect-1" :language nil :language-confidence 0 :category-id nil :category-confidence 0}])
    (db/update-metadata-category "redetect-1" cat 1.0)
    ;; A re-detection read the e-mail before the category change and writes its stale metadata.
    (#'db/save-buffer-logging-errors!
     (db/add-to-buffer {:header {:message-id "redetect-1"} :body [] :participants []
                        :metadata {:message-id "redetect-1" :language "deu" :language-confidence 0.8 :category-id nil :category-confidence 0}}
                       (db/empty-buffer) true))
    (let [stored (db/fetch-metadata "redetect-1")]
      (is (= "deu" (:language stored)))
      (is (= cat (:category-id stored)) "The category changed meanwhile is kept"))))

(deftest body-header-columns-fit-mariadb
  (let [row (db/fit-body-row {:mime-type "text/plain\u00e4" :charset (apply str (repeat 80 "x")) :transfer-encoding nil})]
    (is (= "text/plain" (:mime-type row)))
    (is (= 50 (count (:charset row))))
    (is (nil? (:transfer-encoding row)))))

(deftest only-utf8mb4-text-columns-pass-the-charset-check
  (is (= [] (db/text-charset-problems [{:table_name "bodies" :column_name "content" :character_set_name "utf8mb4"}])))
  (is (= ["headers.subject (latin1)"]
         (db/text-charset-problems [{:table_name "headers" :column_name "subject" :character_set_name "latin1"}
                                    {:table_name "bodies" :column_name "content" :character_set_name "UTF8MB4"}]))))

(deftest an-old-e-mail-saved-with-a-category-counts-from-its-saving
  (let [cat (ensure-category "retention-first-save")]
    (db/save-headers [{:mime-type "text/plain" :subject "2019" :message-id "ret-first" :date 100 :in-reply-to nil}])
    (db/update-metadata-batch [{:message-id "ret-first" :language "eng" :language-confidence 0.9 :category-id cat :category-confidence 1 :connection-id "conn-ret"}])
    (db/update-email-folder "ret-first" "Categories/X")
    (is (= [] (db/expired-emails cat 500)) "A folder scan or an old folder's parse does not trash it at once")
    (let [stamp (:categorized-at (next.jdbc/execute-one! (db/ds) ["SELECT categorized_at FROM metadata WHERE message_id = 'ret-first'"] db/builder-function-kebab))]
      (db/update-metadata-batch [{:message-id "ret-first" :language "deu" :language-confidence 0.9 :category-id cat :category-confidence 1}])
      (is (= stamp (:categorized-at (next.jdbc/execute-one! (db/ds) ["SELECT categorized_at FROM metadata WHERE message_id = 'ret-first'"] db/builder-function-kebab)))
          "Saving it again with the same category keeps the time"))))

(deftest one-batch-stores-an-e-mail-only-once
  (let [mail {:header {:message-id "dup-1"} :body [{:message-id "dup-1" :mime-type "application/pdf"}] :participants []}
        buffer (->> (db/empty-buffer) (db/add-to-buffer mail) (db/add-to-buffer mail))]
    (is (= 1 (count (:headers buffer))))
    (is (= 1 (count (:bodies buffer))))))

(deftest huge-text-parts-are-cut-to-fit-mariadb
  (is (= db/max-body-content-chars
         (count (:content (db/fit-body-row {:content (apply str (repeat (inc db/max-body-content-chars) "x"))}))))))

(deftest suggestion-filter-finds-e-mails-from-senders-of-a-category
  ;; The list's "Suggest for Category" filter on the real SQL: e-mails outside the category whose
  ;; sender address (or domain) also wrote e-mails that are in it.
  (let [temporary (ensure-category "suggest-temporary")
        work (ensure-category "suggest-work")
        mail (fn [id] {:mime-type "text/plain" :subject (str "Suggest " id) :message-id id :date 1000 :in-reply-to nil})
        ids ["sg-in-1" "sg-in-2" "sg-same" "sg-same-upper" "sg-domain" "sg-other"]]
    (db/save-headers (mapv mail ids))
    (db/save-contacts [{:contact-key "sg-news" :name "Shop" :address "news@shop-suggest.example"}
                        {:contact-key "sg-news-upper" :name "SHOP NEWS" :address "NEWS@Shop-Suggest.example"}
                        {:contact-key "sg-billing" :name "Billing" :address "billing@shop-suggest.example"}
                        {:contact-key "sg-friend" :name "Friend" :address "friend@else-suggest.example"}])
    (db/save-communications [{:message-id "sg-in-1" :contact-key "sg-news" :type :sender}
                              {:message-id "sg-in-2" :contact-key "sg-news" :type :from}
                              {:message-id "sg-same" :contact-key "sg-news" :type :sender}
                              {:message-id "sg-same-upper" :contact-key "sg-news-upper" :type :from}
                              {:message-id "sg-domain" :contact-key "sg-billing" :type :sender}
                              {:message-id "sg-other" :contact-key "sg-friend" :type :sender}
                              ;; Only as a recipient: the sender filter must not count it.
                              {:message-id "sg-other" :contact-key "sg-news" :type :receiver}])
    (db/update-metadata-category "sg-in-1" temporary 1.0)
    (db/update-metadata-category "sg-in-2" temporary 0.6)
    (db/update-metadata-category "sg-domain" work 1.0)
    (let [listed (fn [method]
                   (->> (app/fetch-emails {:db (db/->SqliteDB) :time-zone "UTC"}
                                          {:filter "all" :page 1 :size 100 :suggest-category (str temporary) :suggest-by method})
                        :data
                        (map #(-> % :header :message-id))
                        (filter (set ids))
                        set))]
      (is (= #{"sg-same" "sg-same-upper"} (listed "sender"))
          "Same sender address, ignoring case and display name; e-mails already in the category are left out")
      (is (= #{"sg-same" "sg-same-upper" "sg-domain"} (listed "domain"))
          "The same domain also finds another sender of it, even from another category"))))

(deftest model-suggestion-filter-uses-the-stored-scores-most-likely-first
  (let [temporary (ensure-category "model-suggest-temporary")
        other (ensure-category "model-suggest-other")
        mail (fn [id date] {:mime-type "text/plain" :subject (str "Model " id) :message-id id :date date :in-reply-to nil})
        ids ["ms-high" "ms-mid" "ms-low" "ms-in" "ms-unscored"]]
    (db/save-headers [(mail "ms-high" 100) (mail "ms-mid" 300) (mail "ms-low" 200) (mail "ms-in" 400) (mail "ms-unscored" 500)])
    (db/update-metadata-category "ms-in" temporary 1.0)
    (db/update-metadata-category "ms-mid" other 0.7)
    (db/save-category-scores! [["ms-high" temporary 0.9] ["ms-high" other 0.1]
                               ["ms-mid" temporary 0.6] ["ms-mid" other 0.4]
                               ["ms-low" temporary 0.2] ["ms-low" other 0.8]
                               ["ms-in" temporary 0.95]])
    (db/save-category-scores! [["ms-mid" temporary 0.65]])
    (is (= {temporary 0.65 other 0.4} (db/category-scores-of "ms-mid")) "Saving again replaces a score")
    (let [listed (fn [min-percent]
                   (->> (app/fetch-emails {:db (db/->SqliteDB) :time-zone "UTC"}
                                          {:filter "all" :page 1 :size 100 :suggest-category (str temporary)
                                           :suggest-by "model" :suggest-min min-percent})
                        :data
                        (map #(-> % :header :message-id))
                        (filter (set ids))))]
      (is (= ["ms-high" "ms-mid"] (listed "50"))
          "Scores from 50 % on, most likely first; the e-mail already in the category is left out")
      (is (= ["ms-high" "ms-mid" "ms-low"] (listed "10")))
      (is (= ["ms-high" "ms-mid"] (listed "nonsense")) "An invalid minimum falls back to 50 %"))
    (db/delete-all-category-scores!)
    (is (= {} (db/category-scores-of "ms-high")))))

(deftest scoring-run-replaces-the-stored-scores-of-e-mails-with-a-language
  (let [temporary (ensure-category "scoring-run-temporary")
        recorded (atom nil)
        mail (fn [id] {:mime-type "text/plain" :subject (str "Scoring " id) :message-id id :date 0 :in-reply-to nil})]
    (db/save-headers [(mail "sr-de") (mail "sr-none")])
    (db/update-metadata-language "sr-de" "de" 1.0)
    (db/save-category-scores! [["sr-none" temporary 0.5]])
    (with-redefs [analysis/category-scores-for-tokens-text (fn [tokens language]
                                                             (when (= "de" language)
                                                               [{:id temporary :confidence (if (string? tokens) 0.75 0.0)}]))
                  preferences/record-model-scores-started! (fn [])
                  preferences/record-model-scores! (fn [_ n _ _ complete?] (reset! recorded [n complete?]))]
      (reset! server/scoring-progress {:status :running :done 0 :scored 0 :failed 0 :total 0})
      (let [scored (server/score-all-emails!)]
        (is (pos? scored))
        (is (= [scored true] @recorded) "The run records how many e-mails got scores, and that it finished")
        (is (= {temporary 0.75} (db/category-scores-of "sr-de")) "Scored from its (cached) classification tokens")
        (is (= {} (db/category-scores-of "sr-none")) "Scores of an earlier run are dropped")
        (is (= (:total @server/scoring-progress) (:done @server/scoring-progress)) "The progress reaches the total")))))

(deftest replacing-scores-skips-vanished-e-mails-and-categories
  (let [kept (ensure-category "replace-scores-kept")
        mail (fn [id] {:mime-type "text/plain" :subject (str "Replace " id) :message-id id :date 0 :in-reply-to nil})]
    (db/save-headers [(mail "rs-a") (mail "rs-b")])
    (db/save-category-scores! [["rs-a" kept 0.3] ["rs-b" kept 0.4]])
    (db/replace-category-scores! ["rs-a" "rs-gone"] [["rs-a" kept 0.8] ["rs-gone" kept 0.9] ["rs-a" 987654 0.5]])
    (is (= {kept 0.8} (db/category-scores-of "rs-a"))
        "The page's scores are replaced; a deleted e-mail or category does not fail the page")
    (is (= {kept 0.4} (db/category-scores-of "rs-b")) "E-mails outside the page keep their scores")
    (db/replace-category-scores! ["rs-b"] [])
    (is (= {} (db/category-scores-of "rs-b")) "An e-mail that got no scores loses its old ones")))

(deftest scoring-run-survives-a-failing-page-and-skips-tiny-scores
  (let [temporary (ensure-category "scoring-fail-temporary")
        recorded (atom nil)
        mail (fn [id] {:mime-type "text/plain" :subject (str "Scoring " id) :message-id id :date 0 :in-reply-to nil})]
    (db/save-headers [(mail "sf-a") (mail "sf-b")])
    (db/update-metadata-language "sf-a" "de" 1.0)
    (db/update-metadata-language "sf-b" "de" 1.0)
    (with-redefs [analysis/category-scores-for-tokens-text (fn [_ _] [{:id temporary :confidence 0.004}])
                  db/replace-category-scores! (fn [_ _] (throw (ex-info "constraint" {})))
                  preferences/record-model-scores-started! (fn [])
                  preferences/record-model-scores! (fn [_ n _ _ complete?] (reset! recorded [n complete?]))]
      (reset! server/scoring-progress {:status :running :done 0 :scored 0 :failed 0 :total 0})
      (server/score-all-emails!)
      (is (false? (second @recorded)) "A page that could not be stored marks the run as incomplete")
      (is (pos? (:failed @server/scoring-progress))))
    (with-redefs [analysis/category-scores-for-tokens-text (fn [_ _] [{:id temporary :confidence 0.004}])
                  preferences/record-model-scores-started! (fn [])
                  preferences/record-model-scores! (fn [_ n _ _ complete?] (reset! recorded [n complete?]))]
      (reset! server/scoring-progress {:status :running :done 0 :scored 0 :failed 0 :total 0})
      (server/score-all-emails!)
      (is (true? (second @recorded)))
      (is (= {} (db/category-scores-of "sf-a")) "Scores below 1 % are not stored"))))

(deftest body-search-ids-honour-the-date-range-and-survive-a-large-match-set
  (db/save-headers [{:mime-type "text/plain" :subject "s" :message-id "bs-2024" :date 1717200000 :in-reply-to nil}
                    {:mime-type "text/plain" :subject "s" :message-id "bs-2020" :date 1577836800 :in-reply-to nil}])
  (db/save-bodies [{:message-id "bs-2024" :mime-type "text/plain" :content "a zebrafinch here"}
                   {:message-id "bs-2020" :mime-type "text/plain" :content "another zebrafinch"}])
  (let [in-2024 [:and [:>= :headers.date 1704067200] [:< :headers.date 1735689600]]]
    (is (= #{"bs-2024" "bs-2020"} (set (db/content-match-message-ids "zebrafinch" nil))))
    (is (= ["bs-2024"] (db/content-match-message-ids "zebrafinch" in-2024))
        "The date range narrows the body scan itself"))
  ;; Over max-inlined-search-ids the ids go to SQLite as one JSON parameter, not a repeated LIKE scan.
  (with-redefs [app/max-inlined-search-ids 1]
    (is (= #{"bs-2024" "bs-2020"}
           (->> (app/fetch-emails {:db (db/->SqliteDB) :db-type :sqlite :time-zone "UTC"}
                                  {:filter "all" :search-text "zebrafinch" :page 1 :size 100})
                :data (map #(-> % :header :message-id)) set)))))

(deftest an-e-mail-of-new-years-night-counts-in-the-year-of-plaunas-time-zone
  ;; 2024-12-31 23:30 UTC is 2025-01-01 00:30 in Berlin.
  (db/save-headers [{:mime-type "text/plain" :subject "happy new year" :message-id "new-year-1" :date 1735687800 :in-reply-to nil}])
  (let [count-in (fn [zone year] (or (some #(when (= (str year) (str (:time-bucket %))) (:count %))
                                            (db/yearly-email-stats (java.time.ZoneId/of zone)))
                                      0))]
    (is (= (inc (count-in "UTC" 2025)) (count-in "Europe/Berlin" 2025)))
    (is (= (dec (count-in "UTC" 2024)) (count-in "Europe/Berlin" 2024)))))

(deftest sqlite-schema-changes-run-without-foreign-keys
  ;; A table rebuild drops the old table; with foreign keys on, that deletes (or cascades into) every
  ;; row that points at it.
  (let [urls (atom [])
        get-datasource next.jdbc/get-datasource
        this-thread (Thread/currentThread)]
    ;; Only this thread's calls: background work of other tests may open the database meanwhile.
    (with-redefs [next.jdbc/get-datasource (fn [spec]
                                             (when (identical? this-thread (Thread/currentThread))
                                               (swap! urls conj (:jdbcUrl spec)))
                                             (get-datasource spec))]
      (db/flyway))
    (is (seq @urls))
    (is (not-any? #(clojure.string/includes? % "foreign_keys") @urls)))
  (is (clojure.string/includes? (db/sqlite-url) "foreign_keys=true") "Everything else runs with them"))

(deftest caching-tokens-waits-for-another-write-instead-of-failing
  ;; A transaction that reads before it writes fails at once on SQLite when another connection holds
  ;; the write lock; one that starts with a write waits for it like any write.
  (db/save-headers [{:mime-type "text/plain" :subject "busy" :message-id "busy-1" :date 0 :in-reply-to nil}])
  (with-open [^java.sql.Connection other (next.jdbc/get-connection (db/ds))]
    (.setAutoCommit other false)
    (next.jdbc/execute! other ["UPDATE headers SET subject = 'busy, locked' WHERE message_id = 'busy-1'"])
    (let [saving (future (db/save-training-tokens! {"busy-1" "subject:busy"} 7))]
      (Thread/sleep 300)
      (is (not (realized? saving)) "Still waiting for the other write")
      (.commit other)
      (deref saving 10000 :timed-out)
      (is (= {"busy-1" "subject:busy"} (db/fetch-training-tokens-for ["busy-1"] 7))))))
