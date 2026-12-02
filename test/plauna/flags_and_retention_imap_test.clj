(ns plauna.flags-and-retention-imap-test
  "Apple Mail flags and moving expired e-mails to the trash, against a real IMAP server (GreenMail)."
  (:require [clojure.test :refer :all]
            [next.jdbc :as jdbc]
            [plauna.client :as client]
            [plauna.core.email]
            [plauna.database :as db]
            [plauna.files :as files]
            [plauna.server :as server]
            [taoensso.telemere :as t])
  (:import (com.icegreen.greenmail.util GreenMail ServerSetupTest)
           (jakarta.mail Flags$Flag Folder Message Message$RecipientType Session Store)
           (jakarta.mail.internet InternetAddress MimeMessage)
           (jakarta.mail.search MessageIDTerm)
           (java.util Properties)))

(t/set-ns-filter! {:disallow "plauna.*"})

(def ^:private imap-user "flags@localhost")

(defn- connection-config [^GreenMail greenmail]
  {:id "conn-flags" :host "127.0.0.1" :port (.getPort (.getImap greenmail)) :security "plain"
   :user imap-user :secret "secret" :folder "INBOX" :auth-type "basic"})

(defn- message [message-id]
  (doto (MimeMessage. (Session/getInstance (Properties.)))
    (.setFrom (InternetAddress. "parcels@example.com"))
    (.setRecipient Message$RecipientType/TO (InternetAddress. imap-user))
    (.setSubject message-id)
    (.setText "Your parcel is on its way")
    (.saveChanges)
    (.setHeader "Message-ID" message-id)))

(defn- flags-of
  "#{:flagged keyword...} of message-id in folder-name, or nil when it is not there."
  [config folder-name message-id]
  (with-open [^Store store (client/login config)]
    (let [folder (.getFolder store ^String folder-name)]
      (.open folder Folder/READ_ONLY)
      (try
        (when-let [^Message found (first (.search folder (MessageIDTerm. message-id)))]
          (into (if (.isSet found Flags$Flag/FLAGGED) #{:flagged} #{})
                (.getUserFlags (.getFlags found))))
        (finally (.close folder false))))))

(deftest a-failing-account-is-counted-not-thrown
  (with-redefs [client/connection-data-from-id (fn [_] {:config {:id "broken" :host "127.0.0.1" :port 1 :security "plain"
                                                                 :user "x" :secret "y" :folder "INBOX" :auth-type "basic"}})
                client/connected? (constantly true)]
    (is (= {:failed 2} (client/trash-expired-emails! "broken" [{:message-id "<a@x>" :folder "INBOX"} {:message-id "<b@x>" :folder "INBOX"}])))
    (is (= {:failed 1} (client/apply-flags! "broken" [{:message-id "<a@x>" :folder "INBOX" :flag "red"}]))))
  (with-redefs [client/connection-data-from-id (constantly nil)]
    (is (= {:offline 1} (client/apply-flags! "gone" [{:message-id "<a@x>" :folder "INBOX" :flag "red"}])))
    (is (= {} (client/apply-flags! "gone" [])))))

(deftest flags-and-expired-emails-on-a-real-imap-server
  (let [greenmail (doto (GreenMail. ServerSetupTest/IMAP) (.start))]
    (try
      (.setUser greenmail imap-user "secret")
      (let [config (connection-config greenmail)
            inbox [{:message-id "<go@x>" :folder "INBOX"}
                   {:message-id "<kept@x>" :folder "INBOX"}]
            marked (atom [])]
        (with-open [^Store store (client/login config)]
          (.appendMessages (.getFolder store "INBOX") (into-array Message [(message "<go@x>") (message "<kept@x>")]))
          (.create (.getFolder store "Trash") Folder/HOLDS_MESSAGES))
        (with-redefs [client/connection-data-from-id (fn [_] {:config config})
                      client/connected? (constantly true)
                      db/still-expired? (constantly true)
                      db/mark-email-expired! (fn [message-id folder] (swap! marked conj [message-id folder]))
                      ;; "parcels" keeps its e-mails in the INBOX; "work" files into its own folder.
                      db/category-by-name (fn [name] ({"parcels" {:name "parcels" :destination_folder "INBOX" :flag_color "orange"}
                                                       "work" {:name "work" :destination_folder "Work" :flag_color nil}} name))
                      db/update-email-folder (fn [& _] nil)
                      db/update-email-connection (fn [& _] nil)]

          (testing "an orange flag is the plain flag plus color bit 0"
            (is (= {:flagged 2} (client/apply-flags! "conn-flags" (mapv #(assoc % :flag "orange") inbox))))
            (is (= #{:flagged "$MailFlagBit0"} (flags-of config "INBOX" "<go@x>"))))

          (testing "a new color replaces the old bits"
            (client/apply-flags! "conn-flags" (mapv #(assoc % :flag "gray") inbox))
            (is (= #{:flagged "$MailFlagBit1" "$MailFlagBit2"} (flags-of config "INBOX" "<go@x>"))))

          (testing "the user takes the flag away from one e-mail"
            (with-open [^Store store (client/login config)]
              (let [folder (.getFolder store "INBOX")]
                (.open folder Folder/READ_WRITE)
                (try (client/set-category-flag! folder (seq (.search folder (MessageIDTerm. "<kept@x>"))) :clear)
                     (finally (.close folder false)))))
            (is (= #{} (flags-of config "INBOX" "<kept@x>"))))

          (testing "expired e-mails go to the trash unless unflagged or gone"
            (is (= {:trashed 1 :protected 1 :missing 1}
                   (client/trash-expired-emails! "conn-flags"
                                                 (mapv #(assoc % :protect? true :category "parcels")
                                                       (conj inbox {:message-id "<moved-away@x>" :folder "INBOX"})))))
            (is (nil? (flags-of config "INBOX" "<go@x>")))
            (is (= #{:flagged "$MailFlagBit1" "$MailFlagBit2"} (flags-of config "Trash" "<go@x>"))
                "The e-mail keeps its flag in the trash")
            (is (= #{} (flags-of config "INBOX" "<kept@x>")) "The unflagged e-mail stays in the inbox")
            (is (= [["<go@x>" "Trash"]] @marked)))

          (testing "an e-mail outside its category's folder is not touched"
            (is (= {:elsewhere 1}
                   (client/trash-expired-emails! "conn-flags" [{:message-id "<kept@x>" :folder "INBOX" :category "work" :protect? false}])))
            (is (= #{} (flags-of config "INBOX" "<kept@x>"))))

          (testing "a recategorization flags the e-mail in its new folder, after the move"
            (with-open [^Store store (client/login config)]
              (.create (.getFolder store "Work") Folder/HOLDS_MESSAGES))
            (is (true? (client/move-message-on-dedicated-store! config "INBOX" "Work" "<kept@x>" "green")))
            (is (nil? (flags-of config "INBOX" "<kept@x>")))
            (is (= #{:flagged "$MailFlagBit0" "$MailFlagBit1"} (flags-of config "Work" "<kept@x>"))))))
      (finally (.stop greenmail)))))

(deftest removing-a-category-during-retention-keeps-the-email-in-imap
  (let [greenmail (doto (GreenMail. ServerSetupTest/IMAP) (.start))
        database (java.io.File/createTempFile "plauna-retention-" ".db")
        listed (promise)
        resume (promise)
        find-by-id client/find-by-message-id
        kept-inline "<keep-from-list@example.test>"
        kept-details "<keep-from-details@example.test>"
        expired "<still-expired@example.test>"
        ids [kept-inline kept-details expired]]
    (try
      (.setUser greenmail imap-user "secret")
      (let [{connection-id :id :as config} (connection-config greenmail)]
        (with-redefs [files/path-to-db-file (constantly (.getPath database))
                      client/connection-data-from-id (constantly {:config config})
                      client/connected? (constantly true)
                      client/find-by-message-id (fn [folder message-id]
                                                  (let [found (find-by-id folder message-id)]
                                                    (when (= message-id kept-inline)
                                                      (deliver listed (boolean (seq found)))
                                                      (when-not (deref resume 5000 false)
                                                        (throw (ex-info "Retention test did not resume" {}))))
                                                    found))]
          (db/create-db)
          (db/create-category "parcels" "INBOX" nil nil 1)
          (let [category-id (:id (db/category-by-name "parcels"))]
            (db/save-headers (mapv (fn [id date] {:message-id id :date date}) ids [100 200 300]))
            (db/update-metadata-batch (mapv (fn [id] {:message-id id :category-id category-id :connection-id connection-id}) ids))
            (doseq [id ids]
              (db/update-email-folder id "INBOX"))
            (jdbc/execute! (db/ds) ["UPDATE metadata SET categorized_at = NULL"]))
          (with-open [^Store store (client/login config)]
            (.appendMessages (.getFolder store "INBOX") (into-array Message (map message ids)))
            (.create (.getFolder store "Trash") Folder/HOLDS_MESSAGES))
          (let [routes (server/make-routes {})
                run (future (server/run-retention!))]
            (try
              (is (true? (deref listed 5000 false)) "The active retention run has already found the candidate on IMAP")
              (is (= 204 (:status (routes {:request-method :post :uri "/metadata/category"
                                          :params {:message-id kept-inline :category ""}}))))
              (is (= 303 (:status (routes {:request-method :post :uri "/metadata"
                                          :params {:message-id kept-details :category "" :language "eng"
                                                   :category-confidence "1" :language-confidence "1" :move "on"}}))))
              (finally (deliver resume true)))
            (is (= {:skipped 2 :trashed 1} (deref run 5000 {})) "The other expired e-mail is still moved")
            (doseq [kept [kept-inline kept-details]]
              (is (= #{} (flags-of config "INBOX" kept)))
              (is (nil? (flags-of config "Trash" kept)))
              (is (= "INBOX" (db/email-folder kept)))
              (is (nil? (:category-id (db/email-category-state kept)))))
            (is (= #{} (flags-of config "Trash" expired))))))
      (finally
        (.stop greenmail)
        (.delete database)))))

(deftest a-non-ascii-message-id-is-stored-in-ascii-and-found-on-the-server
  (let [greenmail (doto (GreenMail. ServerSetupTest/IMAP) (.start))]
    (try
      (.setUser greenmail imap-user "secret")
      (let [config (connection-config greenmail)
            utf8-session (Session/getInstance (doto (Properties.) (.put "mail.mime.allowutf8" "true")))
            raw-id "<rückgabe-1@beispiel.de>"]
        (with-open [^Store store (client/login config)]
          (.appendMessages (.getFolder store "INBOX")
                           (into-array Message [(doto (MimeMessage. utf8-session)
                                                  (.setFrom (InternetAddress. "shop@example.com"))
                                                  (.setSubject "Rückgabe")
                                                  (.setText "Ihre Rückgabe")
                                                  (.saveChanges)
                                                  (.setHeader "Message-ID" raw-id))])))
        (let [stored-id (with-open [^Store store (client/login config)]
                          (let [folder (.getFolder store "INBOX")]
                            (.open folder Folder/READ_ONLY)
                            (try (client/message-id-of (first (.getMessages folder)))
                                 (finally (.close folder false)))))]
          (is (every? #(< (int %) 128) stored-id) "MariaDB's ASCII columns accept the stored id")
          (is (= raw-id (plauna.core.email/imap-message-id stored-id)))
          (with-redefs [client/connection-data-from-id (fn [_] {:config config})
                        client/connected? (constantly true)]
            (is (= {:flagged 1} (client/apply-flags! "conn-flags" [{:message-id stored-id :folder "INBOX" :flag "red"}]))
                "The IMAP search finds the e-mail by its real Message-ID"))))
      (finally (.stop greenmail)))))

(deftest a-recategorization-creates-no-folder-on-an-account-without-the-e-mail
  (let [greenmail (doto (GreenMail. ServerSetupTest/IMAP) (.start))]
    (try
      (.setUser greenmail imap-user "secret")
      (let [config (connection-config greenmail)]
        (is (= :not-found (client/move-message-on-dedicated-store! config "INBOX" "Work/Clients" "<absent@x>" nil)))
        (with-open [^Store store (client/login config)]
          (is (false? (.exists (.getFolder store "Work/Clients"))))))
      (finally (.stop greenmail)))))

(deftest batch-moves-report-in-place-and-deleted-folders
  (let [greenmail (doto (GreenMail. ServerSetupTest/IMAP) (.start))]
    (try
      (.setUser greenmail imap-user "secret")
      (let [config (connection-config greenmail)]
        (with-open [^Store store (client/login config)]
          (.create (.getFolder store "Work") Folder/HOLDS_MESSAGES)
          (.appendMessages (.getFolder store "Work") (into-array Message [(message "<placed@x>")])))
        (with-redefs [client/connection-data-from-id (fn [_] {:config config :store nil})
                      db/placed-by-clean-up? (constantly false)
                      client/connected? (constantly true)
                      client/category-flag-color (constantly nil)
                      client/inbox-or-category-folder-name (fn [_ category _] (if (= "work" category) "Work" "Other"))
                      client/inbox-or-default-category-folder-name (fn [_ category _] (if (= "work" category) "Work" "Other"))
                      db/email-folder (fn [message-id] (if (#{"<placed@x>" "<elsewhere@x>"} message-id) "Work" "Deleted"))
                      ;; Both recorded on another account: in place here only where this account holds it.
                      db/email-location (fn [_] {:folder "Work" :connection-id "other-account"})
                      db/update-email-folder (fn [& _] [{:next.jdbc/update-count 1}])
                      db/update-email-connection (fn [& _] nil)]
          (is (= [:in-place :not-found :not-found :not-found]
                 (client/move-emails-by-id! "conn-flags" [{:message-id "<placed@x>" :category "work"}
                                                          {:message-id "<elsewhere@x>" :category "work"}
                                                          {:message-id "<gone-1@x>" :category "work"}
                                                          {:message-id "<gone-2@x>" :category "work"}]))
              "Already filed counts as in place; one of another account that is not here and a deleted source folder as not found")))
      (finally (.stop greenmail)))))

(deftest imap-envelopes-give-sender-and-from
  (let [greenmail (doto (GreenMail. ServerSetupTest/IMAP) (.start))]
    (try
      (.setUser greenmail imap-user "secret")
      (let [config (connection-config greenmail)]
        (with-open [^Store store (client/login config)]
          (.appendMessages (.getFolder store "INBOX")
                           (into-array Message [(doto (message "<list@x>")
                                                  (.setSender (InternetAddress. "bounce@mcsv.net")))])))
        (with-open [^Store store (client/login config)]
          (let [folder (.getFolder store "INBOX")]
            (.open folder Folder/READ_ONLY)
            (try
              (let [email (client/message->email (first (.getMessages folder)))]
                (is (= #{[:sender "bounce@mcsv.net"] [:from "parcels@example.com"] [:receiver imap-user]}
                       (set (map (juxt :type :address) (:participants email))))))
              (finally (.close folder false))))))
      (finally (.stop greenmail)))))

(deftest a-message-id-search-only-acts-on-the-exact-message
  (let [greenmail (doto (GreenMail. ServerSetupTest/IMAP) (.start))]
    (try
      (.setUser greenmail imap-user "secret")
      (let [config (connection-config greenmail)]
        (with-open [^Store store (client/login config)]
          (.appendMessages (.getFolder store "INBOX") (into-array Message [(message "<abc@example.com>") (message "<ABC@example.com>") (message "<xabc@example.com>")]))
          (.create (.getFolder store "Work") Folder/HOLDS_MESSAGES))
        (with-redefs [db/update-email-folder (fn [& _] [{:next.jdbc/update-count 1}])
                      db/update-email-connection (fn [& _] nil)]
          (is (true? (client/move-message-on-dedicated-store! config "INBOX" "Work" "<abc@example.com>" nil))))
        (is (= #{} (flags-of config "Work" "<ABC@example.com>")) "The search finds case variants too ...")
        (with-open [^Store store (client/login config)]
          (let [count-in (fn [name] (let [f (doto (.getFolder store ^String name) (.open Folder/READ_ONLY))]
                                      (try (.getMessageCount f) (finally (.close f false)))))]
            (is (= 1 (count-in "Work")) "... but only the exact Message-ID is moved")
            (is (= 2 (count-in "INBOX")) "<ABC@example.com> and <xabc@example.com> stay"))))
      (finally (.stop greenmail)))))

(deftest retention-keeps-the-copy-the-user-unflagged
  (let [greenmail (doto (GreenMail. ServerSetupTest/IMAP) (.start))]
    (try
      (.setUser greenmail imap-user "secret")
      (let [config (connection-config greenmail)]
        (with-open [^Store store (client/login config)]
          (.appendMessages (.getFolder store "INBOX") (into-array Message [(message "<twice@x>") (message "<twice@x>")]))
          (.create (.getFolder store "Trash") Folder/HOLDS_MESSAGES)
          (let [inbox (doto (.getFolder store "INBOX") (.open Folder/READ_WRITE))]
            (try (.setFlag (first (.getMessages inbox)) Flags$Flag/FLAGGED true)
                 (finally (.close inbox false)))))
        (with-redefs [client/connection-data-from-id (fn [_] {:config config})
                      client/connected? (constantly true)
                      db/still-expired? (constantly true)
                      db/mark-email-expired! (fn [& _] (throw (ex-info "A kept copy must keep the record" {})))
                      db/category-by-name (fn [_] {:name "parcels" :destination_folder "INBOX" :flag_color "orange"})]
          (is (= {:protected 1} (client/trash-expired-emails! "conn-flags" [{:message-id "<twice@x>" :folder "INBOX" :protect? true :category "parcels"}]))))
        (with-open [^Store store (client/login config)]
          (let [count-in (fn [name] (let [f (doto (.getFolder store ^String name) (.open Folder/READ_ONLY))]
                                      (try (.getMessageCount f) (finally (.close f false)))))]
            (is (= 1 (count-in "Trash")) "The flagged copy goes")
            (is (= 1 (count-in "INBOX")) "The unflagged copy stays"))))
      (finally (.stop greenmail)))))

(defn- message-ids-in
  "The Message-IDs in folder-name, or nil when the folder does not exist."
  [config folder-name]
  (with-open [^Store store (client/login config)]
    (let [folder (.getFolder store ^String folder-name)]
      (when (.exists folder)
        (.open folder Folder/READ_ONLY)
        (try (set (map #(first (.getHeader ^Message % "Message-ID")) (.getMessages folder)))
             (finally (.close folder false)))))))

(deftest the-holding-folder-on-a-real-imap-server
  (let [greenmail (doto (GreenMail. ServerSetupTest/IMAP) (.start))]
    (try
      (.setUser greenmail imap-user "secret")
      (let [config (connection-config greenmail)
            archived (atom [])
            trashed (atom [])]
        (with-open [^Store store (client/login config)]
          (doto (.getFolder store "Temp") (.create Folder/HOLDS_MESSAGES))
          (.appendMessages (.getFolder store "Temp") (into-array Message [(message "<t1@x>") (message "<t2@x>")]))
          (.create (.getFolder store "Trash") Folder/HOLDS_MESSAGES))
        (with-redefs [client/connection-data-from-id (fn [_] {:config config})
                      client/connected? (constantly true)
                      db/still-archive-due? (constantly true)
                      db/still-expired? (constantly true)
                      db/mark-email-archived! (fn [message-id folder] (swap! archived conj [message-id folder]))
                      db/mark-email-expired! (fn [message-id folder] (swap! trashed conj [message-id folder]))
                      db/category-by-name (fn [name] ({"temp" {:name "temp" :destination_folder "Temp"}} name))]

          (testing "due e-mails move from the category folder to a holding folder that is created on the way"
            (is (nil? (message-ids-in config "Temporary")))
            (is (= {:archived 1 :missing 1}
                   (client/archive-due-emails! "conn-flags"
                                               [{:message-id "<t1@x>" :folder "Temp" :category "temp" :archive-folder "Temporary" :protect? false}
                                                {:message-id "<gone@x>" :folder "Temp" :category "temp" :archive-folder "Temporary" :protect? false}])))
            (is (= #{"<t1@x>"} (message-ids-in config "Temporary")))
            (is (= #{"<t2@x>"} (message-ids-in config "Temp")))
            (is (= [["<t1@x>" "Temporary"]] @archived))
            (with-open [^Store store (client/login config)]
              (is (.isSubscribed (.getFolder store "Temporary")) "The new folder is subscribed, so mail programs show it")))

          (testing "an e-mail outside its category's folder is not moved"
            (is (= {:elsewhere 1}
                   (client/archive-due-emails! "conn-flags"
                                               [{:message-id "<t2@x>" :folder "INBOX" :category "temp" :archive-folder "Temporary" :protect? false}]))))

          (testing "an e-mail that was already in the holding folder is not claimed"
            (reset! archived [])
            (is (= {:elsewhere 1}
                   (client/archive-due-emails! "conn-flags"
                                               [{:message-id "<t1@x>" :folder "Temporary" :category "temp" :archive-folder "Temporary" :protect? false}])))
            (is (= [] @archived)))

          (testing "an e-mail moved by a run that stopped before recording it is recorded now"
            (with-open [^Store store (client/login config)]
              (.appendMessages (.getFolder store "Temporary") (into-array Message [(message "<interrupted@x>")])))
            (is (= {:archived 1}
                   (client/archive-due-emails! "conn-flags"
                                               [{:message-id "<interrupted@x>" :folder "Temp" :category "temp" :archive-folder "Temporary" :protect? false}])))
            (is (= [["<interrupted@x>" "Temporary"]] @archived))
            (reset! archived []))

          (testing "the trash takes an e-mail of the holding folder only from there"
            (is (= {:trashed 1 :elsewhere 1}
                   (client/trash-expired-emails! "conn-flags"
                                                 [{:message-id "<t1@x>" :folder "Temporary" :category "temp" :archive-folder "Temporary" :protect? false}
                                                  ;; Moved back into the category folder by the user: kept.
                                                  {:message-id "<t2@x>" :folder "Temp" :category "temp" :archive-folder "Temporary" :protect? false}])))
            (is (= #{"<interrupted@x>"} (message-ids-in config "Temporary")))
            (is (= #{"<t1@x>"} (message-ids-in config "Trash")))
            (is (= #{"<t2@x>"} (message-ids-in config "Temp")))
            (is (= [["<t1@x>" "Trash"]] @trashed)))

          (testing "flags reach the holding folder only for an e-mail Plauna moved there"
            (with-open [^Store store (client/login config)]
              (.appendMessages (.getFolder store "Temporary") (into-array Message [(message "<held@x>") (message "<foreign@x>")])))
            (is (= {:flagged 1 :elsewhere 1}
                   (client/apply-flags! "conn-flags"
                                        [{:message-id "<held@x>" :folder "Temporary" :category "temp" :flag "red" :archived-folder "Temporary"}
                                         {:message-id "<foreign@x>" :folder "Temporary" :category "temp" :flag "red" :archived-folder nil}])))
            (is (= #{} (flags-of config "Temporary" "<foreign@x>"))))

          (testing "an e-mail Plauna held before a category change back and forth is taken over again"
            (reset! archived [])
            (is (= {:archived 1}
                   (client/archive-due-emails! "conn-flags"
                                               [{:message-id "<held@x>" :folder "Temporary" :category "temp" :archive-folder "Temporary"
                                                 :archived-folder "Temporary" :protect? false}])))
            (is (= [["<held@x>" "Temporary"]] @archived))
            (is (contains? (message-ids-in config "Temporary") "<held@x>") "Nothing is moved"))

          (testing "a batch move leaves an e-mail the clean-up placed meanwhile where it is"
            (with-redefs [db/placed-by-clean-up? (fn [message-id] (= "<held@x>" message-id))
                          db/email-folder (constantly "Temporary")]
              (is (= [:in-place] (client/move-emails-by-id! "conn-flags" [{:message-id "<held@x>" :category "temp"}]))))
            (is (contains? (message-ids-in config "Temporary") "<held@x>")))

          (testing "a category that holds its e-mails in its own folder only starts the clock"
            (reset! archived [])
            (is (= {:archived 1}
                   (client/archive-due-emails! "conn-flags"
                                               [{:message-id "<t2@x>" :folder "Temp" :category "temp" :archive-folder "Temp" :protect? false}])))
            (is (= #{"<t2@x>"} (message-ids-in config "Temp")))
            (is (= [["<t2@x>" "Temp"]] @archived)))))
      (finally (.stop greenmail)))))

(deftest the-holding-folder-keeps-unflagged-copies-and-reports-a-refused-folder
  (let [greenmail (doto (GreenMail. ServerSetupTest/IMAP) (.start))]
    (try
      (.setUser greenmail imap-user "secret")
      (let [config (connection-config greenmail)
            due (fn [message-id] {:message-id message-id :folder "Parcels" :category "parcels" :archive-folder "Temporary" :protect? true})]
        (with-open [^Store store (client/login config)]
          (doto (.getFolder store "Parcels") (.create Folder/HOLDS_MESSAGES))
          ;; <twice@x> twice, <plain@x> and <flagged@x> once each.
          (.appendMessages (.getFolder store "Parcels")
                           (into-array Message [(message "<twice@x>") (message "<twice@x>") (message "<plain@x>") (message "<flagged@x>")])))
        (with-redefs [client/connection-data-from-id (fn [_] {:config config})
                      client/connected? (constantly true)
                      db/still-archive-due? (constantly true)
                      db/mark-email-archived! (fn [& _] nil)
                      db/category-by-name (fn [name] ({"parcels" {:name "parcels" :destination_folder "Parcels" :flag_color "orange"}} name))
                      db/update-email-folder (fn [& _] nil)
                      db/update-email-connection (fn [& _] nil)]
          ;; Flag one copy of <twice@x> and <flagged@x>; <plain@x> stays unflagged.
          (with-open [^Store store (client/login config)]
            (let [folder (.getFolder store "Parcels")]
              (.open folder Folder/READ_WRITE)
              (try (client/set-category-flag! folder [(first (.search folder (MessageIDTerm. "<twice@x>")))] "orange")
                   (client/set-category-flag! folder (seq (.search folder (MessageIDTerm. "<flagged@x>"))) "orange")
                   (finally (.close folder false)))))

          (testing "an unflagged e-mail, or one with an unflagged copy, stays as a whole"
            (is (= {:protected 2 :archived 1}
                   (client/archive-due-emails! "conn-flags" (mapv due ["<twice@x>" "<plain@x>" "<flagged@x>"]))))
            (is (= #{"<flagged@x>"} (message-ids-in config "Temporary")))
            (with-open [^Store store (client/login config)]
              (let [folder (.getFolder store "Parcels")]
                (.open folder Folder/READ_ONLY)
                (try (is (= 2 (count (.search folder (MessageIDTerm. "<twice@x>")))) "Neither copy was moved")
                     (finally (.close folder false))))))

          (testing "a holding folder the server refuses keeps the e-mails and says so"
            (with-redefs [client/ensure-folder-exists! (fn [_] (throw (jakarta.mail.MessagingException. "NO not allowed")))]
              (is (= {:no-holding-folder 1}
                     (client/archive-due-emails! "conn-flags" [(assoc (due "<plain@x>") :protect? false :archive-folder "Refused")])))))))
      (finally (.stop greenmail)))))
