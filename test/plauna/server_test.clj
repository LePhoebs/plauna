(ns plauna.server-test
  (:require [clojure.string :as str]
            [clojure.test :refer :all]
            [honey.sql :as honey]
            [plauna.analysis :as analysis]
            [plauna.application :as app]
            [plauna.auth :as auth]
            [plauna.client :as client]
            [plauna.client.oauth :as oauth]
            [plauna.database :as db]
            [plauna.db-config]
            [plauna.db-migration]
            [plauna.files :as files]
            [plauna.preferences :as preferences]
            [plauna.server :as server]
            [next.jdbc])
  (:import [java.time Instant LocalTime ZoneId ZonedDateTime]
           [java.util.concurrent ScheduledExecutorService TimeUnit]))

(deftest statistics-queries-are-portable-and-fully-aggregated
  (let [captured (atom [])]
    (with-redefs [db/query-db (fn [query] (swap! captured conj query) [])]
      (server/mime-type-statistics)
      (server/language-statistics)
      (server/category-statistics))
    (let [sql (mapv #(first (honey/format % {:inline true})) @captured)]
      (is (= 3 (count sql)))
      (is (every? #(str/includes? % "COUNT(headers.message_id)") sql))
      (is (every? #(not (re-find #"(?i)\binterval\b" %)) sql))
      (is (str/includes? (second sql) "LEFT JOIN metadata"))
      (is (str/includes? (nth sql 2) "LEFT JOIN categories")))))

(deftest yearly-statistics-query-does-not-use-a-reserved-alias
  (doseq [[mariadb? expected-bucket]
          [[true "YEAR(TIMESTAMPADD(second, date + 3600, '1970-01-01'))"]
           [false "STRFTIME('%Y', date + 3600, 'unixepoch')"]]]
    (with-redefs [db/mariadb? (constantly mariadb?)]
      (let [sql (first (honey/format (db/email-statistics-query (ZoneId/of "Europe/Berlin"))))]
        (is (str/includes? sql (str expected-bucket " AS time_bucket")))
        (is (str/includes? sql (str "GROUP BY " expected-bucket)))
        (is (not (re-find #"(?i)\bAS\s+interval\b" sql))))))
  "MariaDB and SQLite aggregate by year in SQL instead of returning one row per timestamp")

(defn- ok-handler [_] {:status 200 :body "secret"})

(deftest automatic-training-retries-after-a-failed-run-and-does-not-start-twice
  (let [attempts (atom 0)
        completed (promise)
        executor (atom nil)]
    (try
      (with-redefs [preferences/record-successful-training! (fn [_])
                    server/write-emails-to-training-files-and-train
                    (fn []
                      (if (= 1 (swap! attempts inc))
                        (throw (ex-info "simulated training failure" {}))
                        (do (deliver completed true)
                            nil)))]
        (let [^ScheduledExecutorService first-executor
              (server/start-training-scheduler! 0 10 TimeUnit/MILLISECONDS)
              second-executor (server/start-training-scheduler! 0 10 TimeUnit/MILLISECONDS)]
          (reset! executor first-executor)
          (is (identical? first-executor second-executor)
              "Starting the scheduler twice reuses the existing schedule")
          (is (true? (deref completed 1000 false))
              "A failed automatic run does not prevent the next training attempt")
          (is (<= 2 @attempts))))
      (finally
        (server/stop-training-scheduler!)
        (when-let [^ScheduledExecutorService ex @executor]
          (is (.isShutdown ex) "Stopping Plauna also shuts down automatic training")))))
  "Automatic training remains periodic after errors and has only one scheduler")

(deftest daily-training-schedule-uses-a-wall-clock-time-and-catches-up-missed-runs
  (let [zone (ZoneId/of "Europe/Berlin")
        time (LocalTime/parse "02:00")
        before (ZonedDateTime/of 2026 8 7 1 0 0 0 zone)
        after (ZonedDateTime/of 2026 8 7 3 0 0 0 zone)
        successful-today (Instant/parse "2026-08-07T00:05:00Z")
        successful-yesterday (Instant/parse "2026-08-06T00:05:00Z")]
    (is (= (* 60 60 1000)
           (server/daily-training-delay-millis before time nil))
        "Before today's time, a new installation waits until that time")
    (is (zero? (server/daily-training-delay-millis after time nil))
        "After today's time, a missing first run starts immediately")
    (is (= (* 23 60 60 1000)
           (server/daily-training-delay-millis after time successful-today))
        "A completed daily run schedules tomorrow at the configured time")
    (is (zero? (server/daily-training-delay-millis after time successful-yesterday))
        "A restart catches up when today's run was missed")))

(deftest categorization-model-switch-requires-the-exact-confirmation
  (let [calls (atom [])]
    (with-redefs [preferences/categorization-model (fn [] "naive-bayes")
                  server/train-categorization-model! (fn [model] (swap! calls conj [:train model]))
                  preferences/update-preference (fn [& args] (swap! calls conj [:update args]))]
      (let [result (server/switch-categorization-model!
                    {:model "maxent" :use-current-categories "true" :confirmation "start training"})]
        (is (= :alert (:type result)))
        (is (empty? @calls) "Neither training nor the preference changes without exact confirmation")))))

(deftest categorization-model-switch-trains-before-activating-the-target
  (let [calls (atom [])]
    (with-redefs [preferences/categorization-model (fn [] "naive-bayes")
                  server/train-categorization-model! (fn [model] (swap! calls conj [:train model]) nil)
                  preferences/update-preference (fn [key value] (swap! calls conj [:update key value]))
                  preferences/record-successful-training! (fn [_] (swap! calls conj [:record-success]))]
      (let [result (server/switch-categorization-model!
                    {:model "maxent"
                     :use-current-categories "true"
                     :confirmation server/model-switch-confirmation})]
        (is (= :success (:type result)))
        (is (= [[:train "maxent"]
                [:update :categorization-algorithm "maxent"]
                [:record-success]]
               @calls)
            "The active setting changes only after target training completed")))))

(deftest failed-model-migration-keeps-the-previous-model-active
  (let [updates (atom [])]
    (with-redefs [preferences/categorization-model (fn [] "naive-bayes")
                  server/train-categorization-model! (fn [_] (throw (ex-info "training failed" {})))
                  preferences/update-preference (fn [& args] (swap! updates conj args))]
      (let [result (server/switch-categorization-model!
                    {:model "maxent"
                     :use-current-categories "true"
                     :confirmation server/model-switch-confirmation})]
        (is (= :alert (:type result)))
        (is (empty? @updates) "A failed target model is never made active")))))

(deftest first-switch-cannot-skip-training-when-no-target-model-exists
  (with-redefs [preferences/categorization-model (fn [] "naive-bayes")
                server/languages-to-use-in-training (fn [] ["deu"])
                files/model-file (fn [_ _] (java.io.File. "/definitely/not/a/plauna/model.bin"))]
    (let [result (server/switch-categorization-model!
                  {:model "maxent"
                   :confirmation server/model-switch-confirmation})]
      (is (= :alert (:type result)))
      (is (str/includes? (:content result) "No model of that type exists yet")))))

(deftest wrap-authentication-blocks-unauthenticated
  (let [handler (server/wrap-authentication ok-handler)
        response (handler {:uri "/emails" :session {}})]
    (is (= 302 (:status response)) "Unauthenticated request is redirected")
    (is (= "/login" (get-in response [:headers "Location"])) "Redirected to the login page"))
  "Unauthenticated requests to protected paths are redirected to /login")

(deftest connections-page-is-served-as-html
  (with-redefs [db/get-connections (constantly [])]
    (let [response ((server/make-routes {})
                    {:request-method :get
                     :uri "/admin/connections"})]
      (is (= 200 (:status response)))
      (is (= "text/html; charset=UTF-8"
             (get-in response [:headers "Content-Type"])))
      (is (string? (:body response)))))
  "Browsers must render the IMAP connections page instead of downloading an untyped response")

(deftest new-connection-page-is-served-as-html
  (with-redefs [db/get-connections (constantly [])
                db/get-auth-providers (constantly [])]
    (let [response ((server/make-routes {})
                    {:request-method :get
                     :uri "/admin/new-connection"})]
      (is (= 200 (:status response)))
      (is (= "text/html; charset=UTF-8"
             (get-in response [:headers "Content-Type"])))
      (is (string? (:body response)))))
  "Safari must render the new-connection form instead of downloading an untyped response")

(deftest wrap-authentication-allows-authenticated
  (let [handler (server/wrap-authentication ok-handler)
        response (handler {:uri "/emails" :session {:authenticated true :authenticated-at (System/currentTimeMillis)}})]
    (is (= 200 (:status response)))
    (is (= "secret" (:body response))))
  "A logged-in session can reach protected paths")

(deftest wrap-authentication-promotes-allowlisted-mtls-certificate-to-session
  (with-redefs [auth/mtls-request-authorized? (constantly true)]
    (let [handler  (server/wrap-authentication ok-handler)
          response (handler {:uri "/emails"
                             :session {:oauth-csrf "keep-me"}
                             :headers {}})]
      (is (= 200 (:status response)))
      (is (= "secret" (:body response)))
      (is (= {:oauth-csrf "keep-me" :authenticated true}
             (select-keys (:session response) [:oauth-csrf :authenticated]))
          "The signed browser session is established without discarding other session state")
      (is (contains? (:session response) :auth-generation) "The promoted session is bound to the current credential generation")
      (is (number? (get-in response [:session :authenticated-at])) "The promoted session carries its login time")))
  "An allowlisted client certificate bypasses the password and creates a normal session")

(deftest wrap-authentication-does-not-trust-unapproved-mtls-request
  (with-redefs [auth/mtls-request-authorized? (constantly false)]
    (let [response ((server/wrap-authentication ok-handler)
                    {:uri "/emails" :session {} :headers {}})]
      (is (= 302 (:status response)))
      (is (= "/login" (get-in response [:headers "Location"])))))
  "Failed or incomplete proxy assertions still require the Plauna password")

(deftest mtls-admin-post-saves-and-activates-the-submitted-settings
  (let [submitted (atom nil)]
    (try
      (with-redefs [auth/verify-web-password? (fn [password] (= "admin-password" password))
                    auth/save-mtls-settings-from-request!
                    (fn [request] (reset! submitted request) {:enabled true})]
        (let [response ((server/make-routes {})
                        {:request-method :post
                         :uri "/admin/mtls"
                         :params {:trusted-cert-sha256 "fingerprint"
                                  :proxy-secret "secret"
                                  :current-password "admin-password"
                                  :redirect-url "/admin/mtls"}
                         :session {:authenticated true}})]
          (is (= "fingerprint" (get-in @submitted [:params :trusted-cert-sha256])))
          (is (= "secret" (get-in @submitted [:params :proxy-secret])))
          (is (= "admin-password" (get-in @submitted [:params :current-password])))
          (is (= 303 (:status response)))
          (is (= "/admin/mtls" (get-in response [:headers "Location"])))))
      (finally
        (server/empty-global-messages))))
  "Saving through the admin endpoint uses PRG and activates the settings immediately")

(deftest password-login-requires-the-configured-login-name
  (auth/reset-login-throttle!)
  (with-redefs [auth/verify-web-credentials? #(and (= "alice" %1) (= "admin-password" %2))
                auth/web-login-name (constantly "alice")
                plauna.settings/session-key (constantly "0123456789abcdef")]
    (let [valid-response ((server/make-routes {})
                          {:request-method :post
                           :uri "/login"
                           :params {:login-name "alice" :password "admin-password"}
                           :session {}})
          invalid-response ((server/make-routes {})
                            {:request-method :post
                             :uri "/login"
                             :params {:login-name "root" :password "admin-password"}
                             :session {}})]
      (is (= 302 (:status valid-response)))
      (is (true? (get-in valid-response [:session :authenticated])))
      (is (auth/known-device? {:cookies {auth/device-cookie-name {:value (get-in valid-response [:cookies auth/device-cookie-name :value])}}})
          "A successful login marks the browser as known to the login brake")
      (is (= {:path "/" :http-only true :same-site :lax :max-age auth/device-cookie-max-age-seconds}
             (dissoc (get-in valid-response [:cookies auth/device-cookie-name]) :value)))
      (is (nil? (:cookies invalid-response)))
      (is (= 200 (:status invalid-response)))
      (is (str/includes? (:body invalid-response) "Invalid login name or password."))))
  "A correct password cannot authenticate under a different login name")

(deftest login-name-change-requires-the-current-password
  (let [saved (atom nil)
        bumped (atom 0)]
    (with-redefs [auth/verify-web-password? #(= "admin-password" %)
                  auth/set-login-name! #(reset! saved %)
                  preferences/bump-session-generation! (fn [] (swap! bumped inc))
                  preferences/session-generation (fn [] @bumped)]
      (let [response ((server/make-routes {})
                      {:request-method :post
                       :uri "/admin/login-name"
                       :params {:login-name "alice"
                                :current-password "admin-password"
                                :redirect-url "/admin"}
                       :session {:authenticated true}})]
        (is (= "alice" @saved))
        (is (= 303 (:status response)))
        (is (= 1 @bumped) "Changing the login name ends every other session")
        (is (= 1 (get-in response [:session :auth-generation])) "The administrator's own session is renewed for the new generation")))
    (reset! saved nil)
    (with-redefs [auth/verify-web-password? (constantly false)
                  auth/set-login-name! #(reset! saved %)]
      ((server/make-routes {})
       {:request-method :post
        :uri "/admin/login-name"
        :params {:login-name "attacker" :current-password "wrong" :redirect-url "/admin"}
        :session {:authenticated true}})
      (is (nil? @saved)))
    (server/empty-global-messages))
  "An authenticated session alone cannot rename the web login")

(deftest emails-parameters-tolerate-blank-numbers
  ;; The page-size field is a free-form number input; clearing it submits size= (empty string).
  ;; That must fall back to the default instead of throwing NumberFormatException and 400-ing
  ;; the whole request.
  (let [parse-fn (server/template->request-parameters server/emails-template)]
    (is (= 20 (:size (parse-fn {:size ""}))) "A blank size falls back to the default")
    (is (= 20 (:size (parse-fn {:size "abc"}))) "A non-numeric size falls back to the default")
    (is (= 50 (:size (parse-fn {:size "50"}))) "A valid size is parsed")
    (is (= 1 (:page (parse-fn {:page ""}))) "A blank page falls back to the default")
    (is (= "true" (:subject-values-none (parse-fn {:subject-values-none "true"})))
        "An explicitly empty checklist survives request parsing"))
  "Blank or non-numeric size/page parameters fall back to their defaults")

(deftest wrap-authentication-allows-public-paths
  (let [handler (server/wrap-authentication ok-handler)]
    (doseq [uri ["/login" "/css/tailwind.css" "/favicon-32x32.png"
                 "/plauna-banner.png" "/site.webmanifest"]]
      (is (= 200 (:status (handler {:uri uri :session {}})))
          (str uri " is reachable without authentication"))))
  "Login and static assets are reachable without authentication")

(deftest static-assets-are-revalidated-after-a-deployment
  (let [handler (server/wrap-static-asset-revalidation
                 (fn [_] {:status 200 :headers {"Content-Type" "text/css"} :body "asset"}))]
    (is (= "no-cache" (get-in (handler {:uri "/css/tailwind.css"}) [:headers "Cache-Control"])))
    (is (= "no-cache" (get-in (handler {:uri "/js/vendor/vega.min.js"}) [:headers "Cache-Control"])))
    (is (nil? (get-in (handler {:uri "/statistics"}) [:headers "Cache-Control"]))))
  "Stable asset URLs must not leave browsers on an old UI after a container update")

(deftest recategorize-email-reports-a-missing-imap-message-without-saving
  (let [updates (atom [])]
    (with-redefs [db/email-exists? (constantly true)
                  server/enriched-email-by-message-id (fn [_] {:header {:message-id "missing-1"}})
                  db/get-categories (fn [] [{:id 7 :name "Correct"}])
                  db/category-by-id (fn [id] (when (= 7 id) {:id 7 :name "Correct"}))
                  app/move-email-to-category (fn [_ _ _] {:result :not-found})
                  db/update-metadata-category (fn [& args] (swap! updates conj args))]
      (let [response (server/recategorize-email-response {} {:message-id "missing-1" :category "7"})]
        (is (= 404 (:status response)))
        (is (= "email-not-found" (:body response)))
        (is (empty? @updates) "The category is not changed before the user confirms")))))

(deftest recategorize-email-force-updates-only-plauna-metadata
  (let [updates (atom [])]
    (with-redefs [db/email-exists? (constantly true)
                  db/category-by-id (fn [id] (when (= 7 id) {:id 7 :name "Correct"}))
                  app/move-email-to-category (fn [& _] (throw (ex-info "IMAP must not be called" {})))
                  db/update-metadata-category (fn [& args] (swap! updates conj args))]
      (let [response (server/recategorize-email-response {} {:message-id "missing-1" :category "7" :force "true"})]
        (is (= 204 (:status response)))
        (is (= [["missing-1" 7 1.0]] @updates))))))

(deftest recategorize-email-keeps-general-move-errors-non-overridable
  (let [updates (atom [])]
    (with-redefs [db/email-exists? (constantly true)
                  server/enriched-email-by-message-id (fn [_] {:header {:message-id "error-1"}})
                  db/get-categories (fn [] [{:id 7 :name "Correct"}])
                  db/category-by-id (fn [id] (when (= 7 id) {:id 7 :name "Correct"}))
                  app/move-email-to-category (fn [_ _ _] {:result :error})
                  db/update-metadata-category (fn [& args] (swap! updates conj args))]
      (let [response (server/recategorize-email-response {} {:message-id "error-1" :category "7"})]
        (is (= 200 (:status response)))
        (is (= "saved-not-moved" (:body response)))
        (is (empty? @updates))))))

(deftest reconnect-control-restarts-the-connection
  (let [calls (atom [])
        existing-connection {:id "conn-1"}]
    (with-redefs [client/connection-data-from-id (fn [id]
                                                   (swap! calls conj [:lookup id])
                                                   existing-connection)
                  client/disconnect (fn [connection-data]
                                      (swap! calls conj [:disconnect connection-data]))
                  app/connect-to-client (fn [_ id]
                                          (swap! calls conj [:connect id])
                                          {:result :ok})]
      (let [response (#'server/reconnect-control-response {} {:uri "/admin/connections"
                                                               :params {}
                                                               :session {}}
                      "conn-1")]
        (is (= [[:lookup "conn-1"]
                [:disconnect existing-connection]
                [:connect "conn-1"]]
               @calls))
        (is (= 303 (:status response)))
        (is (= "/admin/connections" (get-in response [:headers "Location"])))))))

(deftest blank-secrets-keep-the-values-already-stored
  (let [connection (#'server/connection-update-from-params
                    {:id "connection-1"
                     :host "imap.example.com"
                     :user "me@example.com"
                     :secret ""
                     :folder "INBOX"
                     :security "ssl"
                     :auth-type "basic"}
                    {:secret "stored-imap-secret"})
        provider (#'server/auth-provider-update-from-params
                  {:id "12" :name "Example" :client_secret ""}
                  {:client-secret "stored-oauth-secret"})]
    (is (= "stored-imap-secret" (:secret connection)))
    (is (= "stored-oauth-secret" (:client_secret provider)))
    (is (= "new-secret"
           (:secret (#'server/connection-update-from-params
                     {:id "connection-1" :secret "new-secret" :security "ssl" :auth-type "basic"}
                     {:secret "stored-imap-secret"}))))
    (is (= "new-client-secret"
           (:client_secret (#'server/auth-provider-update-from-params
                            {:id "12" :client_secret "new-client-secret"}
                            {:client-secret "stored-oauth-secret"}))))))

(deftest connection-template-context-excludes-the-stored-imap-secret
  (with-redefs [db/get-connection (fn [_] {:id "connection-1"
                                           :host "imap.example.com"
                                           :secret "must-not-enter-template-context"})
                client/monitor->map (fn [_] {:connected false})]
    (let [connection (server/connection-information "connection-1")]
      (is (= "imap.example.com" (:host connection)))
      (is (not (contains? connection :secret))))))

(deftest the-rescan-label-and-the-rescan-action-use-the-same-watched-folder
  (let [live (client/->ConnectionData {:id "connection-1" :folder "INBOX"} nil nil nil nil nil)]
    (with-redefs [db/get-connection (fn [_] {:id "connection-1" :host "h" :folder "Archive"})
                  client/monitor->map (fn [_] {:connected true})]
      (swap! client/connections assoc "connection-1" live)
      (try
        (is (= "INBOX" (:monitored-folder (server/connection-information "connection-1")))
            "A saved but not yet applied edit of the watched folder does not change what the live monitor watches")
        (finally (swap! client/connections dissoc "connection-1")))
      (is (= "Archive" (:monitored-folder (server/connection-information "connection-1")))
          "Without a live connection the stored folder is the answer")))
  (with-redefs [db/get-connection (fn [_] {:id "connection-2" :host "h" :folder ""})
                client/monitor->map (fn [_] {:connected false})]
    (is (= "INBOX" (:monitored-folder (server/connection-information "connection-2")))
        "A blank watched folder means INBOX")))

(deftest folder-parse-summary-message-does-not-claim-the-whole-folder-for-a-since-days-batch
  (let [period (server/folder-parse-summary-message {:folder "INBOX" :processed 2 :skipped 3 :errors 0 :remaining 0 :batch-size 50 :since-days 1})
        whole (server/folder-parse-summary-message {:folder "INBOX" :processed 2 :skipped 3 :errors 0 :remaining 0 :batch-size 50})]
    (is (str/includes? (:content period) "All e-mails of that period have been examined"))
    (is (not (str/includes? (:content period) "The folder has been examined completely")))
    (is (str/includes? (:content whole) "The folder has been examined completely") "Without a period the message is unchanged")))

(deftest oauth-start-stores-only-the-provider-id-in-the-browser-session
  (let [provider {:id 12
                  :name "Example"
                  :auth-url "https://login.example.com/authorize"
                  :client-id "client-id"
                  :client-secret "must-stay-on-server"
                  :redirect-url "https://plauna.example.com/oauth2/callback"
                  :scope "mail"}]
    (with-redefs [app/connect-to-client (fn [_ _] {:result :redirect :provider provider})]
      (let [response (#'server/connect-control-response
                      {}
                      {:session {:authenticated true
                                 :provider {:client-secret "old-secret-from-an-existing-session"}}}
                      "connection-1")
            session (:session response)]
        (is (= 302 (:status response)))
        (is (= 12 (:provider-id session)))
        (is (not (contains? session :provider)))
        (is (not (str/includes? (pr-str session) "must-stay-on-server")))))))

(deftest oauth-callback-loads-provider-server-side-and-clears-one-time-session-data
  (let [provider {:id 12 :client-secret "server-side-secret"}
        exchanged (atom nil)]
    (with-redefs [db/get-auth-provider (fn [id]
                                        (is (= 12 id))
                                        provider)
                  oauth/exchange-code-for-access-token
                  (fn [loaded-provider code]
                    (reset! exchanged [loaded-provider code])
                    {:access_token "token"})
                  db/save-oauth-token (fn [_])
                  app/connect-to-client (fn [_ _] {:result :ok})]
      (let [response ((server/make-routes {})
                      {:request-method :get
                       :uri "/oauth2/callback"
                       :params {:state "csrf" :code "authorization-code"}
                       :session {:authenticated true
                                 :oauth-csrf "csrf"
                                 :connection-id "connection-1"
                                 :provider-id 12}})]
        (is (= [provider "authorization-code"] @exchanged))
        (is (= 302 (:status response)))
        (is (= {:authenticated true} (:session response)))))))

(deftest refetch-email-saves-participants
  (let [participants [{:message-id "msg-1" :contact-key "sender-key" :name "Sender" :address "sender@example.com" :type :sender}
                      {:message-id "msg-1" :contact-key "to-key" :name "Receiver" :address "to@example.com" :type :receiver}
                      {:message-id "msg-1" :contact-key "cc-key" :name "Copy" :address "cc@example.com" :type :cc}
                      {:message-id "msg-1" :contact-key "bcc-key" :name "Blind" :address "bcc@example.com" :type :bcc}]
        calls (atom [])]
    (with-redefs [client/refetch-message-by-id (fn [_] {:body [] :participants participants})
                  db/fetch-bodies-for (fn [_] [])
                  db/delete-training-tokens! (fn [_] nil)
                  db/save-contacts (fn [contacts] (swap! calls conj [:contacts contacts]))
                  db/save-communications (fn [contacts] (swap! calls conj [:communications contacts]))
                  db/fetch-metadata (fn [_] {:language "en"})]
      (is (= {:type :success :content "Re-fetched the email from the server and filled in its contents."}
           (select-keys (server/refetch-email-and-fill! "msg-1") [:type :content])))
      (is (= [[:contacts participants]
              [:communications participants]]
             @calls)))))

(deftest parse-batch-size-accepts-only-positive-integers
  (is (= 100 (server/parse-batch-size "100")))
  (is (= 5 (server/parse-batch-size " 5 ")))
  (is (nil? (server/parse-batch-size "")) "Blank means the whole folder")
  (is (nil? (server/parse-batch-size nil)))
  (is (nil? (server/parse-batch-size "abc")))
  (is (nil? (server/parse-batch-size "0")))
  (is (nil? (server/parse-batch-size "-3"))))

(deftest folder-parse-summary-message-explains-the-next-step
  (let [full-batch (server/folder-parse-summary-message {:folder "Old" :processed 100 :skipped 250 :errors 0 :remaining 1234 :batch-size 100})
        finished (server/folder-parse-summary-message {:folder "Old" :processed 12 :skipped 88 :errors 0 :remaining 0 :batch-size 100})
        with-errors (server/folder-parse-summary-message {:folder "Old" :processed 1 :skipped 0 :errors 2 :remaining 0 :batch-size nil})]
    (is (= :success (:type full-batch)))
    (is (str/includes? (:content full-batch) "100 new e-mail(s)"))
    (is (str/includes? (:content full-batch) "250 already stored"))
    (is (str/includes? (:content full-batch) "1234 older e-mail(s) were not examined"))
    (is (str/includes? (:content full-batch) "run the parse again"))
    (is (str/includes? (:content finished) "examined completely"))
    (is (= :info (:type with-errors)))
    (is (str/includes? (:content with-errors) "2 could not be read"))
    (is (not (str/includes? (:content with-errors) "examined completely")) "No batch size: the batch note is left out")))

(deftest parse-since-days-accepts-only-positive-integers-and-caps-absurd-ones
  (is (= 7 (server/parse-since-days "7")))
  (is (= 30 (server/parse-since-days " 30 ")))
  (is (nil? (server/parse-since-days "")) "Blank means no time limit")
  (is (nil? (server/parse-since-days nil)))
  (is (nil? (server/parse-since-days "abc")))
  (is (nil? (server/parse-since-days "0")))
  (is (nil? (server/parse-since-days "-3")))
  (is (= server/max-since-days (server/parse-since-days "999999")) "A look-back beyond any mailbox is capped, not rejected")
  (is (nil? (server/parse-since-days "99999999999")) "A number that does not even fit an integer is no limit"))

(deftest folder-parse-summary-message-names-the-period-of-a-since-days-run
  (let [week (server/folder-parse-summary-message {:folder "INBOX" :processed 3 :skipped 9 :errors 0 :remaining 0 :batch-size nil :since-days 7})
        day (server/folder-parse-summary-message {:folder "INBOX" :processed 0 :skipped 2 :errors 0 :remaining 0 :batch-size nil :since-days 1})
        plain (server/folder-parse-summary-message {:folder "INBOX" :processed 3 :skipped 9 :errors 0 :remaining 0 :batch-size nil})]
    (is (str/starts-with? (:content week) "Finished parsing INBOX (e-mails received in the last 7 days): 3 new e-mail(s) saved and categorized, 9 already stored"))
    (is (str/includes? (:content day) "(e-mails received in the last day)"))
    (is (str/starts-with? (:content plain) "Finished parsing INBOX: 3 new") "Without a period the message reads as before")))

(deftest folder-parse-summary-message-links-to-the-batch-review
  (let [with-emails (server/folder-parse-summary-message {:folder "Old" :processed 3 :skipped 0 :errors 0 :remaining 0 :batch-size 100 :batch-id "run-1"})
        nothing-new (server/folder-parse-summary-message {:folder "Old" :processed 0 :skipped 50 :errors 0 :remaining 0 :batch-size 100 :batch-id "run-2"})]
    (is (= "/emails?batch=run-1" (:link with-emails)))
    (is (= "Review this batch" (:link-text with-emails)))
    (is (nil? (:link nothing-new)) "A run that saved nothing has nothing to review")))

(deftest emails-template-accepts-the-batch-parameter
  (let [parse-fn (server/template->request-parameters server/emails-template)]
    (is (= "run-1" (:batch (parse-fn {:batch "run-1"}))))
    (is (nil? (:batch (parse-fn {}))))))

(deftest training-percent-moves-through-collection-and-per-language-training
  (is (= 0 (server/training-percent {:status :running :phase :starting})))
  (is (= 0 (server/training-percent {:status :running :phase :collecting :emails-written 0 :emails-total 200})))
  (is (= 13 (server/training-percent {:status :running :phase :collecting :emails-written 100 :emails-total 200})))
  (is (= 25 (server/training-percent {:status :running :phase :training :languages 2 :language-progress {}})))
  (is (= 44 (server/training-percent {:status :running :phase :training :languages 2
                                      :language-progress {"deu" {:iteration 500 :iterations 1000} "eng" {:iteration 0 :iterations 1000}}})))
  (is (= 63 (server/training-percent {:status :running :phase :training :languages 2
                                      :language-progress {"deu" {:done? true} "eng" {:iteration 0 :iterations 1000}}}))
      "A finished language counts fully even without iteration callbacks")
  (is (= 100 (server/training-percent {:status :finished :phase :finished})))
  (is (= 25 (server/training-percent {:status :running :phase :training :languages 0 :language-progress nil}))
      "Missing counts never divide by zero"))

(deftest only-one-training-job-runs-at-a-time
  (let [release (promise)
        finished (promise)]
    (reset! server/training-progress {:status :idle})
    (is (true? (server/start-training-job! "Manual training" (fn [] @release (deliver finished true) nil))))
    (is (true? (server/training-running?)))
    (is (false? (server/start-training-job! "Manual training" (fn [] nil))) "A second start is refused while the first runs")
    (is (= server/training-busy-message (server/run-training-job! "Automatic training" (fn [] nil)))
        "The scheduler also waits instead of running concurrently")
    (deliver release true)
    (is (true? (deref finished 2000 false)))
    (let [deadline (+ (System/currentTimeMillis) 2000)]
      (while (and (server/training-running?) (< (System/currentTimeMillis) deadline)) (Thread/sleep 10)))
    (let [status (server/training-status)]
      (is (= :finished (:status status)))
      (is (= 100 (:percent status)))
      (is (= server/training-success-message (:result status)) "A nil job result is reported as success"))
    (is (true? (server/start-training-job! "Manual training" (fn [] {:type :alert :content "nothing to train"}))) "A finished slot can be claimed again")
    (let [deadline (+ (System/currentTimeMillis) 2000)]
      (while (and (server/training-running?) (< (System/currentTimeMillis) deadline)) (Thread/sleep 10)))
    (is (= {:type :alert :content "nothing to train"} (:result (server/training-status))))))

(deftest failing-training-job-is-reported-not-thrown
  (reset! server/training-progress {:status :idle})
  (let [result (server/run-training-job! "Manual training" (fn [] (throw (ex-info "boom" {}))))]
    (is (= :alert (:type result)))
    (is (= :finished (:status @server/training-progress)))))

(deftest batch-move-summary-message-explains-the-outcome
  (let [clean (server/batch-move-summary-message {:folder "Old" :moved 90 :total 90 :not-found 0 :failed 0 :uncategorized 10})
        partial (server/batch-move-summary-message {:folder "Old" :moved 80 :total 90 :not-found 7 :failed 3 :uncategorized 0})]
    (is (= :success (:type clean)))
    (is (str/includes? (:content clean) "Moved 90 of 90"))
    (is (str/includes? (:content clean) "10 e-mail(s) without a category were left in place"))
    (is (= :info (:type partial)))
    (is (str/includes? (:content partial) "7 were not found"))
    (is (str/includes? (:content partial) "3 could not be moved"))))

(deftest retry-summary-message-links-to-recovered-emails
  (let [recovered (server/retry-summary-message {:folder "INBOX" :processed 4 :skipped 0 :gone 1 :errors 0 :batch-id "r-1"})
        nothing (server/retry-summary-message {:folder "INBOX" :processed 0 :skipped 0 :gone 0 :errors 2 :batch-id "r-2"})]
    (is (= :success (:type recovered)))
    (is (= "/emails?batch=r-1" (:link recovered)))
    (is (str/includes? (:content recovered) "4 saved and categorized"))
    (is (= :info (:type nothing)))
    (is (nil? (:link nothing)))
    (is (str/includes? (:content nothing) "2 failed again"))))

(deftest training-outcome-message-names-skipped-and-failed-languages
  (with-redefs [analysis/label->category (fn [label & _] (when (= "7" label) {:id 7 :name "Rechnungen"}))]
    (is (nil? (server/training-outcome-message [{:language "deu"}] [] [])) "Everything trained: the default success message applies")
    (let [partial (server/training-outcome-message [{:language "deu"}]
                                                   [{:language "eng" :samples 12 :labels #{"7"}}]
                                                   [{:language "fra" :error (ex-info "boom" {})}])]
      (is (= :info (:type partial)))
      (is (str/includes? (:content partial) "Trained the deu model(s)"))
      (is (str/includes? (:content partial) "eng: all 12 categorized e-mail(s) belong to one category (Rechnungen)"))
      (is (str/includes? (:content partial) "fra: training failed (boom)")))
    (let [nothing (server/training-outcome-message [] [{:language "eng" :samples 3 :labels #{"9"}}] [])]
      (is (= :alert (:type nothing)))
      (is (str/includes? (:content nothing) "No model was trained"))
      (is (str/includes? (:content nothing) "(9)") "An unknown label falls back to the raw label"))))

(deftest partial-training-counts-as-a-successful-scheduled-run
  (let [recorded (atom 0)]
    (with-redefs [preferences/record-successful-training! (fn [_] (swap! recorded inc))
                  server/write-emails-to-training-files-and-train (fn [] {:type :info :content "partial"})]
      (is (= {:type :info :content "partial"} (server/manual-training-job)))
      (is (= 1 @recorded)))
    (with-redefs [preferences/record-successful-training! (fn [_] (swap! recorded inc))
                  server/write-emails-to-training-files-and-train (fn [] {:type :alert :content "nothing"})]
      (server/manual-training-job)
      (is (= 1 @recorded) "A run that trained nothing is not recorded as successful"))))

(deftest model-switch-proceeds-after-a-partial-training
  (let [switched (atom nil)]
    (with-redefs [server/train-categorization-model! (fn [_] {:type :info :content "Trained the deu model(s). Not trained - fra: one category."})
                  preferences/update-preference (fn [key value] (reset! switched [key value]))
                  preferences/record-successful-training! (fn [_])
                  files/model-file (fn [language _] (java.io.File. (str "/nonexistent/" language ".bin")))
                  server/languages-to-use-in-training (fn [] ["deu" "fra"])]
      (let [result (server/switch-categorization-model! {:model "maxent" :use-current-categories "true" :confirmation "Start training"})]
        (is (= [:categorization-algorithm "maxent"] @switched) "Languages that cannot be trained do not block the switch")
        (is (= :info (:type result)))
        (is (str/includes? (:content result) "Switched to maxent."))
        (is (str/includes? (:content result) "Not trained - fra: one category."))
        (is (str/includes? (:content result) "E-mails in deu, fra are not categorized by this model"))))))

(deftest model-switch-is-refused-only-when-nothing-could-be-trained
  (with-redefs [server/train-categorization-model! (fn [_] {:type :alert :content "No model was trained."})
                preferences/update-preference (fn [_ _] (throw (ex-info "must not switch" {})))]
    (let [result (server/switch-categorization-model! {:model "maxent" :use-current-categories "true" :confirmation "Start training"})]
      (is (= :alert (:type result)))
      (is (str/includes? (:content result) "No model was trained")))))

(deftest training-steps-follow-the-run-through-its-phases
  (let [state-ids (fn [steps] (mapv (juxt :id :state) steps))]
    (is (= [["prepare" "running"] ["collect" "pending"] ["train" "pending"] ["write" "pending"] ["finish" "pending"]]
           (state-ids (server/training-steps {:status :running :phase :starting}))))
    (let [collecting (server/training-steps {:status :running :phase :collecting :emails-written 120 :emails-total 400 :tokens-computed 30
                                             :training-languages ["deu" "eng"]})]
      (is (= [["prepare" "done"] ["collect" "running"] ["train" "pending"] ["write" "pending"] ["finish" "pending"]] (state-ids collecting)))
      (is (= "120 of 400 e-mails, 30 analysed for the first time and cached" (:detail (second collecting))))
      (is (= [["deu" "pending"] ["eng" "pending"]] (mapv (juxt :label :state) (:children (nth collecting 2))))
          "The languages are listed as pending before training starts"))
    (let [training (server/training-steps {:status :running :phase :training :languages 1
                                           :training-languages ["deu" "eng" "fra"]
                                           :language-progress {"deu" {:iteration 250 :iterations 1000}}
                                           :skipped-languages [{:language "fra" :reason "fra: all 3 categorized e-mail(s) belong to one category (X); a model needs at least two categories"}]})
          children (:children (nth training 2))]
      (is (= [["prepare" "done"] ["collect" "done"] ["train" "running"] ["write" "pending"] ["finish" "pending"]] (state-ids training)))
      (is (= [["deu" "running" "iteration 250 of at most 1000"] ["eng" "pending" nil]
              ["fra" "skipped" "fra: all 3 categorized e-mail(s) belong to one category (X); a model needs at least two categories"]]
             (mapv (juxt :label :state :detail) children))))
    (let [writing (server/training-steps {:status :running :phase :writing :models-written 1 :models-total 2
                                          :training-languages ["deu" "eng"]
                                          :language-progress {"deu" {:done? true} "eng" {:done? true :failed? true}}})]
      (is (= [["prepare" "done"] ["collect" "done"] ["train" "done"] ["write" "running"] ["finish" "pending"]] (state-ids writing)))
      (is (= "1 of 2 model file(s)" (:detail (nth writing 3))))
      (is (= [["deu" "done"] ["eng" "failed"]] (mapv (juxt :label :state) (:children (nth writing 2))))))
    (let [finished (server/training-steps {:status :finished :phase :writing :models-written 2 :models-total 2
                                           :training-languages ["deu"] :language-progress {"deu" {:done? true}}
                                           :result {:type :success :content "Training finished."}})]
      (is (= [["prepare" "done"] ["collect" "done"] ["train" "done"] ["write" "done"] ["finish" "done"]] (state-ids finished)))
      (is (= "Training finished." (:detail (last finished)))))
    (let [failed-early (server/training-steps {:status :finished :phase :collecting :emails-written 0 :emails-total 0
                                               :result {:type :alert :content "There are no categorized e-mails in the selected training languages."}})]
      (is (= [["prepare" "done"] ["collect" "failed"] ["train" "pending"] ["write" "pending"] ["finish" "failed"]] (state-ids failed-early))
          "A run that stopped while collecting marks that step as failed and leaves the rest untouched"))
    (is (= 99 (server/training-percent {:status :running :phase :writing})))
    (is (contains? (server/training-status) :steps))))

(deftest a-busy-slot-does-not-count-as-a-completed-automatic-run
  (reset! server/training-progress {:status :running :label "Manual training" :phase :training})
  (try
    (is (false? (#'server/run-automatic-training!)) "A refused daily run reports failure so it is caught up later")
    (finally (reset! server/training-progress {:status :idle}))))

(deftest finished-training-jobs-surface-their-result-as-a-message
  (reset! server/training-progress {:status :idle})
  (reset! server/global-messages [])
  (server/run-training-job! "Manual training" (fn [] {:type :alert :content "nothing to train"}))
  (is (= [{:type :alert :content "nothing to train"}] @server/global-messages))
  (reset! server/global-messages []))

(deftest model-switch-validation-rejects-before-claiming-the-slot
  (with-redefs [preferences/categorization-model (fn [] "naive-bayes")]
    (is (= :alert (:type (server/model-switch-validation {:model "nonsense" :confirmation "Start training"}))))
    (is (= :info (:type (server/model-switch-validation {:model "naive-bayes" :confirmation "Start training"}))))
    (is (= :alert (:type (server/model-switch-validation {:model "maxent" :confirmation "start training"}))))
    (is (nil? (server/model-switch-validation {:model "maxent" :confirmation "Start training"})))))

(deftest folder-parse-summary-message-explains-an-aborted-run
  (let [aborted (server/folder-parse-summary-message {:folder "INBOX" :processed 3 :skipped 10 :errors 50 :remaining 800 :batch-size 100 :batch-id "b"
                                                       :aborted "50 consecutive messages could not be read; the connection to the folder is probably lost"})]
    (is (= :info (:type aborted)))
    (is (str/includes? (:content aborted) "The run was 50 consecutive messages could not be read"))
    (is (str/includes? (:content aborted) "800 e-mail(s) were not examined"))))

(deftest folder-parse-summary-message-explains-the-skips
  (let [message (server/folder-parse-summary-message {:folder "Old" :processed 100 :skipped 71 :skipped-elsewhere 12 :errors 0 :remaining 4344 :batch-size 100 :batch-id "b"})]
    (is (str/includes? (:content message) "71 already stored e-mail(s) skipped (59 saved by earlier runs of this folder and still waiting to be moved, 12 duplicate(s) of e-mails stored from other folders)"))))

(deftest move-summary-message-names-what-was-moved
  (let [message (server/move-summary-message "the folder Old" {:moved 90 :total 95 :not-found 5 :failed 0 :uncategorized 3})]
    (is (= :info (:type message)))
    (is (str/includes? (:content message) "Moved 90 of 95 categorized e-mail(s) of the folder Old"))
    (is (str/includes? (:content message) "5 were not found"))))

(deftest safe-redirect-path-rejects-backslash-protocol-relative-targets
  (is (= "/emails" (server/safe-redirect-path "/emails" "/")))
  (is (= "/" (server/safe-redirect-path "/" "/x")))
  (is (= "/x" (server/safe-redirect-path "//evil.example" "/x")))
  (is (= "/x" (server/safe-redirect-path "/\\evil.example" "/x")) "Browsers read /\\host as //host")
  (is (= "/x" (server/safe-redirect-path "https://evil.example" "/x")))
  (is (= "/x" (server/safe-redirect-path nil "/x"))))

(deftest cross-site-state-changing-requests-are-recognised
  (is (true? (server/cross-site-request? {:request-method :post :headers {"origin" "https://evil.example" "host" "plauna.example"}})))
  (is (false? (server/cross-site-request? {:request-method :post :headers {"origin" "https://plauna.example" "host" "plauna.example"}})))
  (is (false? (server/cross-site-request? {:request-method :post :headers {"origin" "https://plauna.example" "host" "plauna:8080" "x-forwarded-host" "plauna.example"}}))
      "Behind a reverse proxy the forwarded host counts")
  (is (false? (server/cross-site-request? {:request-method :get :headers {"origin" "https://evil.example" "host" "plauna.example"}})) "Reads are not judged")
  (is (false? (server/cross-site-request? {:request-method :post :headers {"host" "plauna.example"}})) "Non-browser clients send no Origin"))

(deftest certificate-authenticated-cross-site-posts-are-refused
  (with-redefs [auth/mtls-request-authorized? (constantly true)]
    (let [handler (server/wrap-authentication ok-handler)]
      (is (= 403 (:status (handler {:uri "/admin/categories" :request-method :post :session {}
                                    :headers {"origin" "https://evil.example" "host" "plauna.example"}}))))
      (is (= 200 (:status (handler {:uri "/admin/categories" :request-method :post :session {}
                                    :headers {"origin" "https://plauna.example" "host" "plauna.example"}}))))))
  "The browser presents the client certificate for cross-site requests too, so SameSite cannot protect this login path")

(deftest sessions-end-when-the-credential-generation-changes
  (with-redefs [preferences/session-generation (fn [] 3)]
    (let [handler (server/wrap-authentication ok-handler)
          now (System/currentTimeMillis)]
      (is (= 200 (:status (handler {:uri "/emails" :session {:authenticated true :auth-generation 3 :authenticated-at now}}))))
      (is (= 302 (:status (handler {:uri "/emails" :session {:authenticated true :auth-generation 2 :authenticated-at now}})))
          "A session from before a password change is no longer accepted")
      (is (= 302 (:status (handler {:uri "/emails" :session {:authenticated true :auth-generation 3 :authenticated-at (- now server/session-max-age-millis 1000)}})))
          "A login older than the maximum age is no longer accepted")
      (is (= 302 (:status (handler {:uri "/emails" :session {:authenticated true}})))
          "A session from before generations existed counts as generation 0")))
  "A leaked cookie is worthless after the password changes or a month has passed")

(deftest a-logout-ends-the-session-for-every-copy-of-its-cookie
  (let [settings (atom {})
        fetch-before @preferences/fetch-fn]
    (with-redefs [preferences/session-generation (fn [] 0)
                  plauna.settings/swap-settings! (fn [f] (swap! settings f))]
      (reset! preferences/fetch-fn (fn [k] (get @settings (keyword (name k)))))
      (try
        (clojure.core.cache.wrapped/evict preferences/cache :revoked-sessions)
        (let [handler (server/wrap-authentication ok-handler)
              session (server/authenticate-session {})
              routes (server/make-routes {})]
          (is (string? (:session-id session)))
          (is (= 200 (:status (handler {:uri "/emails" :session session}))))
          (is (= 302 (:status (handler {:uri "/emails" :session (dissoc session :authenticated-at)})))
              "A session without its login time would never end")
          (is (= 302 (:status (routes {:request-method :get :uri "/logout" :session session})))
              "A GET changes nothing")
          (is (= 200 (:status (handler {:uri "/emails" :session session}))))
          (let [response (routes {:request-method :post :uri "/logout" :session session})]
            (is (= 303 (:status response)))
            (is (contains? response :session))
            (is (nil? (:session response))))
          (is (= 302 (:status (handler {:uri "/emails" :session session})))
              "A copy of the cookie taken before the logout is refused")
          (is (= 200 (:status (handler {:uri "/emails" :session (server/authenticate-session {})})))
              "A new login works")
          (is (= #{(:session-id session)} (set (keys (:revoked-sessions @settings))))))
        (finally
          (reset! preferences/fetch-fn fetch-before)
          (clojure.core.cache.wrapped/evict preferences/cache :revoked-sessions))))))

(deftest pending-toasts-are-taken-atomically
  (server/empty-global-messages)
  (server/add-to-messages {:type :info :content "one"})
  (server/add-to-messages {:type :info :content "two"})
  (let [taken (server/take-messages!)]
    (is (= ["one" "two"] (mapv :content taken)))
    (is (empty? (server/take-messages!)) "Taking empties the queue in the same step")))

(deftest unknown-urls-and-malformed-email-ids-get-proper-status-codes
  (with-redefs [client/disconnected-connections (fn [] [])]
    (let [routes (server/make-routes {})]
      (is (= 404 (:status (routes {:request-method :get :uri "/no/such/page" :session {:authenticated true}}))))
      (is (= 400 (:status (routes {:request-method :get :uri "/emails/not*base64!" :session {:authenticated true}}))))
      (is (= 400 (:status (routes {:request-method :delete :uri "/emails/not*base64!" :session {:authenticated true}}))))))
  "An unknown page is a 404 and a garbled e-mail id a 400, never a 500")

(deftest auth-provider-update-answers-204-and-writes-only-known-columns
  (let [updated (atom nil)]
    (with-redefs [db/get-auth-provider (fn [_] {:id 7 :client-secret "keep-me" :token-url "t" :auth-url "a" :client-id "cid"})
                  db/update-auth-provider (fn [provider] (reset! updated provider))]
      (let [response ((server/make-routes {})
                      {:request-method :put :uri "/admin/auth-providers/7"
                       :params {:name "Google" :client_id "cid" :client_secret "" :scope "mail" :auth_url "a" :token_url "t" :redirect_url "r" :evil "DROP TABLE" :redirect-url "/x"}
                       :session {:authenticated true}})]
        (is (= 204 (:status response)))
        (is (= {:id "7" :name "Google" :client_id "cid" :client_secret "keep-me" :scope "mail" :auth_url "a" :token_url "t" :redirect_url "r"} @updated)
            "Unknown form fields never reach the SQL, and a blank secret keeps the stored one"))))
  "The provider update no longer returns the JDBC result (which rendered as a 500)")

(deftest connection-controls-answer-unknown-operations-and-inactive-connections-with-alerts
  (server/empty-global-messages)
  (with-redefs [client/connection-data-from-id (fn [_] nil)]
    (let [routes (server/make-routes {})
          control (fn [params] (routes {:request-method :post :uri "/admin/connections/c1/controls"
                                        :params (assoc params :redirect-url "/admin/connections/c1")
                                        :session {:authenticated true}}))
          unknown (control {:operation "explode"})
          disconnect (control {:operation "disconnect"})
          parse (control {:operation "parse" :folder "INBOX"})]
      (is (= 303 (:status unknown)))
      (is (= 303 (:status disconnect)) "Disconnecting an unregistered connection is a no-op, not a 500")
      (is (= 303 (:status parse)))
      (let [messages (server/take-messages!)]
        (is (some #(str/includes? (:content %) "Unknown connection operation") messages))
        (is (some #(str/includes? (:content %) "not active") messages) "Parsing on an inactive connection is refused with an alert"))))
  "Connection controls never answer ordinary mistakes with an error page")

(deftest login-attempts-during-the-brake-are-refused-with-429
  (auth/reset-login-throttle!)
  (with-redefs [auth/verify-web-credentials? (fn [_ _] false)]
    (let [routes (server/make-routes {})
          attempt (fn [] (routes {:request-method :post :uri "/login" :params {:login-name "x" :password "y"} :session {}}))]
      (is (= 200 (:status (attempt))) "The first wrong guess is answered normally")
      (let [second-response (attempt)]
        (is (= 429 (:status second-response)) "A guess arriving inside the pause is refused outright")
        (is (some? (get-in second-response [:headers "Retry-After"])))
        (is (str/includes? (:body second-response) "Too many failed login attempts")))))
  (auth/reset-login-throttle!)
  "The brake refuses fast retries instead of parking a request thread")

(deftest rescan-control-requires-the-number-of-days
  (server/empty-global-messages)
  (with-redefs [client/connection-data-from-id (fn [_] (throw (ex-info "must not even look for the connection" {})))]
    (let [routes (server/make-routes {})
          rescan (fn [params] (routes {:request-method :post :uri "/admin/connections/c1/controls"
                                       :params (merge {:operation "rescan" :redirect-url "/admin/connections/c1"} params)
                                       :session {:authenticated true}}))]
      (doseq [days [nil "" "abc" "0" "-2"]]
        (is (= 303 (:status (rescan {:since-days days})))))
      (let [messages (server/take-messages!)]
        (is (= 5 (count messages)))
        (is (every? #(and (= :alert (:type %)) (str/includes? (:content %) "how many days")) messages)
            "A blank field is refused instead of silently reading the whole folder"))))
  "The one-click re-scan never degrades into a full-folder parse.")

(deftest rescan-control-starts-a-since-days-run-on-the-watched-folder
  (server/empty-global-messages)
  (let [started (atom nil)]
    (with-redefs [client/connection-data-from-id (fn [_] {:config {:id "c1" :folder "Posteingang"}})
                  server/start-folder-parse! (fn [_ id folder options] (reset! started [id folder options]) 42)]
      (let [routes (server/make-routes {})
            response (routes {:request-method :post :uri "/admin/connections/c1/controls"
                              :params {:operation "rescan" :since-days "7" :move "on" :folder "Spam" :batch-size "5" :redirect-url "/admin/connections/c1"}
                              :session {:authenticated true}})]
        (is (= 303 (:status response)))
        (is (= ["c1" "Posteingang" {:move? true :since-days 7}] @started)
            "The folder is the one the live connection watches (a submitted folder or batch size is ignored); the period is passed on")
        (let [[message] (server/take-messages!)]
          (is (= :success (:type message)))
          (is (str/includes? (:content message) "Only e-mails received in the last 7 days"))))))
  (server/empty-global-messages)
  (let [started (atom nil)]
    (with-redefs [client/connection-data-from-id (fn [_] {:config {:id "c1"}})
                  server/start-folder-parse! (fn [_ id folder options] (reset! started [id folder options]) 3)]
      ((server/make-routes {}) {:request-method :post :uri "/admin/connections/c1/controls"
                                :params {:operation "rescan" :since-days "2" :redirect-url "/admin/connections/c1"}
                                :session {:authenticated true}})
      (is (= ["c1" "INBOX" {:move? false :since-days 2}] @started)
          "No configured folder means INBOX, and an unticked box means no move"))))

(deftest parse-control-passes-the-since-days-field-on
  (server/empty-global-messages)
  (let [started (atom nil)]
    (with-redefs [server/start-folder-parse! (fn [_ id folder options] (reset! started [id folder options]) 10)]
      ((server/make-routes {}) {:request-method :post :uri "/admin/connections/c1/controls"
                                :params {:operation "parse" :folder "Archive" :since-days "14" :batch-size "50" :redirect-url "/admin/connections/c1"}
                                :session {:authenticated true}})
      (is (= ["c1" "Archive" {:move? false :batch-size 50 :since-days 14 :assigned-category nil :recategorize-known? false}] @started))
      (server/empty-global-messages)
      ((server/make-routes {}) {:request-method :post :uri "/admin/connections/c1/controls"
                                :params {:operation "parse" :folder "Archive" :since-days "" :redirect-url "/admin/connections/c1"}
                                :session {:authenticated true}})
      (is (= ["c1" "Archive" {:move? false :batch-size nil :since-days nil :assigned-category nil :recategorize-known? false}] @started)
          "A blank period field keeps the whole-folder behaviour of before")))
  (server/empty-global-messages))

(defn- temp-dir []
  (str (java.nio.file.Files/createTempDirectory "plauna-sqlite-test" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- sqlite-with-connections [path n]
  (let [ds (next.jdbc/get-datasource {:jdbcUrl (str "jdbc:sqlite:" path)})]
    (next.jdbc/execute! ds ["CREATE TABLE connections (id TEXT)"])
    (dotimes [i n] (next.jdbc/execute! ds ["INSERT INTO connections VALUES (?)" (str i)]))
    ds))

(deftest old-sqlite-is-only-offered-while-mariadb-is-active
  (let [dir (temp-dir)]
    (with-redefs [files/file-dir (constantly dir)]
      (sqlite-with-connections (files/path-to-db-file) 1)
      (with-redefs [db/db-type (constantly :sqlite)]
        (is (nil? (server/old-sqlite-info)) "The active SQLite database is never offered for deletion"))
      (let [active-ds (sqlite-with-connections (str dir "/active.db") 3)]
        (with-redefs [db/db-type (constantly :mariadb)
                      db/ds (constantly active-ds)]
          (let [info (server/old-sqlite-info)]
            (is (= (files/path-to-db-file) (:path info)))
            (is (= {:label "IMAP connections" :sqlite 1 :mariadb 3} (first (:counts info)))
                "The page compares the outdated SQLite copy with the active database")
            (is (= "–" (:sqlite (second (:counts info)))) "A table the file does not have is shown as a dash")))))))

(deftest delete-old-sqlite-requires-mariadb-and-confirmation
  (let [dir (temp-dir)]
    (with-redefs [files/file-dir (constantly dir)]
      (sqlite-with-connections (files/path-to-db-file) 1)
      (let [db-file (java.io.File. ^String (files/path-to-db-file))]
        (with-redefs [db/db-type (constantly :sqlite)]
          (is (= "error" (:type (server/delete-old-sqlite! server/sqlite-delete-confirmation))))
          (is (.exists db-file) "The active SQLite database must never be deleted"))
        (with-redefs [db/db-type (constantly :mariadb)]
          (is (= "error" (:type (server/delete-old-sqlite! "delete"))))
          (is (.exists db-file) "Without the exact confirmation nothing is deleted")
          (is (= "success" (:type (server/delete-old-sqlite! " Delete SQLite "))))
          (is (not (.exists db-file)))
          (is (= "error" (:type (server/delete-old-sqlite! server/sqlite-delete-confirmation)))
              "A second request reports that there is nothing left to delete"))))))

(deftest category-folder-scan-interval-accepts-zero-but-not-negative-values
  (let [valid? (deref #'server/valid-preference?)]
    (is (valid? :category-folder-scan-interval "0"))
    (is (valid? :category-folder-scan-interval "300"))
    (is (not (valid? :category-folder-scan-interval "-5")))
    (is (not (valid? :category-folder-scan-interval "soon")))))

(deftest retention-trashes-expired-emails-per-account-and-protects-by-flag
  (let [calls (atom [])
        cutoffs (atom {})
        now (quot (System/currentTimeMillis) 1000)]
    (with-redefs [db/get-categories (fn [] [{:id 1 :name "parcels" :retention_days 30 :flag_color "orange"}
                                            {:id 2 :name "receipts" :retention_days 7 :flag_color nil}
                                            {:id 3 :name "newsletter" :retention_days nil}])
                  db/expired-emails (fn [category-id cutoff _]
                                      (swap! cutoffs assoc category-id cutoff)
                                      (case category-id
                                        1 [{:message-id "a" :folder "INBOX" :connection-id "c1"}
                                           {:message-id "b" :folder "INBOX" :connection-id "c2"}]
                                        2 [{:message-id "c" :folder "INBOX" :connection-id "c1"}]))
                  client/trash-expired-emails! (fn [connection-id emails]
                                                 (swap! calls conj [connection-id (mapv (juxt :message-id :protect? :category) emails)])
                                                 (if (= "c2" connection-id)
                                                   {:failed (count emails)}
                                                   {:trashed (count emails)}))]
      (is (= {:trashed 2 :failed 1} (server/run-retention!)) "A failing account does not stop the others")
      (is (= #{["c1" [["a" true "parcels"] ["c" false "receipts"]]] ["c2" [["b" true "parcels"]]]} (set @calls))
          "One call per account for all categories; a category with a flag protects unflagged e-mails")
      (is (= #{1 2} (set (keys @cutoffs))) "A category without retention is never looked at")
      (is (<= (- now (* 30 86400) 5) (get @cutoffs 1) (- (+ now 5) (* 30 86400)))))))

(deftest retention-moves-to-the-holding-folder-first
  (let [archive-calls (atom [])
        trash-calls (atom [])
        archived-only (atom {})]
    (with-redefs [db/get-categories (fn [] [{:id 1 :name "temp" :archive_days 3 :archive_folder nil :retention_days 30 :flag_color nil}
                                            {:id 2 :name "parcels" :archive_days nil :retention_days 7 :flag_color "orange"}])
                  db/archive-due-emails (fn [category-id _]
                                          (case category-id
                                            1 [{:message-id "a" :folder "Categories/Temp" :connection-id "c1"}]))
                  db/expired-emails (fn [category-id _ archived-only?]
                                      (swap! archived-only assoc category-id archived-only?)
                                      (case category-id
                                        ;; Moved to "Hold" before the category switched to the default folder.
                                        1 [{:message-id "b" :folder "Hold" :connection-id "c1" :archived-at 1 :archived-folder "Hold"}]
                                        2 [{:message-id "c" :folder "INBOX" :connection-id "c1" :archived-at nil :archived-folder nil}]))
                  client/archive-due-emails! (fn [_ emails]
                                               (swap! archive-calls into (map (juxt :message-id :archive-folder :category) emails))
                                               {:archived (count emails)})
                  client/trash-expired-emails! (fn [_ emails]
                                                 (swap! trash-calls into (map #(select-keys % [:message-id :archive-folder :archived-only? :archived-at]) emails))
                                                 {:trashed (count emails)})]
      (is (= {:archived 1 :trashed 2} (server/run-retention!)))
      (is (= [["a" "Temporary" "temp"]] @archive-calls) "Only a category with archive days moves, by default to Temporary")
      (is (= {1 true 2 false} @archived-only) "With a holding folder only the e-mails in it are trashed")
      (is (= #{{:message-id "b" :archive-folder "Hold" :archived-only? true}
               {:message-id "c" :archived-only? false}}
             (set @trash-calls))
          "An e-mail in a holding folder is only taken from the one it was moved to, whatever the category says now"))))

(deftest retention-summary-names-what-was-kept
  (is (= "2 moved to the trash, 1 kept because their flag was removed"
         (server/retention-summary-text {:trashed 2 :protected 1})))
  (is (= "0 moved to the trash, 4 kept because the account has no trash folder"
         (server/retention-summary-text {:no-trash 4})))
  (is (= "3 moved to the holding folder, 1 moved to the trash"
         (server/retention-summary-text {:archived 3 :trashed 1})))
  (is (= "0 moved to the trash, 2 kept because their holding folder could not be created"
         (server/retention-summary-text {:no-holding-folder 2}))))

(deftest flags-follow-a-category-change-without-a-move
  (let [applied (atom [])
        done (promise)]
    (with-redefs [db/get-categories (fn [] [{:id 1 :name "parcels" :flag_color "orange"}
                                            {:id 2 :name "newsletter" :flag_color nil}])
                  db/email-location (fn [message-id] (when-not (= "unknown" message-id)
                                                       {:folder "INBOX" :connection-id "c1"}))
                  client/apply-flags! (fn [connection-id emails]
                                        (swap! applied conj [connection-id (mapv (juxt :message-id :flag) emails)])
                                        (deliver done true)
                                        {:flagged (count emails)})]
      (server/sync-flags! [{:message-id "cleared" :old-category-id 1 :new-category-id nil}
                           {:message-id "to-parcels" :old-category-id 2 :new-category-id 1}
                           {:message-id "unchanged" :old-category-id 1 :new-category-id 1}
                           {:message-id "unflagged" :old-category-id 2 :new-category-id nil}
                           {:message-id "unknown" :old-category-id nil :new-category-id 1}])
      (is (true? (deref done 5000 false)))
      (is (= [["c1" [["cleared" :clear] ["to-parcels" "orange"]]]] @applied)
          "Only changed categories that involve a flag, and only e-mails whose location is known"))))

(deftest redirect-targets-refuse-control-characters
  (is (= "/fallback" (server/safe-redirect-path "/\t/evil.example" "/fallback")) "Browsers strip the tab: //evil.example")
  (is (= "/fallback" (server/safe-redirect-path "/\n/evil.example" "/fallback")))
  (is (= "/emails?page=2" (server/safe-redirect-path "/emails?page=2" "/fallback"))))

(deftest only-one-event-bus-job-runs-at-a-time
  (let [claim! @#'server/claim-event-bus-job!
        release! @#'server/release-event-bus-job!]
    (release!)
    (try
      (is (true? (claim! :mbox-import)))
      (is (= :busy (server/start-language-redetection!)) "A re-detection waits for the running import")
      (is (false? (claim! :mbox-import)))
      (finally (release!)))))

(deftest a-referer-from-another-site-also-marks-a-cross-site-request
  (is (true? (server/cross-site-request? {:request-method :post :headers {"referer" "https://other.example/page" "host" "plauna.example"}})))
  (is (false? (server/cross-site-request? {:request-method :post :headers {"referer" "https://Plauna.example/emails" "host" "plauna.example"}}))))

(deftest every-cross-site-post-is-refused
  (let [handler (server/wrap-authentication (fn [_] {:status 200}))]
    (is (= 403 (:status (handler {:request-method :post :uri "/admin/categories/1" :session {}
                                  :headers {"origin" "https://evil.example" "host" "plauna.example"}}))))))

(deftest session-cookies-are-secure-behind-https
  (let [handler (server/wrap-secure-session-cookie (fn [_] {:status 200 :headers {"Set-Cookie" ["ring-session=abc;Path=/;HttpOnly"]}}))]
    (is (= ["ring-session=abc;Path=/;HttpOnly;Secure"]
           (get-in (handler {:headers {"x-forwarded-proto" "https"}}) [:headers "Set-Cookie"])))
    (is (= ["ring-session=abc;Path=/;HttpOnly"]
           (get-in (handler {:headers {}}) [:headers "Set-Cookie"])) "Plain HTTP in the LAN keeps working")))

(deftest no-other-page-may-frame-plauna
  (let [handler (server/wrap-frame-protection (fn [_] {:status 200 :headers {"Content-Type" "text/html"}}))
        headers (:headers (handler {:request-method :get :uri "/admin"}))]
    (is (= "DENY" (get headers "X-Frame-Options")))
    (is (= "frame-ancestors 'none'" (get headers "Content-Security-Policy")))
    (is (= "text/html" (get headers "Content-Type"))))
  (is (nil? ((server/wrap-frame-protection (constantly nil)) {:uri "/nothing"}))
      "An unmatched route stays unmatched"))

(deftest the-referer-redirect-takes-only-the-path
  (is (= "/emails?page=2" (server/same-origin-referer {:headers {"referer" "https://plauna.example:8443/emails?page=2" "host" "plauna:8080"}}))
      "A proxy that rewrites Host or the port does not break the way back")
  (is (nil? (server/same-origin-referer {:headers {"referer" "https://evil.example//evil.example/x"}}))))

(deftest page-scripts-get-401-when-the-session-expired
  (let [handler (server/wrap-authentication (fn [_] {:status 200}))]
    (is (= 401 (:status (handler {:request-method :get :uri "/training/status" :session {} :headers {"sec-fetch-mode" "cors"}}))))
    (is (= 302 (:status (handler {:request-method :get :uri "/emails" :session {} :headers {"sec-fetch-mode" "navigate"}}))))))

(deftest a-missing-confidence-is-not-an-error
  (is (= 1.0 (:category-confidence (server/params->update-request {:category "3"}))))
  (is (= 0.5 (:category-confidence (server/params->update-request {:category "3" :category-confidence "0.5"})))))

(deftest fetch-metadata-decides-before-origin
  (is (false? (server/cross-site-request? {:request-method :post :headers {"sec-fetch-site" "same-origin" "origin" "null" "host" "plauna.example"}}))
      "A same-origin form under Referrer-Policy: no-referrer sends Origin: null")
  (is (true? (server/cross-site-request? {:request-method :post :headers {"sec-fetch-site" "same-site" "origin" "https://git.example" "host" "plauna.example"}}))
      "Another service under the same domain is refused")
  (is (false? (server/cross-site-request? {:request-method :post :headers {"sec-fetch-site" "same-origin" "origin" "https://plauna.example" "host" "plauna:8080"}}))
      "A proxy that rewrites Host does not matter"))

(deftest a-stored-secret-is-not-sent-to-a-new-server
  (is (true? (server/secret-redirected? "" "stored" [["evil.example" "imap.example"]])))
  (is (false? (server/secret-redirected? "new-secret" "stored" [["evil.example" "imap.example"]])) "Entering the secret again is fine")
  (is (false? (server/secret-redirected? "" "stored" [["IMAP.example " "imap.example"] ["" nil]])) "Only a real change counts")
  (is (false? (server/secret-redirected? "" nil [["evil.example" "imap.example"]])) "Without a stored secret (OAuth) nothing is asked")
  (let [updated (atom nil)]
    (with-redefs [db/get-connection (fn [_] {:id "c1" :host "imap.example" :user "me" :port 993 :secret "stored"})
                  db/get-categories (constantly [])
                  db/update-connection (fn [c] (reset! updated c))]
      (let [response ((server/make-routes {})
                      {:request-method :put :uri "/admin/connections/c1"
                       :params {:id "c1" :host "evil.example" :user "me" :port "993" :secret ""}
                       :session {:authenticated true}})]
        (is (= 400 (:status response)))
        (is (nil? @updated))))))

(deftest e-mail-links-are-url-safe
  (let [id "<a?b@x>"]
    (is (= id (#'server/decode-message-id (.encodeToString (java.util.Base64/getUrlEncoder) (.getBytes id "UTF-8")))))
    (is (= id (#'server/decode-message-id (.encodeToString (java.util.Base64/getEncoder) (.getBytes id "UTF-8"))))
        "Links from before keep working")))

(deftest the-batch-button-only-appears-for-a-real-batch
  (is (= "/parse-batches/..%2F..%2Fadmin%2Fcategories%2F5%3Fx%3D1/move" (server/batch-move-url "../../admin/categories/5?x=1"))))

(deftest page-scripts-are-recognised-over-plain-http
  (let [handler (server/wrap-authentication (fn [_] {:status 200}))]
    (is (= 401 (:status (handler {:request-method :post :uri "/metadata/category" :session {} :headers {"x-plauna-fetch" "1"}}))))))

(deftest a-category-change-for-a-deleted-e-mail-is-refused
  (with-redefs [db/email-exists? (constantly false)
                db/update-metadata-category (fn [& _] (throw (ex-info "must not write" {})))]
    (is (= 410 (:status (server/recategorize-email-response {} {:message-id "gone" :category "3" :force "true"}))))))

(deftest a-changed-oauth-target-drops-the-stored-tokens
  (let [deleted (atom [])]
    (with-redefs [db/get-connection (fn [_] {:id "c1" :host "imap.example" :user "me" :port 993 :security "ssl" :check-ssl-certs true
                                             :auth-type "oauth2" :auth-provider 3 :secret nil})
                  db/update-connection (fn [_] nil)
                  db/get-categories (constantly [])
                  db/get-oauth-tokens (fn [_] {:refresh-token "r"})
                  db/delete-access-token (fn [id] (swap! deleted conj id))]
      (let [routes (server/make-routes {})
            put (fn [params] (routes {:request-method :put :uri "/admin/connections/c1" :session {:authenticated true}
                                      :params (merge {:id "c1" :host "imap.example" :user "me" :port "993" :security "ssl"
                                                      :check-ssl-certs "true" :auth-type "oauth2" :auth-provider "3" :secret ""} params)}))]
        (is (= 200 (:status (put {:folder "INBOX"}))))
        (is (= [] @deleted) "Changing something else keeps the tokens")
        (is (= 200 (:status (put {:host "evil.example"}))) "An OAuth connection needs no password to change its server")
        (is (= ["c1"] @deleted) "but its tokens are not sent to the new server")
        (put {:auth-provider "9"})
        (is (= ["c1" "c1"] @deleted) "nor to another provider")))))

(deftest the-parse-summary-names-re-categorized-e-mails
  (let [message (:content (server/folder-parse-summary-message {:folder "Trash" :processed 0 :skipped 5 :skipped-elsewhere 0 :recategorized 4 :errors 0 :remaining 0}))]
    (is (str/includes? message "1 already stored e-mail(s) skipped"))
    (is (str/includes? message "4 already stored e-mail(s) given the chosen category"))))

(deftest anonymous-requests-cannot-upload
  (let [handler (server/wrap-authentication (fn [_] {:status 200}))]
    (is (= 415 (:status (handler {:request-method :post :uri "/login" :session {}
                                  :headers {"content-type" "multipart/form-data; boundary=x" "content-length" "10115"}}))))
    (is (= 413 (:status (handler {:request-method :post :uri "/css/x" :session {}
                                  :headers {"content-type" "application/x-www-form-urlencoded" "content-length" "1000000"}}))))
    (is (= 200 (:status (handler {:request-method :post :uri "/login" :session {}
                                  :headers {"content-type" "application/x-www-form-urlencoded" "content-length" "40"}}))))
    (is (= 200 (:status (handler {:request-method :post :uri "/emails/parse" :session {:authenticated true :auth-generation 0 :authenticated-at (System/currentTimeMillis)}
                                  :headers {"content-type" "multipart/form-data; boundary=x" "content-length" "10115"}})))
        "A logged-in upload is not affected")))

(deftest training-follows-the-wall-clock-after-a-dst-change
  (let [zone (java.time.ZoneId/of "Europe/Berlin")
        now (java.time.ZonedDateTime/of 2026 3 29 4 0 0 0 zone)
        delay (server/daily-training-delay-millis now (java.time.LocalTime/of 2 0) (.toInstant now))]
    (is (= (java.time.ZonedDateTime/of 2026 3 30 2 0 0 0 zone) (.plusNanos now (* delay 1000000))))))

(deftest a-new-language-is-offered-even-with-as-many-old-preferences
  (let [added (atom nil)]
    (with-redefs [db/get-language-preferences (fn [] (if @added [{:language "eng"} {:language "deu"}] [{:language "eng"}]))
                  db/get-languages (fn [] [{:language "deu"}])
                  db/add-language-preferences (fn [prefs] (reset! added prefs))]
      (server/language-preferences)
      (is (= [["deu" false]] @added)))))

(deftest invalid-language-codes-are-refused
  (let [response ((server/make-routes {}) {:request-method :post :uri "/metadata/language" :session {:authenticated true}
                                           :params {:message-id "m" :language "../../etc"}})]
    (is (= 400 (:status response)))))

(deftest maintenance-refuses-changes-until-the-restart
  (let [flag @#'server/maintenance?
        handler (server/wrap-maintenance (fn [_] {:status 200}))]
    (try
      (reset! flag true)
      (is (= 503 (:status (handler {:request-method :post :uri "/metadata/category"}))))
      (is (= 503 (:status (handler {:request-method :get :uri "/emails"}))) "Only the database page stays open: some pages write while shown")
      (is (= 200 (:status (handler {:request-method :post :uri "/admin/database/config"}))) "The database page still works")
      (is (= 503 (:status (handler {:request-method :post :uri "/admin/database"}))) "Schema changes stay paused")
      (finally (reset! flag false)))))

(deftest migration-drains-admitted-web-requests-before-copying
  (let [flag @#'server/maintenance?
        wait-work @#'server/await-work!
        started (promise)
        finish-request (promise)
        draining (promise)
        committed (atom false)
        handler (server/wrap-maintenance
                 (fn [_]
                   (deliver started true)
                   (when (deref finish-request 3000 false) (reset! committed true))
                   {:status 204}))]
    (with-redefs-fn {#'server/await-work! (fn [& args]
                                         (deliver draining true)
                                         (apply wait-work args))
                     #'server/running-writers (constantly [])
                     #'plauna.messaging/barrier! (constantly {:ok true})
                     #'plauna.client/disconnect-all (fn [] nil)
                     #'plauna.client/stop-health-checks! (fn [] nil)
                     #'server/stop-training-scheduler! (fn [] nil)
                     #'server/stop-retention-scheduler! (fn [] nil)
                     #'app/stop-bulk-work! (fn [] nil)}
      (fn []
        (let [request (future (handler {:request-method :post :uri "/metadata/category"}))]
          (try
            (is (deref started 2000 false))
            (let [copy (future (#'server/enter-maintenance!) @committed)]
              (is (deref draining 2000 false))
              (is (= 503 (:status (handler {:request-method :post :uri "/metadata/category"}))))
              (is (= :waiting (deref copy 150 :waiting)))
              (deliver finish-request true)
              (is (true? (deref copy 3000 false)) "A write admitted before maintenance is included in the copy")
              (is (= 204 (:status (deref request 2000 {})))))
            (finally
              (deliver finish-request true)
              (reset! flag false))))))))

(deftest a-refused-migration-gives-the-lock-back
  (let [job @#'server/event-bus-job]
    (with-redefs-fn {#'server/render-database-page (fn [page] {:status 200 :page page})
                     #'server/running-writers (constantly [])
                     #'plauna.db-migration/migrate! (fn [_pause!] {:ok false :error "MariaDB already contains e-mails."})
                     #'plauna.db-config/load-config (constantly {:type :mariadb})}
      (fn []
        (let [response ((server/make-routes {}) {:request-method :post :uri "/admin/database/migrate" :session {:authenticated true}})]
          (is (re-find #"already contains" (get-in response [:page :message :text])))
          (is (nil? @job) "An import or another attempt may run again")
          (is (false? (server/in-maintenance?)) "Nothing was paused"))))))

(deftest a-migration-waits-for-running-work-before-anything-is-paused
  (let [migrated (atom false)]
    (with-redefs-fn {#'server/render-database-page (fn [page] {:status 200 :page page})
                     #'server/running-writers (constantly ["a folder parse or retry"])
                     #'plauna.db-migration/migrate! (fn [_] (reset! migrated true) {:ok true})
                     #'plauna.db-config/load-config (constantly {:type :mariadb})}
      (fn []
        (let [response ((server/make-routes {}) {:request-method :post :uri "/admin/database/migrate" :session {:authenticated true}})]
          (is (re-find #"wait until this has finished: a folder parse" (get-in response [:page :message :text])))
          (is (false? @migrated))
          (is (nil? @@#'server/event-bus-job)))))))

(deftest the-copy-only-starts-once-nothing-writes
  (let [busy-until (+ (System/currentTimeMillis) 300)]
    (with-redefs-fn {#'server/running-writers (fn [] (if (< (System/currentTimeMillis) busy-until) ["a folder parse or retry"] []))}
      (fn []
        (is (true? (server/await-no-writers! 5000 50)))
        (is (>= (System/currentTimeMillis) busy-until) "It returned only after the parse had ended"))))
  (with-redefs-fn {#'server/running-writers (constantly ["a training run"])}
    (fn []
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"could not pause.*a training run.*Nothing was copied"
                            (server/await-no-writers! 200 50))
          "Work that does not end stops the migration instead of copying a changing database"))))

(deftest maintenance-also-refuses-the-oauth-callback
  (let [flag @#'server/maintenance?
        handler (server/wrap-maintenance (fn [_] {:status 200}))]
    (try
      (reset! flag true)
      (is (= 503 (:status (handler {:request-method :get :uri "/oauth2/callback"}))))
      (finally (reset! flag false)))))

(deftest maintenance-lets-only-the-database-page-through
  (let [flag @#'server/maintenance?
        added (atom nil)]
    (try
      (reset! flag true)
      (with-redefs [db/get-language-preferences (fn [] [{:language "eng"}])
                    db/get-languages (fn [] [{:language "deu"}])
                    db/add-language-preferences (fn [prefs] (reset! added prefs))]
        (let [handler (server/wrap-maintenance (server/make-routes {}))]
          (is (= 503 (:status (handler {:request-method :get :uri "/admin/languages" :session {:authenticated true}}))))
          (is (nil? @added) "Showing the language page would have recorded \"deu\"")))
      (let [handler (server/wrap-maintenance (fn [_] {:status 200}))]
        (is (= 200 (:status (handler {:request-method :get :uri "/admin/database"}))))
        (is (= 200 (:status (handler {:request-method :post :uri "/login"}))))
        (is (= 200 (:status (handler {:request-method :get :uri "/css/tailwind.css"}))))
        (is (= 503 (:status (handler {:request-method :get :uri "/emails"})))))
      (finally (reset! flag false)))))

(deftest e-mails-that-could-not-be-saved-stop-the-copy
  (let [copied (atom false)
        flag @#'server/maintenance?
        job @#'server/event-bus-job]
    (try
      (with-redefs-fn {#'server/render-database-page (fn [page] {:status 200 :page page})
                       #'server/running-writers (constantly [])
                       #'plauna.messaging/barrier! (constantly {:ok false :failed ["<lost@x>"]})
                       #'plauna.client/disconnect-all (fn [] nil)
                       #'plauna.client/stop-health-checks! (fn [] nil)
                       #'server/stop-training-scheduler! (fn [] nil)
                       #'server/stop-retention-scheduler! (fn [] nil)
                       #'plauna.application/stop-bulk-work! (fn [] nil)
                       ;; Like the real migrate!: the copy only follows a pause that returned.
                       #'plauna.db-migration/migrate! (fn [pause!]
                                                        (try (pause!) (reset! copied true) {:ok true}
                                                             (catch Exception e {:ok false :error (.getMessage e)})))
                       #'plauna.db-config/load-config (constantly {:type :mariadb})}
        (fn []
          (let [response ((server/make-routes {}) {:request-method :post :uri "/admin/database/migrate" :session {:authenticated true}})
                text (get-in response [:page :message :text])]
            (is (false? @copied) "Nothing is copied")
            (is (re-find #"1 e-mail\(s\) could not be saved.*<lost@x>" text))
            (is (re-find #"Start the migration again" text) "The way on is named"))))
      (finally (reset! flag false) (reset! job nil)))))

(deftest category-page-renders-every-tab-with-pending-messages
  (with-redefs [app/category-email-count (fn [_ _] 3)
                app/recent-category-emails (fn [_ _ _] [])
                app/suggestion-counts (fn [& _] {"sender" 0 "domain" 0 "model" 0})
                server/model-scores-summary (fn [] {})
                plauna.client/disconnected-connections (fn [] [])]
    (doseq [tab ["suggestions" "emails" "settings"]]
      (let [html (server/category-page {} {:id 1 :name "Temporary"} {:tab tab} [{:type :success :content "Saved it."}])]
        (is (str/includes? html "Temporary") tab)
        (is (str/includes? html "Saved it.") tab)))))

(deftest server-messages-keep-english-content-and-show-in-the-page-language
  (let [message (server/message :alert :msg.unknown-category)]
    (is (= "Unknown category." (:content message)) "Logs and callers read the English text")
    (is (= "Unbekannte Kategorie."
           (:content (binding [plauna.i18n/*lang* :de] (plauna.markup/type->toast-role message))))
        "A German page shows it in German")))

(deftest model-scores-are-stale-after-a-model-switch-or-training
  (let [at (java.time.Instant/parse "2026-11-07T10:00:00Z")
        info (fn [m] (merge {:at at :emails 10 :model "naive-bayes" :trained-at "2026-11-06T10:00:00Z" :complete? true} m))
        summary (fn [stored current-model trained-at]
                  (with-redefs [preferences/model-scores-info (fn [] stored)
                                preferences/categorization-model (fn [] current-model)
                                preferences/last-successful-training-at (fn [] (some-> trained-at java.time.Instant/parse))
                                server/scoring-running? (fn [] false)]
                    (server/model-scores-summary)))]
    (is (false? (:stale? (summary (info {}) "naive-bayes" "2026-11-06T10:00:00Z"))))
    (is (true? (:stale? (summary (info {}) "maxent" "2026-11-06T10:00:00Z"))) "Another model type was activated")
    (is (true? (:stale? (summary (info {}) "naive-bayes" "2026-11-07T09:00:00Z")))
        "A training that ended while the run was going (before it finished) still makes the scores stale")
    (is (false? (:stale? (summary (info {:model nil :trained-at nil}) "maxent" "2026-11-06T10:00:00Z")))
        "Older scores without a recorded model only compare the training time")
    (is (true? (:incomplete? (summary (info {:complete? false}) "naive-bayes" "2026-11-06T10:00:00Z"))))))

(deftest language-switch-returns-to-the-page-it-was-used-on
  (with-redefs [preferences/update-preference (fn [& _] nil)]
    (let [routes (server/make-routes {})
          switch (fn [params referer]
                   (routes {:request-method :post :uri "/ui-language" :params params
                            :headers (cond-> {"host" "plauna.local"} referer (assoc "referer" referer))}))]
      (is (= "/admin/database" (get-in (switch {:ui-language "en" :redirect-url "/admin/database"} "http://plauna.local/admin/database/test")
                                       [:headers "Location"]))
          "The page's own address wins over the Referer, which names the POST route a page answered")
      (is (= "/emails?page=2" (get-in (switch {:ui-language "de" :redirect-url ""} "http://plauna.local/emails?page=2")
                                      [:headers "Location"]))
          "Without one, back to the Referer")
      (is (= "/" (get-in (switch {:ui-language "de" :redirect-url "//evil.example"} nil) [:headers "Location"]))
          "An off-site target is refused"))))

(deftest saving-an-unknown-category-changes-nothing
  (let [updated (atom false)]
    (with-redefs [db/category-by-id (constantly nil)
                  app/update-category! (fn [& _] (reset! updated true))]
      (let [response ((server/make-routes {}) {:request-method :post :uri "/admin/categories/999"
                                                :params {:name "Ghost"} :headers {}})]
        (is (= 303 (:status response)))
        (is (= "/categories" (get-in response [:headers "Location"])))
        (is (false? @updated) "No IMAP folder is created and nothing is saved")
        (is (= :msg.unknown-category (:key (last (server/take-messages!)))))))))

(deftest a-holding-folder-that-is-another-category-s-folder-is-refused
  (let [updated (atom false)
        created (atom false)
        categories [{:id 1 :name "parcels" :destination_folder nil}
                    {:id 2 :name "temporary" :destination_folder nil}]]
    (with-redefs [db/category-by-id (fn [id] (first (filter #(= id (:id %)) categories)))
                  db/get-categories (constantly categories)
                  db/get-connections (constantly [{:folder "INBOX"}])
                  app/update-category! (fn [& _] (reset! updated true))
                  app/create-new-category! (fn [& _] (reset! created true))]
      (let [routes (server/make-routes {})
            response (routes {:request-method :post :uri "/admin/categories/1" :headers {}
                              :params {:name "parcels" :destination-folder "" :archive-days "3" :archive-folder "Categories/Temporary"}})]
        (is (= 303 (:status response)))
        (is (false? @updated) "Nothing is saved")
        (is (= [:msg.holding-folder-is-category-folder ["Categories/Temporary" "temporary"]]
               ((juxt :key :args) (last (server/take-messages!)))))
        (routes {:request-method :post :uri "/admin/categories" :headers {}
                 :params {:name "invoices" :archive-days "3" :archive-folder "inbox"}})
        (is (false? @created))
        (is (= :msg.holding-folder-is-watched (:key (last (server/take-messages!)))))
        (routes {:request-method :post :uri "/admin/categories/1" :headers {}
                 :params {:name "parcels" :destination-folder "" :archive-days "3" :archive-folder ""}})
        (is (true? @updated) "The default Temporary is no category's folder here")))))

(deftest saving-an-e-mail-of-the-clean-up-leaves-it-where-it-is
  (let [moved (atom 0)
        saved (atom 0)
        placed? (atom true)]
    (with-redefs [db/email-category-state (fn [_] {:category-id 4 :folder "Temporary" :connection-id "c1"})
                  db/held? (fn [_] @placed?)
                  server/enriched-email-by-message-id (fn [_] {})
                  db/get-categories (constantly [{:id 4 :name "temp"} {:id 5 :name "work"}])
                  db/category-by-id {4 {:id 4 :name "temp"} 5 {:id 5 :name "work"}}
                  app/move-email-to-category (fn [& _] (swap! moved inc) {:result :ok})
                  server/save-metadata-form (fn [& _] (swap! saved inc))]
      (let [routes (server/make-routes {})
            save (fn [category] (routes {:request-method :post :uri "/metadata" :headers {}
                                         :params {:message-id "<m@x>" :category category :move "on"}}))]
        (save "4")
        (is (= [0 1] [@moved @saved]) "Same category: saved, not pulled out of the holding folder")
        (is (= :msg.e-mail-stays-in-holding-folder (:key (last (server/take-messages!)))) "And the user is told")
        (save "5")
        (is (= [1 2] [@moved @saved]) "A new category moves it as before")
        (reset! placed? false)
        (save "4")
        (is (= [2 3] [@moved @saved]) "An e-mail the clean-up never held (or trashed: it is restored) moves as before")))))

(deftest a-deleted-category-is-refused-before-anything-moves
  (let [moved (atom 0)
        saved (atom 0)]
    (with-redefs [db/email-exists? (constantly true)
                  db/category-by-id (constantly nil)
                  db/email-category-state (fn [_] {:category-id 4})
                  db/held? (constantly false)
                  server/enriched-email-by-message-id (fn [_] {})
                  app/move-email-to-category (fn [& _] (swap! moved inc) {:result :ok})
                  db/update-metadata-category (fn [& _] (swap! saved inc))
                  server/save-metadata-form (fn [& _] (swap! saved inc))]
      (doseq [force [nil "true"]]
        (let [response (server/recategorize-email-response {} {:message-id "<m@x>" :category "9" :force force})]
          (is (= 409 (:status response)))
          (is (= "unknown-category" (:body response)))))
      (let [routes (server/make-routes {})]
        (routes {:request-method :post :uri "/metadata" :headers {}
                 :params {:message-id "<m@x>" :category "9" :language "de" :move "on"}})
        (is (= :msg.unknown-category-nothing-saved (:key (last (server/take-messages!))))))
      (is (= [0 0] [@moved @saved]) "Nothing was moved or saved"))))

(deftest the-e-mail-page-saves-only-a-real-language-code
  (let [saved (atom [])]
    (with-redefs [db/category-by-id {4 {:id 4 :name "work"}}
                  server/save-metadata-form (fn [params & _] (swap! saved conj params))]
      (let [routes (server/make-routes {})
            save (fn [language] (routes {:request-method :post :uri "/metadata" :headers {}
                                         :params {:message-id "<m@x>" :category "4" :language language}}))]
        (save "Deutsch (CH)")
        (is (empty? @saved))
        (is (= [:msg.invalid-language-nothing-saved ["Deutsch (CH)"]] ((juxt :key :args) (last (server/take-messages!)))))
        (save "../de")
        (is (empty? @saved) "Nothing that could leave the data directory as part of a model file name")
        (save "de ")
        (save "")
        (save "n/a")
        (is (= 3 (count @saved)) "A code with blanks around it, no language and n/a are saved")))
    (is (= "de" (:language (server/params->update-request {:language " de " :category ""})))
        "The saved language is trimmed")))

(deftest a-connection-must-not-watch-a-holding-folder
  (let [added (atom false)
        updated (atom false)]
    (with-redefs [db/get-categories (constantly [{:id 1 :name "parcels" :archive_days 3 :archive_folder nil}])
                  db/add-connection (fn [_] (reset! added true))
                  db/update-connection (fn [_] (reset! updated true))
                  db/get-connection (constantly {:id "c1" :host "h" :user "u" :secret "s" :security "ssl" :check-ssl-certs true})]
      (let [routes (server/make-routes {})]
        (routes {:request-method :post :uri "/admin/connections" :headers {}
                 :params {:host "h" :user "u" :secret "s" :folder "temporary" :security "ssl" :port "993"}})
        (is (false? @added))
        (is (= [:msg.watched-folder-is-holding-folder ["temporary" "parcels"]]
               ((juxt :key :args) (last (server/take-messages!)))))
        (let [response (routes {:request-method :put :uri "/admin/connections/c1" :headers {}
                                :params {:id "c1" :host "h" :user "u" :secret "" :folder "Temporary" :security "ssl" :check-ssl-certs "true"}})]
          (is (= 400 (:status response)))
          (is (false? @updated)))))))

(deftest suggestion-counts-endpoint-returns-only-the-asked-methods
  (with-redefs [db/category-by-id (fn [id] (when (= 3 id) {:id 3 :name "Temporary"}))
                app/suggestion-counts (fn [_ _ _ methods] (into {} (map (fn [m] [m 7])) methods))]
    (let [routes (server/make-routes {})
          response (routes {:request-method :get :uri "/categories/3/suggestion-counts"
                            :params {:min "60" :methods "domain,model,bogus"}})]
      (is (= 200 (:status response)))
      (is (= {"domain" 7 "model" 7} (cheshire.core/parse-string (:body response))))
      (is (= 404 (:status (routes {:request-method :get :uri "/categories/99/suggestion-counts" :params {}})))))))

(deftest training-status-translates-the-label-and-the-finish-step
  (reset! server/training-progress {:status :finished :label "Manual training" :phase :writing
                                    :result {:type :info :key :scoring.done :args [3] :content "Model scores are ready for 3 e-mails."}})
  (binding [plauna.i18n/*lang* :de]
    (let [status (server/training-status)]
      (is (= "Manuelles Training" (:label status)))
      (is (= "Die Modell-Bewertung ist für 3 E-Mails fertig." (:detail (last (:steps status))))))))
