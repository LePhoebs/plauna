(ns plauna.client
  (:require
   [plauna.preferences :as p]
   [plauna.database :as db]
   [plauna.client.oauth :as oauth]
   [clojure.string :as s]
   [taoensso.telemere :as t]
   [plauna.interfaces :as int]
   [plauna.application :as app]
   [plauna.core.email :as core-email]
   [plauna.core.flags :as flags]
   [clojure.core.async :as async])
  (:import
   (plauna.core.email Header Body-Part Participant Email)
   (jakarta.mail Store Session Folder FolderNotFoundException BodyPart Multipart Message Part Message$RecipientType Flags Flags$Flag AuthenticationFailedException MessagingException FetchProfile FetchProfile$Item UIDFolder$FetchProfileItem)
   (jakarta.mail.internet InternetAddress MailDateFormat MimeBodyPart MimeMessage MimePart MimeUtility)
   (java.io InputStream IOException)
   (org.eclipse.angus.mail.imap IMAPFolder IMAPMessage)
   (jakarta.mail.event ConnectionAdapter ConnectionEvent MessageCountAdapter MessageCountEvent MessageCountListener)
   (jakarta.mail.search ComparisonTerm MessageIDTerm ReceivedDateTerm)
   (java.lang AutoCloseable)
   (java.time LocalDate ZoneId)
   (java.util Date Properties UUID)
   (org.eclipse.angus.mail.imap IdleManager IMAPStore)
   (java.util.concurrent Executors ExecutorService TimeUnit ScheduledExecutorService ScheduledFuture ThreadFactory)))

(set! *warn-on-reflection* true)

;; A small pool rather than a single thread: each connection's health check does blocking IMAP/HTTP
;; work, so one slow or hung connection on a single-thread scheduler would stall every other
;; connection's health check.
(defonce executor-service (Executors/newScheduledThreadPool 4))

(defonce parent-folder-name "Categories")

(defonce connections (atom {}))

(defonce health-checks (atom {}))

(declare connect)

(declare reconnect)

(declare start-monitoring)

(declare stop-monitoring)

(declare schedule-health-checks)

(declare refresh-access-token)

(defn default-port-for-security [security]
  (if (= security "ssl") 993 143))

(defn oauth2? [connection-config] (= "oauth2" (:auth-type connection-config)))

(defn security [connection-config]
  (let [security (get connection-config :security "ssl")]
    (if (some #(= security %) ["ssl" "starttls" "plain"])
      security
      "ssl")))

(defn port [connection-config]
  (str (get connection-config :port (default-port-for-security (security connection-config)))))

(defn check-ssl-certs? [connection-config] (get connection-config :check-ssl-certs true))

(def imap-connect-timeout-millis
  "Bound on establishing the TCP connection. Without it an unreachable host blocks the caller for the
   operating system's default (minutes) - on the health-check pool or a request thread."
  "15000")

(def imap-read-timeout-millis
  "Bound on a single socket read. IDLE is not affected (the IdleManager waits on a selector), but every
   command and every body fetch is: five seconds was too little for large messages on slow links and
   turned a slow server into a 'lost' connection."
  "30000")

(defn default-imap-properties ^Properties [connection-config]
  (doto (new Properties)
    (.setProperty "mail.imap.port" (port connection-config))
    (.setProperty "mail.imap.usesocketchannels" "true")
    (.setProperty "mail.imap.connectiontimeout" imap-connect-timeout-millis)
    (.setProperty "mail.imap.timeout" imap-read-timeout-millis)
    (.setProperty "mail.imap.partialfetch" "false")
    (.setProperty "mail.imap.fetchsize" "1048576")))

(defn oauth-properties [connection-config]
  (fn [^Properties properties]
    (if (oauth2? connection-config)
      (doto properties (.setProperty "mail.imap.auth.mechanisms" "XOAUTH2"))
      properties)))

(defn security-properties [connection-config]
  (let [security-key (security connection-config)]
    (fn [^Properties properties]
      (cond (= security-key "ssl") (doto properties (.setProperty "mail.imap.ssl.enable" "true"))
            ;; starttls.required: without it the library silently continues in plaintext (sending the
            ;; password) when the server does not offer STARTTLS.
            (= security-key "starttls") (doto properties
                                          (.setProperty "mail.imap.starttls.enable" "true")
                                          (.setProperty "mail.imap.starttls.required" "true"))
            (= security-key "plain") properties
            :else (doto properties (.setProperty "mail.imap.ssl.enable" "true"))))))

(defn certification-check-properties [connection-config]
  (if (not (check-ssl-certs? connection-config))
    (fn [^Properties properties] (doto properties (.setProperty "mail.imap.ssl.trust" "*")))
    (fn [^Properties properties] properties)))

(defn set-debug-mode [connection-config]
  (let [debug? (get connection-config :debug false)]
    (fn [^Session session]
      (if debug? (doto session (.setDebug true)) session))))

(defn config->session [connection-config]
  (-> (default-imap-properties connection-config)
      ((security-properties connection-config))
      ((oauth-properties connection-config))
      ((certification-check-properties connection-config))
      Session/getInstance
      ((set-debug-mode connection-config))))

(defn connection-config->store [connection-config]
  ;; Always use the "imap" store. SSL is enabled via mail.imap.ssl.enable (see security-properties), not
  ;; by switching to the "imaps" store. This matters because IdleManager requires the folder to use
  ;; socket channels (mail.imap.usesocketchannels=true), and that — along with every other property here —
  ;; lives under the mail.imap.* prefix. The "imaps" store reads mail.imaps.* instead, so usesocketchannels
  ;; would be ignored and IdleManager.watch would fail with "Folder is not using SocketChannels".
  (.getStore ^Session (config->session connection-config) "imap"))

(defn login
  ([connection-config ^Store store]
   (if (oauth2? connection-config)
     (let [tokens (db/get-oauth-tokens (:id connection-config))]
       (.connect store (:host connection-config) (:user connection-config) (:access-token tokens)))
     (.connect store (:host connection-config) (:user connection-config) (:secret connection-config)))
   store)
  ([connection-config]
   (login connection-config (connection-config->store connection-config))))

(defn folder-separator [^Store store] (.getSeparator (.getDefaultFolder store)))

(defn- subscribe-quietly!
  "Subscribe a folder Plauna created, so mail programs that list only subscribed folders (Thunderbird,
   many webmails) show it. A server that refuses only costs the subscription."
  [^Folder folder]
  (try (.setSubscribed folder true)
       (catch Exception e
         (t/log! {:level :debug :error e} ["Could not subscribe the folder" (.getFullName folder)]))))

(defn create-folder [^Store store ^String folder-name result-map]
  (let [folder ^IMAPFolder (.getFolder store folder-name)]
    (if (not (.exists folder))
      (do (when (.create folder Folder/HOLDS_MESSAGES) (subscribe-quietly! folder))
          (conj result-map {folder-name :created}))
      (conj result-map {folder-name :already-exists}))))

(defn default-category-folder-name
  "The default folder for a category, ignoring any custom destination: 'Categories/<Name>'."
  [store lower-case-folder-name]
  (str parent-folder-name (folder-separator store) (s/capitalize lower-case-folder-name)))

(defn structured-folder-name
  "The folder a category's mail should be moved to: the custom destination if configured, otherwise the default 'Categories/<Name>'."
  [store lower-case-folder-name]
  (let [destination-folder (:destination_folder (db/category-by-name lower-case-folder-name))]
    (if (s/blank? destination-folder)
      (default-category-folder-name store lower-case-folder-name)
      destination-folder)))

(defn create-folders
  ([store folder-names]
   (create-folders store folder-names {}))
  ([store folder-names result-map]
   (if (empty? folder-names)
     result-map
     (let [result (create-folder store (structured-folder-name store (first folder-names)) result-map)]
       (recur store (rest folder-names) result)))))

(defn swap-new-period-check [identifier future]
  ;; Cancel any health check already scheduled for this connection before replacing it; otherwise a
  ;; reconnect orphans the previous ScheduledFuture, which keeps running forever on the shared executor.
  ;; swap-vals! makes the replacement atomic, so two concurrent schedulers cannot both keep their future.
  (let [[before _] (swap-vals! health-checks assoc identifier future)]
    (when-let [^ScheduledFuture existing (get before identifier)]
      (when-not (identical? existing future)
        (.cancel existing true)))))

;; Primitives

(defn clean-config [config]
  (-> (dissoc config :secret)
      (dissoc :debug)))

(defn id-from-config [config]
  (str (UUID/nameUUIDFromBytes (.getBytes ^String (str (hash (clean-config config)))))))

(defn- close-folder-without-expunge!
  "Close an IMAP folder WITHOUT expunging. Folder.close() with no argument is close(true): it would
   permanently remove every message the user has flagged \\Deleted in a mail client but not yet
   expunged - in the monitored INBOX or in a category folder - which is not Plauna's decision to make."
  [^Folder folder]
  (when (and (some? folder) (.isOpen folder))
    (.close folder false)))

(defn- attempt-close-step!
  "Run one teardown step, logging instead of propagating: closing a connection must run every step
   even when an earlier one fails (e.g. a folder that became invalid after the store dropped)."
  [label f]
  (try (f)
       (catch Throwable e
         (t/log! {:level :warn :error e} ["Error while" label "- continuing with the remaining teardown steps."]))))

(defrecord ConnectionData [config ^Store store ^Folder folder ^IdleManager idle-manager capabilities ^MessageCountListener message-count-listener]
  AutoCloseable
  (close [this]
    (t/log! :info "Closing the idle manager, removing from health checks, closing the folder and the store.")
    (attempt-close-step! "stopping the idle manager" #(when idle-manager (.stop idle-manager)))
    (attempt-close-step! "removing the message listener" #(stop-monitoring this))
    (swap! health-checks dissoc (:id config))
    (attempt-close-step! "closing the monitored folder" #(close-folder-without-expunge! folder))
    (attempt-close-step! "closing the store" #(when store (.close store)))))

(defn get-connections [] (vals @connections))

(defn connection-data-from-id ^ConnectionData [id]
  (get @connections id))

(declare disconnect)

(declare forget-disconnected-cache!)

(defn add-to-connections
  "Register connection-data under its id. A different ConnectionData registered before (a second
   'connect' while the first is still live) is closed first: otherwise its store, idle manager and
   message listener would keep running unreachable from the UI and every new e-mail would be handled
   twice."
  [^ConnectionData connection-data]
  (let [id (:id (.config connection-data))
        [before _] (swap-vals! connections assoc id connection-data)
        previous (get before id)]
    (when (and (some? previous) (not (identical? previous connection-data)))
      (t/log! :info ["Replacing the existing connection registration of" id "- closing the previous one."])
      (try (disconnect previous)
           (catch Exception e (t/log! {:level :warn :error e} ["Could not close the replaced connection" id]))))
    (forget-disconnected-cache!)
    @connections))

;; Construct email from message

(defn text? [content-type] (s/starts-with? (s/lower-case content-type) "text"))

(defn mime-type [content-type] (s/lower-case (first (s/split content-type #";"))))

(defonce fallback-charset "us-ascii")

(defn charset [content-type]
  ;; Extract the charset parameter wherever it appears (handling optional quotes). A text/* part is not
  ;; required to declare a charset (e.g. "Content-Type: text/plain"); fall back rather than NPE when the
  ;; charset parameter is absent or malformed.
  (or (when (text? content-type)
        (some-> (re-find #"(?i)charset\s*=\s*\"?([^\";\s]+)" content-type)
                second
                s/lower-case))
      fallback-charset))

(defn disposition [disposition] (when (some? disposition) (s/lower-case disposition)))

(defn- address-of [address]
  (when (instance? InternetAddress address) (.getAddress ^InternetAddress address)))

(defn envelope-message-id
  "The Message-ID from the ENVELOPE (in its storable form, see core-email/storable-message-id), or a
   stable synthetic one (see core-email/synthetic-message-id) when the message has no such header -
   Plauna cannot store a message without an id. The synthetic id uses the first From address, like the
   mbox parser and the raw-header fallback, so one message gets the same id whichever way it is read.
   Ids used to be made from the Sender header first: an e-mail stored under such an id keeps it."
  [^IMAPMessage message]
  (let [message-id (.getMessageID message)]
    (if (s/blank? message-id)
      (let [sent (.getSentDate message)
            date (when sent (quot (.getTime sent) 1000))
            subject (.getSubject message)
            from (address-of (first (.getFrom message)))
            sender (address-of (.getSender message))
            id-for #(core-email/synthetic-message-id date % subject)
            id (id-for (or from sender))]
        (if (and (some? from) (some? sender) (not= (s/lower-case from) (s/lower-case sender))
                 (not (db/email-exists? id))
                 (db/email-exists? (id-for sender)))
          (id-for sender)
          id))
      (core-email/storable-message-id message-id))))

(defn create-header [^IMAPMessage message]
  (let [sent (.getSentDate message)]
    (new Header (envelope-message-id message) (.getInReplyTo message) (.getSubject message)
                (mime-type (.getContentType message))
                (when sent (quot (.getTime sent) 1000)))))

;; Body parts receive the Message-ID explicitly instead of asking the message again: getMessageID
;; needs the IMAP ENVELOPE, which is exactly what is unavailable for the messages handled by the
;; raw-header fallback below (see envelope-or-raw-headers).
(defmulti create-body-part (fn [body-part _ _] (type body-part)))

(defn- transfer-encoding
  "The Content-Transfer-Encoding of a message or part from the BODYSTRUCTURE the server already sent.
   Reading it through getHeader instead would fetch the part's header block: one extra round trip per
   part and per message."
  [^MimePart part]
  (try (.getEncoding part) (catch Exception _ nil)))

(defn- content-stream
  "The content of a part with its Content-Transfer-Encoding undone. The mail library refuses a part whose
   encoding it does not know (\"8-bit\", \"utf-8\" - sloppy mailers write such things), and with it the
   whole message, every time it is read. Such content is in practice not encoded at all, so its raw
   bytes are used instead, as the mbox parser does."
  ^InputStream [^Part part]
  (try (.getInputStream part)
       (catch IOException e
         (if (re-find #"(?i)unknown encoding" (str (.getMessage e)))
           (cond (instance? MimeBodyPart part) (.getRawInputStream ^MimeBodyPart part)
                 (instance? MimeMessage part) (.getRawInputStream ^MimeMessage part)
                 :else (throw e))
           (throw e)))))

(defn- text-of
  "The text of a text part or single-part message. The bytes are decoded by core-email/decode-text rather
   than by getContent: the mail library reads a part without a charset as US-ASCII and replaces every
   umlaut, and fails outright on a sloppy declaration such as charset=\"\\UTF-8\"."
  ^String [^Part part]
  (with-open [in (content-stream part)]
    (core-email/decode-text (.readAllBytes in) (charset (.getContentType part)))))

(defmethod create-body-part String [content ^IMAPMessage message message-id]
  (new Body-Part message-id (charset (.getContentType message)) (mime-type (.getContentType message)) (transfer-encoding message) content (.getFileName message) (.getDisposition message)))

(defmethod create-body-part BodyPart [^BodyPart bodypart ^IMAPMessage message message-id]
  (let [content-type (.getContentType bodypart)]
    (if (.isMimeType bodypart "multipart/*")
      (create-body-part (.getContent bodypart) message message-id)
      ;; Only textual content is persisted (as a String). Attachments (PDFs, images, ...) are never
      ;; downloaded: getContent would transfer the complete part from the server only for its bytes to
      ;; be dropped here. Storing them would bloat the DB and, on MariaDB, fail the insert outright.
      ;; Attachments are intentionally not stored, mirroring the mbox parser.
      (let [content (when (text? content-type) (text-of bodypart))]
        (new Body-Part message-id (charset content-type) (mime-type content-type) (transfer-encoding bodypart)
             (when (string? content) content)
             (.getFileName bodypart) (disposition (.getDisposition bodypart)))))))

(defmethod create-body-part :default [_ ^IMAPMessage message message-id]
  ;; A non-multipart message whose body is neither a String nor a recognised part (e.g. a bare
  ;; attachment): keep its metadata but do not store the (binary) content.
  (new Body-Part message-id (charset (.getContentType message)) (mime-type (.getContentType message)) (transfer-encoding message) nil (.getFileName message) (.getDisposition message)))

(defmethod create-body-part Multipart [^Multipart multipart ^IMAPMessage message message-id]
  (mapv (fn [i] (create-body-part (.getBodyPart multipart i) message message-id))
        (range 0 (.getCount multipart))))

(defn- realize-body-parts [body-parts]
  (vec (flatten [body-parts])))

;; TODO remove duplication with parser.clj
(defn uuid [^String name] (str (java.util.UUID/nameUUIDFromBytes (.getBytes name))))

(defmulti create-participant (fn [address _ _] (type address)))

(defmethod create-participant InternetAddress [^InternetAddress address contact-type message-id]
  (let [name (.getPersonal address)
        address (.getAddress address)
        contact-key (uuid (str name address))]
    (new Participant address name contact-key contact-type message-id)))

(defn create-participants
  "The participants of a message, tagged with message-id (the header's id, synthetic or not)."
  [^IMAPMessage message message-id]
  ;; Two sender entries: :sender is the envelope sender - the Sender header, which the server fills with
  ;; From when there is none - as Plauna has always stored it, so stored e-mails and new ones share those
  ;; features. :from is the From address (what mail clients show), an extra feature for the model.
  ;; plauna.parser stores both the same way for an mbox import.
  (let [sender (.getSender message)
        sender-participant [(when sender (create-participant sender :sender message-id))
                            (mapv (fn [address] (create-participant address :from message-id)) (.getFrom message))]
        recipient-participants (mapv (fn [address] (create-participant address :receiver message-id)) (.getRecipients message Message$RecipientType/TO))
        cc-participants (mapv (fn [address] (create-participant address :cc message-id)) (.getRecipients message Message$RecipientType/CC))
        bcc-participants (mapv (fn [address] (create-participant address :bcc message-id)) (.getRecipients message Message$RecipientType/BCC))]
    (filterv some? (flatten [sender-participant recipient-participants cc-participants bcc-participants]))))

;; Raw-header fallback. IMAPMessage answers getMessageID/getSubject/getSentDate/getSender/getRecipients
;; from the server's ENVELOPE. For a message with malformed address headers some servers return an
;; ENVELOPE that angus-mail cannot parse, and every one of those accessors then fails with
;; "Failed to load IMAP envelope" - forever, on every backfill. The raw header block (getHeader) is
;; fetched separately and parses fine, so these helpers rebuild the same data from it, leniently.

(defn raw-header
  "The first value of a header, or nil."
  [^MimeMessage message ^String name]
  (first (.getHeader message name)))

(defn decode-header-text
  "Decode RFC 2047 encoded words; return the text unchanged if it is not decodable."
  [text]
  (when (some? text)
    (try (MimeUtility/decodeText text) (catch Exception _ text))))

(defn header-date-seconds
  "Parse an RFC 5322 Date header into epoch seconds, or nil if it is missing or unparseable."
  [text]
  (when-not (s/blank? text)
    (try (quot (.getTime (.parse (MailDateFormat.) (s/trim text))) 1000)
         (catch Exception _ nil))))

(defn- valid-address? [^InternetAddress address]
  (try (.validate address) true (catch Exception _ false)))

(defn header-addresses
  "Every syntactically valid address of a header, parsed leniently. Invalid entries (and a header that
   cannot be parsed at all) are dropped instead of failing the whole message."
  [^MimeMessage message ^String name]
  (let [values (.getHeader message name)]
    (if (empty? values)
      []
      (try (filterv valid-address? (InternetAddress/parseHeader (s/join ", " values) false))
           (catch Exception e
             (t/log! :debug ["Ignoring unparseable" name "header:" (.getMessage e)])
             [])))))

(defn header-from-raw-headers [^MimeMessage message]
  (let [subject (decode-header-text (raw-header message "Subject"))
        date (header-date-seconds (raw-header message "Date"))
        message-id (raw-header message "Message-ID")
        ^InternetAddress from (or (first (header-addresses message "From")) (first (header-addresses message "Sender")))]
    (new Header (if (s/blank? message-id)
                  (core-email/synthetic-message-id date (when from (.getAddress from)) subject)
                  (core-email/storable-message-id message-id))
                (raw-header message "In-Reply-To")
                subject
                (mime-type (.getContentType message))
                date)))

(defn participants-from-raw-headers [^MimeMessage message message-id]
  ;; Like create-participants: :sender is Sender, else From; :from the From addresses.
  (let [from-addresses (header-addresses message "From")
        sender (or (first (header-addresses message "Sender")) (first from-addresses))
        sender-participant [(when sender (create-participant sender :sender message-id))
                            (mapv #(create-participant % :from message-id) from-addresses)]
        recipients (mapv #(create-participant % :receiver message-id) (header-addresses message "To"))
        cc (mapv #(create-participant % :cc message-id) (header-addresses message "Cc"))
        bcc (mapv #(create-participant % :bcc message-id) (header-addresses message "Bcc"))]
    (filterv some? (flatten [sender-participant recipients cc bcc]))))

(defn- envelope-or-raw-headers
  "The [header participants] of a message: from the IMAP ENVELOPE when the server delivers a usable
   one, otherwise rebuilt from the raw header block."
  [^IMAPMessage message]
  (try
    (let [header (create-header message)]
      [header (create-participants message (:message-id header))])
    (catch MessagingException e
      (t/log! :info ["The IMAP envelope of message" (.getMessageNumber message) "could not be loaded (" (.getMessage e) "). Reading its raw headers instead."])
      (let [header (header-from-raw-headers message)]
        [header (participants-from-raw-headers message (:message-id header))]))))

(defn message-id-of
  "The Message-ID of an IMAP message (synthetic when the header is missing), from the ENVELOPE or, when
   that cannot be loaded, the raw header block. The same id message->email stores, so the cheap
   already-stored check recognises messages without a Message-ID header too."
  [^IMAPMessage message]
  (try (envelope-message-id message)
       (catch MessagingException _ (:message-id (header-from-raw-headers message)))))

(defn- message-content
  "What create-body-part should build the body from: the Multipart of a multipart message (built from the
   BODYSTRUCTURE, no body download), the text of a single text part, or a placeholder for a single
   binary part whose bytes are never downloaded because only text is stored."
  [^IMAPMessage message]
  (cond (.isMimeType message "multipart/*") (.getContent message)
        (text? (.getContentType message)) (text-of message)
        :else ::binary-content))

(defn message->email [^IMAPMessage message]
  (let [[header participants] (envelope-or-raw-headers message)]
    (new Email
         header
         (realize-body-parts (create-body-part (message-content message) message (:message-id header)))
         participants)))

;; Calls

(defn capability-name [^IMAPStore store ^String cap-name]
  (when (.hasCapability store cap-name)
    (keyword (clojure.string/lower-case cap-name))))

(defn capabilities [^Store store]
  (filterv some? (mapv #(capability-name store %) ["MOVE"])))

(declare new-idle-manager)

(defn- ensure-idle-manager!
  "The registered ConnectionData of the connection, with a fresh IdleManager when the current one has
   stopped running (its selector thread died): .watch would otherwise fail with 'IdleManager is not
   running' at every health check and new mail would never be delivered again."
  ^ConnectionData [^ConnectionData connection-data]
  (when (some? connection-data)
    (let [^IdleManager current (:idle-manager connection-data)]
      (if (and (some? current) (.isRunning current))
        connection-data
        (let [id (-> connection-data :config :id)
              ^IdleManager fresh (new-idle-manager (:config connection-data))
              replacement (assoc connection-data :idle-manager fresh)
              ;; Only replace the registration that is still current, so a concurrent reconnect is not undone.
              after (swap! connections (fn [registry] (if (identical? (get registry id) connection-data) (assoc registry id replacement) registry)))]
          (if (identical? (get after id) replacement)
            (do (t/log! :warn ["The IDLE manager of connection" id "was not running any more. Started a new one."])
                replacement)
            ;; Lost the race against a concurrent reconnect: the manager just created would run
            ;; unreferenced forever, so stop it and use whatever is registered now.
            (do (.stop fresh)
                (get after id))))))))

(defn start-idling-for-id [id]
  (when-let [^ConnectionData connection-data (ensure-idle-manager! (connection-data-from-id id))]
    (t/log! :debug ["Starting to idle for id:" id])
    (.watch ^IdleManager (.idle-manager connection-data) (.folder connection-data))))

(defn- record-monitor-failure!
  "Keep a trace of a new message the monitor could not read, so it is listed with the folder's
   failures and can be retried by UID. Best effort: identification must never fail the caller."
  [context connection-id ^IMAPFolder folder folder-name ^IMAPMessage message ^Exception error]
  (try
    (let [attempt (fn [f] (try (f) (catch Exception _ nil)))]
      (int/record-parse-failure (:db context)
                                {:connection-id connection-id
                                 :folder folder-name
                                 :uid (attempt #(.getUID folder message))
                                 :uid-validity (attempt #(.getUIDValidity folder))
                                 :message-number (attempt #(.getMessageNumber message))
                                 :message-id (attempt #(message-id-of message))
                                 :subject (attempt #(try (.getSubject message)
                                                         (catch MessagingException _ (decode-header-text (raw-header message "Subject")))))
                                 :error (str (.getMessage error))}))
    (catch Throwable inner
      (t/log! {:level :warn :error inner} ["Could not record the failure of a new message in" folder-name]))))

(defn message-count-listener [connection-id folder folder-name context]
  (proxy [MessageCountAdapter] []
    (messagesAdded [^MessageCountEvent event]
      (t/log! :debug "Received new message event.")
      (try
        (doseq [^IMAPMessage message (.getMessages event)]
          (try
            (t/log! :debug ["Processing message:" message])
            (.setPeek message true)
            (let [parsed-email (message->email message)
                  process (app/handle-incoming-imap-email parsed-email
                                                          {:connection-id connection-id :origin-folder folder :message message :move? true :relocate? true}
                                                          context)]
              (if (= :error (:result process))
                ;; handle-incoming-imap-email catches everything (a locked database, a failing
                ;; analyzer): record it like a read failure, so the message is listed and can be retried.
                (do (t/log! {:level :error :error (:exception process)} ["An error occured while handling the incoming message in" folder-name "; recording it as a failure."])
                    (record-monitor-failure! context connection-id folder folder-name message (:exception process)))
                (t/log! :info ["The email with subject" (-> parsed-email :header :subject) "was handled successfully"])))
            (catch Exception e
              ;; The mail library's event queue swallows listener exceptions silently. Without this catch
              ;; one unreadable message would abort the other new messages of the same event.
              (t/log! {:level :error :error e} ["A new message in" folder-name "could not be read or processed; recording it as a failure and continuing with the next one."])
              (record-monitor-failure! context connection-id folder folder-name message e))))
        (finally
          ;; Re-arm IDLE exactly once, whatever happened above. Otherwise new mail would only be noticed
          ;; again at the next health check.
          (try
            (when-let [conn-data ^ConnectionData (connection-data-from-id connection-id)]
              (t/log! :debug ["Idling on the folder" folder-name "while waiting for new messages."])
              (.watch ^IdleManager (.idle-manager conn-data) (.folder conn-data)))
            (catch Exception e
              (t/log! {:level :error :error e} ["Could not resume IDLE on" folder-name "- the next health check will retry."]))))))))

(defn open-folder-in-store [^Store store ^String folder-name]
  (let [folder ^IMAPFolder (.getFolder store folder-name)]
    (when (not (.isOpen folder))
      (.open folder Folder/READ_WRITE))
    folder))

(defn same-message-id?
  "True when a message's Message-ID header is exactly message-id (as Plauna stores it, see
   core-email/storable-message-id): character for character, only surrounding spaces ignored."
  [message-id ^Message message]
  ;; From the ENVELOPE, or - for a message whose ENVELOPE the library cannot parse, stored through the
  ;; raw-header fallback - from the raw header block, like message-id-of.
  (let [header (or (try (.getMessageID ^MimeMessage message) (catch Exception _ nil))
                   (try (raw-header message "Message-ID") (catch Exception _ nil)))]
    (and (some? header)
         (= (s/trim (str (core-email/storable-message-id (s/trim header)))) (s/trim (str message-id))))))

(defn find-by-message-id
  "The messages of an open folder whose Message-ID is exactly message-id. The IMAP SEARCH behind
   MessageIDTerm only pre-selects: servers compare case-insensitively and match substrings, so
   <abc@x> also finds <ABC@x> and <xabc@x> - acting on every hit would move, flag or trash other
   e-mails. Every hit is therefore checked against its header."
  [^Folder folder message-id]
  (filterv (partial same-message-id? message-id)
           (.search folder (MessageIDTerm. (core-email/imap-message-id message-id)))))

(defn copy-message
  "Copy a message to the target folder and delete it from the source. Returns true once the copy is in
   the target folder, false when the copy itself failed. A failure while removing the original is only
   logged: the message already sits in the target, and reporting the move as failed would make the
   next attempt copy it a second time."
  [^Message message ^Folder source-folder ^Folder target-folder]
  (if-not (try
            (.setPeek ^IMAPMessage message true)
            (.copyMessages source-folder (into-array Message [message]) target-folder)
            (t/log! :debug ["Copied" message])
            true
            (catch Exception e (t/log! {:level :error :error e} ["There was an error copying the message" message])
                   false))
    false
    (do
      (try
        (.setFlag message Flags$Flag/DELETED true)
        (t/log! :debug ["Set DELETED flag for" message])
        ;; Expunge ONLY the message we copied (UID EXPUNGE, which needs the UIDPLUS extension). The no-arg
        ;; expunge would remove every DELETED-flagged message in the folder, including unrelated ones the
        ;; user flagged in a mail client. Without UIDPLUS the copy stays flagged until a client expunges.
        (if (.hasCapability ^IMAPStore (.getStore source-folder) "UIDPLUS")
          (do (.expunge ^IMAPFolder source-folder (into-array Message [message]))
              (t/log! :debug ["Expunged the copied message from the source folder"]))
          (t/log! :info ["The server supports neither MOVE nor UIDPLUS: the copied message stays in" (.getFullName source-folder) "flagged as deleted until a mail client expunges the folder."]))
        (catch Exception e
          (t/log! {:level :warn :error e} ["The message was copied to" (.getFullName target-folder) "but could not be removed from" (.getFullName source-folder) "- the original stays there."])))
      true)))

(defn inbox-or-category-folder-name [^Store store ^String folder-name default]
  (let [real-default (if (s/blank? default) "INBOX" default)]
    (if (nil? folder-name) real-default (structured-folder-name store folder-name))))

(defn inbox-or-default-category-folder-name
  "Like inbox-or-category-folder-name but resolves a category to its DEFAULT folder, ignoring any custom destination.
   Used to locate emails that were filed before per-email folder tracking existed: they always live under the default scheme."
  [^Store store ^String folder-name default]
  (let [real-default (if (s/blank? default) "INBOX" default)]
    (if (nil? folder-name) real-default (default-category-folder-name store folder-name))))

(defn- ensure-folder-exists!
  "Create a target folder the server does not have yet (a custom category destination that was never
   created). Returns true when the folder exists afterwards."
  [^IMAPFolder folder]
  (or (.exists folder)
      (do (t/log! :info ["Creating the missing IMAP folder" (.getFullName folder)])
          (when (.create folder Folder/HOLDS_MESSAGES)
            (subscribe-quietly! folder)
            true))))

(defn- move-supported? [^Store store]
  (.hasCapability ^IMAPStore store "MOVE"))

(defn same-folder-name?
  "True when two full folder names mean the same folder: INBOX is case-insensitive in IMAP, every
   other folder name is not."
  [a b]
  (if (= "INBOX" (s/upper-case (str b))) (= "INBOX" (s/upper-case (str a))) (= a b)))

;; ── Apple Mail flags ─────────────────────────────────────────────────────────────

(defn- user-keywords-allowed?
  "True when the server keeps keywords of the client's choosing in this folder (PERMANENTFLAGS \\*)."
  [^Folder folder]
  (let [permanent (.getPermanentFlags folder)]
    (boolean (and permanent (.contains permanent Flags$Flag/USER)))))

(defn- flags-of ^Flags [system-flag keywords]
  (let [result (Flags.)]
    (when system-flag (.add result ^Flags$Flag system-flag))
    (doseq [^String keyword keywords] (.add result keyword))
    result))

(defn set-category-flag!
  "Give messages of an open READ_WRITE folder the Apple Mail flag of color (a plauna.core.flags color
   id), or take Plauna's flag and its color away again when color is :clear. Without permission for
   keywords on the server only the plain flag (red in Apple Mail) is set."
  [^Folder folder messages color]
  (when (seq messages)
    (let [message-array (into-array Message messages)
          keywords? (user-keywords-allowed? folder)
          all-color-keywords (set (vals flags/color-keywords))]
      (if (= :clear color)
        (do (.setFlags folder ^"[Ljakarta.mail.Message;" message-array (flags-of Flags$Flag/FLAGGED (when keywords? all-color-keywords)) false)
            (t/log! :debug ["Removed the flag of" (count messages) "message(s) in" (.getFullName folder)]))
        (let [[to-set to-clear] (flags/keywords-for color)]
          (.setFlags folder ^"[Ljakarta.mail.Message;" message-array (flags-of Flags$Flag/FLAGGED (when keywords? to-set)) true)
          (when (and keywords? (seq to-clear))
            (.setFlags folder ^"[Ljakarta.mail.Message;" message-array (flags-of nil to-clear) false))
          (when-not keywords?
            (t/log! :info ["The server does not keep custom keywords in" (.getFullName folder) "- the messages get a plain flag without the color" color]))
          (t/log! :debug ["Flagged" (count messages) "message(s) in" (.getFullName folder) color]))))))

(defn flagged?
  "True when the message carries the \\Flagged system flag."
  [^Message message]
  (.isSet message Flags$Flag/FLAGGED))

(defn category-flag-color
  "The flag color id configured for a category name, or nil - also when the lookup fails: a flag is a
   convenience and must never stop the move it accompanies."
  [category-name]
  (when-not (s/blank? category-name)
    (try (flags/valid-color (:flag_color (db/category-by-name category-name)))
         (catch Exception e
           (t/log! {:level :warn :error e} ["Could not read the flag color of the category" category-name])
           nil))))

(defn- flag-quietly!
  "set-category-flag!, but a failure is only logged: a flag is a convenience and must never stop a move."
  [^Folder folder messages color]
  (when (some? color)
    (try (set-category-flag! folder messages color)
         (catch Exception e
           (t/log! {:level :warn :error e} ["Could not flag" (count messages) "message(s) in" (.getFullName folder)])))))

(defn- flag-by-id-quietly!
  "Look message-id up in an open folder and apply flag to it; like flag-quietly!, a failure - of the
   search as well - is only logged."
  [^IMAPFolder folder message-id flag]
  (when (some? flag)
    (try (when-let [found (seq (find-by-message-id folder message-id))]
           (set-category-flag! folder found flag))
         (catch Exception e
           (t/log! {:level :warn :error e} ["Could not flag" message-id "in" (.getFullName folder)])))))

(defn- move-message-to-folder
  "The move part of move-message: returns the folder name, or nil when the message stayed in place
   because the move failed. Never throws."
  [^Message message ^Folder source-folder ^Store store ^String structured-folder]
  (try
    (let [target-folder ^IMAPFolder (.getFolder ^Store store ^String structured-folder)]
      (cond
        (same-folder-name? (.getFullName source-folder) structured-folder)
        (do (t/log! :debug ["Target folder" structured-folder "is the same as the source folder. Leaving the message in place."])
            structured-folder)

        (not (ensure-folder-exists! target-folder))
        (do (t/log! :warn ["The target folder" structured-folder "does not exist and could not be created. Leaving the message in place."])
            nil)

        (move-supported? store)
        (do (t/log! :debug ["Moving message from" source-folder "to" target-folder])
            (.setPeek ^IMAPMessage message true)
            (.moveMessages ^IMAPFolder source-folder (into-array Message [message]) target-folder)
            structured-folder)

        :else
        (do (t/log! :debug "Server does not support the IMAP MOVE command. Using copy and delete as fallback.")
            ;; Only report the new folder if the copy+delete actually succeeded, so a failed
            ;; fallback is never recorded as a completed move.
            (when (copy-message message source-folder target-folder)
              structured-folder))))
    (catch Exception e
      (t/log! {:level :warn :error e} ["Moving a message from" (.getFullName source-folder) "to" structured-folder "failed. The message stays where it is."])
      nil)))

(defn move-message
  "Find the proper location for the email and move it there. Returns the name of the folder to which
   the email was moved, or nil when the move did not complete (the message is then still in the
   source folder). Never throws: the e-mail has already been saved when this runs, and a failed move
   must not be mistaken for an unreadable message."
  [connection-id ^Message message ^Folder source-folder ^String target-name]
  (let [connection-data (connection-data-from-id connection-id)
        ;; Resolve and open the target folder from the SAME Store as the source folder. moveMessages and
        ;; the copy fallback cannot operate across two different Stores, and during a bulk parse the source
        ;; lives in a dedicated bulk-read Store rather than the monitor's Store.
        store ^Store (.getStore source-folder)
        structured-folder (inbox-or-category-folder-name store target-name (-> connection-data :config :folder))
        color (category-flag-color target-name)]
    ;; Flag first: MOVE and COPY carry the flags along, and a message that stays in place keeps them.
    ;; Flagging afterwards would mean opening the target folder on this Store, which is the IDLE
    ;; monitor's during real-time delivery.
    (flag-quietly! source-folder [message] color)
    (let [result (move-message-to-folder message source-folder store structured-folder)]
      ;; A message that could not be filed must not wear the category's flag: the color promises the
      ;; clean-up, which only looks in the category's folder.
      (when (and (some? color) (nil? result))
        (flag-quietly! source-folder [message] :clear))
      result)))

(defn monitor->map [monitor]
  (if (nil? monitor)
    {:connected false :folder-open false}
    (let [store ^Store (-> monitor :store)
          folder ^IMAPFolder (-> monitor :folder)]
      {:connected (.isConnected ^Store store)
       :folder-open    (.isOpen ^IMAPFolder folder)})))

(defn folders-in-store [^Store store]
  (.list (.getDefaultFolder store) "*"))

(defn connected? [^ConnectionData connection-data] (.isConnected ^Store (:store connection-data)))

(def disconnected-cache-millis
  "How long the disconnected-connections result is reused. It is computed for the warning banner of
   EVERY page, and computing it costs a database query plus one IMAP NOOP per connection
   (IMAPStore.isConnected pings the server)."
  5000)

(defonce ^:private disconnected-cache (atom nil))

(defn- compute-disconnected-connections []
  (let [active @connections]
    (filterv (fn [conn]
               (let [cd (get active (:id conn))]
                 (or (nil? cd) (not (connected? cd)))))
             (db/get-connections))))

(defn disconnected-connections
  "Returns configured connections (from DB) that are not currently connected.
   A connection is disconnected when it has no active ConnectionData or its store reports false.
   The result is cached briefly, see disconnected-cache-millis."
  []
  (let [now (System/currentTimeMillis)
        cached @disconnected-cache]
    (if (and cached (< (- now (:at cached)) disconnected-cache-millis))
      (:value cached)
      (let [value (compute-disconnected-connections)]
        (reset! disconnected-cache {:at now :value value})
        value))))

(defn forget-disconnected-cache!
  "Drop the cached banner state, e.g. right after a connection was added, connected or removed."
  []
  (reset! disconnected-cache nil))

(defn- set-message-as-peek [^IMAPMessage message] (.setPeek message true))

(defn- set-messages-as-peek [messages] (doseq [message messages] (set-message-as-peek message)))

(defn- move-found-messages!
  "Move already located messages between two open folders of the same Store: with the MOVE command
   when the server has it, otherwise by copy + delete (the library itself has no fallback and fails
   with a BAD response on servers without MOVE). Returns true when every message ended up in target."
  [^IMAPFolder source-folder ^IMAPFolder target-folder found-messages]
  (set-messages-as-peek found-messages)
  (if (move-supported? (.getStore source-folder))
    (do (.moveMessages source-folder (into-array Message found-messages) target-folder)
        true)
    (do (t/log! :debug "Server does not support the IMAP MOVE command. Using copy and delete as fallback.")
        (every? true? (mapv #(copy-message % source-folder target-folder) found-messages)))))

(defn- move-message-between-open-folders!
  "Search message-id in source-folder and move it to target-folder; both folders are already open on
   the same Store. Records the new location. flag (see plauna.core.flags/flag-change) is applied only after a successful
   move, in the target folder: a failed move leaves the e-mail, its category and its flag unchanged.
   Returns true, :not-found, or false when the move did not complete."
  [connection-id ^IMAPFolder source-folder ^IMAPFolder target-folder ^String source-folder-name ^String target-folder-name message-id flag]
  (let [found-messages (find-by-message-id source-folder message-id)]
    (t/log! :debug ["Found" (count found-messages) "messages when searched for the message-id:" message-id])
    (if (some? (seq found-messages))
      (do
        (t/log! :debug ["Moving e-mail from" source-folder-name "to" target-folder-name "using a dedicated IMAP connection"])
        (if (move-found-messages! source-folder target-folder found-messages)
          (do (db/update-email-folder message-id target-folder-name)
              (db/update-email-connection message-id connection-id)
              (flag-by-id-quietly! target-folder message-id flag)
              true)
          false))
      (do (t/log! :info ["No messages found in" source-folder-name "for" message-id])
          :not-found))))

(def max-open-folders
  "Folders a dedicated Store keeps open at once. Each open folder holds its own IMAP connection, and
   servers allow only a few per user (Dovecot 10 by default, IDLE monitor included); the least
   recently used folder is closed to open another."
  4)

(defn- with-dedicated-store
  "Call (f store folder-named release!) with a short-lived Store of the connection, where
   (folder-named name) opens a folder READ_WRITE once and reuses it, and (release! name) closes it
   early - every open folder holds its own IMAP connection, and servers limit them per user. Every
   folder is closed afterwards WITHOUT expunging, and so is the Store; the IDLE monitor's Store is
   never touched."
  [connection-config f]
  (when (oauth2? connection-config) (refresh-access-token connection-config))
  (with-open [^Store store (login connection-config)]
    (let [open-folders (atom {})
          ;; Folder names, least recently used first.
          recency (atom [])
          touch! (fn [folder-name] (swap! recency #(conj (filterv (complement #{folder-name}) %) folder-name)))
          release! (fn [^String folder-name]
                     (when-let [folder (get @open-folders folder-name)]
                       (swap! open-folders dissoc folder-name)
                       (swap! recency #(filterv (complement #{folder-name}) %))
                       (attempt-close-step! "closing a folder of a dedicated connection" #(close-folder-without-expunge! folder))))
          folder-named (fn ^IMAPFolder [^String folder-name]
                         (if-let [folder (get @open-folders folder-name)]
                           (do (touch! folder-name) folder)
                           (do (when (>= (count @open-folders) max-open-folders)
                                 (release! (first @recency)))
                               (let [folder (open-folder-in-store store folder-name)]
                                 (swap! open-folders assoc folder-name folder)
                                 (touch! folder-name)
                                 folder))))]
      (try
        (f store folder-named release!)
        (finally
          (doseq [folder (vals @open-folders)]
            (attempt-close-step! "closing a folder of a dedicated connection" #(close-folder-without-expunge! folder))))))))

(defn move-message-on-dedicated-store!
  "Move message-id between two folders using a short-lived Store that is independent of IdleManager
   (see with-dedicated-store: nothing is expunged when the folders close)."
  [connection-config source-folder-name target-folder-name message-id flag]
  (try
    (with-dedicated-store connection-config
      (fn [^Store store folder-named _]
        (let [^IMAPFolder source-folder (folder-named source-folder-name)]
          (cond
            ;; Look for the e-mail first: a recategorization tries every account in turn, and one that
            ;; does not hold the e-mail must not get the category's folder created.
            (empty? (find-by-message-id source-folder message-id))
            (do (t/log! :info ["No messages found in" source-folder-name "for" message-id])
                :not-found)

            ;; A custom destination may never have been created on this account (it was offline when the
            ;; category was saved) or was deleted since; the incoming path creates it the same way.
            (not (ensure-folder-exists! (.getFolder store ^String target-folder-name)))
            (do (t/log! :warn ["The target folder" target-folder-name "does not exist and could not be created."]) false)

            :else
            (move-message-between-open-folders! (:id connection-config) source-folder (folder-named target-folder-name)
                                                source-folder-name target-folder-name message-id flag)))))
    (catch FolderNotFoundException e
      (t/log! {:level :info :error e} ["The source folder" source-folder-name "of" message-id "does not exist any more."])
      :not-found)
    (catch Exception e
      (t/log! {:level :warn :error e} ["Moving" message-id "from" source-folder-name "to" target-folder-name "failed."])
      false)))

(defn- resolve-move-folders
  "[source-folder-name target-folder-name] for moving message-id into category target-name on the
   connection. The recorded folder is the source; without one the e-mail predates folder tracking and
   lives under the DEFAULT folder of source-name, never a (newer, possibly-changed) custom destination."
  ([^ConnectionData connection-data message-id ^String source-name ^String target-name]
   (let [^Store store (:store connection-data)
         monitored (-> connection-data :config :folder)]
     (resolve-move-folders message-id source-name target-name
                           #(inbox-or-default-category-folder-name store % monitored)
                           #(inbox-or-category-folder-name store % monitored))))
  ([message-id ^String source-name ^String target-name default-folder-of category-folder-of]
   (let [recorded-folder (db/email-folder message-id)]
     [(if (s/blank? recorded-folder) (default-folder-of source-name) recorded-folder)
      (category-folder-of target-name)])))

(defn- record-in-place!
  "Nothing moves, but record the resolved location so a previously-unrecorded (legacy) e-mail gets a
   concrete folder and account and stays findable for future moves."
  [connection-id message-id folder-name]
  (t/log! :info ["Source and target folder are both" folder-name "- leaving the message in place."])
  (if (pos? (long (or (:next.jdbc/update-count (first (db/update-email-folder message-id folder-name))) 0)))
    (do (db/update-email-connection message-id connection-id)
        true)
    (do (t/log! :warn ["The e-mail" message-id "is not stored; nothing was recorded."])
        false)))

(declare apply-flags! email-in-folder?)

(defn move-messages-by-id-between-category-folders
  "Return true if the message could be moved, :not-found if its source folder was searched but no
   matching message exists, and false for other failures (for example a disconnected store). The
   message's flag follows the new category (see plauna.core.flags/flag-change)."
  [^String id message-id ^String source-name ^String target-name _context]
  (let [^ConnectionData connection-data (connection-data-from-id id)]
    (if (and (some? connection-data) (connected? connection-data))
      (let [[source-folder-name target-folder-name] (resolve-move-folders connection-data message-id source-name target-name)
            ;; Saving an e-mail without changing its category must not re-flag one the user unflagged
            ;; to keep it.
            flag (when (not= source-name target-name)
                   (flags/flag-change (category-flag-color source-name) (category-flag-color target-name)))]
        (if (same-folder-name? source-folder-name target-folder-name)
          ;; Nothing moves. An e-mail recorded on another account (offline, so this one is tried next)
          ;; is only recorded here when this account really holds it: recorded blindly, the clean-up
          ;; and the flags would look for it on an account without it, or act on another copy.
          (let [recorded-account (:connection-id (db/email-location message-id))
                here? (if (or (nil? recorded-account) (= id recorded-account))
                        true
                        (email-in-folder? id target-folder-name message-id))]
            (cond
              (true? here?) (do (when (some? flag)
                                  (apply-flags! id [{:message-id message-id :folder target-folder-name :flag flag}]))
                                (record-in-place! id message-id target-folder-name))
              (false? here?) :not-found
              :else false))
          ;; Never open move folders on the Store used by IdleManager. Closing either folder after the
          ;; move could otherwise close the monitored INBOX and create a gap in real-time delivery.
          (move-message-on-dedicated-store! (:config connection-data) source-folder-name target-folder-name message-id flag)))
      (do
        (t/log! :info ["IMAP store in connection" id "is not connected. Cancelling the move attempt."])
        false))))

(defn move-emails-by-id!
  "Move many stored messages ([{:message-id :category}]) into their category folders over ONE dedicated
   Store, keeping every folder open for the whole run: one login (and one OAuth refresh) instead of one
   per message. Returns the results in order: true, :in-place (already in its category folder),
   :not-found or false. A message whose move throws counts as false and does not stop the others."
  [^String id moves]
  (let [^ConnectionData connection-data (connection-data-from-id id)]
    (if-not (and (some? connection-data) (connected? connection-data))
      (do (t/log! :info ["IMAP store in connection" id "is not connected. Cancelling the batch move."])
          (vec (repeat (count moves) false)))
      (let [;; A batch holds thousands of e-mails of a handful of categories: look each color up once.
            flag-color-of (memoize category-flag-color)]
        (with-dedicated-store (:config connection-data)
          (fn [^Store store folder-named _]
            (let [target-exists? (memoize (fn [folder-name] (ensure-folder-exists! (.getFolder store ^String folder-name))))
                  ;; A deleted source folder is tried once, not again for every e-mail recorded in it.
                  missing-folders (volatile! #{})
                  monitored (-> connection-data :config :folder)
                  ;; Folder names are resolved on this dedicated Store, once per category: resolving them
                  ;; costs a LIST per call, and the IDLE monitor's Store must not carry a batch's traffic.
                  default-folder-of (memoize #(inbox-or-default-category-folder-name store % monitored))
                  category-folder-of (memoize #(inbox-or-category-folder-name store % monitored))]
              (mapv (fn [{:keys [message-id category]}]
                      ;; Checked again under the lock the clean-up holds while it moves an e-mail: one it
                      ;; moved to a holding folder or the trash after this batch was selected stays there.
                      (db/with-email-category-lock message-id
                        (fn []
                          (if (db/placed-by-clean-up? message-id)
                            :in-place
                            (try
                              (let [[source-folder-name target-folder-name] (resolve-move-folders message-id category category default-folder-of category-folder-of)
                                    flag (flag-color-of category)]
                                (cond
                                  ;; Already where it belongs: neither moved nor flagged. Its flag is the
                                  ;; user's business by now - they may have taken it away to keep the e-mail.
                                  ;; An e-mail recorded on another account is only recorded here when this
                                  ;; account holds it (see move-messages-by-id-between-category-folders).
                                  (same-folder-name? source-folder-name target-folder-name)
                                  (let [recorded-account (:connection-id (db/email-location message-id))]
                                    (cond
                                      (and (some? recorded-account) (not= id recorded-account)
                                           (empty? (find-by-message-id (folder-named target-folder-name) message-id)))
                                      :not-found

                                      (record-in-place! id message-id target-folder-name) :in-place
                                      :else false))

                                  (contains? @missing-folders source-folder-name)
                                  :not-found

                                  (not (target-exists? target-folder-name))
                                  false

                                  :else
                                  (move-message-between-open-folders! id (folder-named source-folder-name) (folder-named target-folder-name)
                                                                      source-folder-name target-folder-name message-id flag)))
                              ;; The recorded source folder was deleted in the mail client meanwhile.
                              (catch FolderNotFoundException e
                                (when-let [^Folder missing (.getFolder e)]
                                  (vswap! missing-folders conj (.getFullName missing)))
                                :not-found)
                              (catch Exception e
                                (t/log! {:level :error :error e} ["Moving" message-id "failed"])
                                false))))))
                    moves))))))))

(def trash-folder-names
  "Last folder name segments (lower case) that mean the trash on servers without SPECIAL-USE."
  app/trash-folder-names)

(defn trash-folder-name
  "The full name of the account's trash: the folder the server marks \\Trash (SPECIAL-USE), else
   one with a well-known trash name. nil when there is none - then nothing is ever moved to a trash."
  [^Store store]
  (let [folders (seq (.list (.getDefaultFolder store) "*"))
        separator (str (folder-separator store))
        marked (some (fn [^IMAPFolder folder]
                       (when (some #(= "\\trash" (s/lower-case %)) (.getAttributes folder))
                         (.getFullName folder)))
                     folders)
        segments (fn [full-name] (s/split full-name (re-pattern (java.util.regex.Pattern/quote separator))))
        ;; The shallowest match: 'Trash' or 'INBOX.Trash', not a category or project folder named so.
        named (->> folders
                   (map #(.getFullName ^Folder %))
                   (filter #(contains? trash-folder-names (s/lower-case (or (last (segments %)) ""))))
                   ;; A category named "Trash" or "Deleted" is never the trash.
                   (remove #(s/starts-with? % (str parent-folder-name separator)))
                   (sort-by (comp count segments))
                   first)]
    (or marked named)))

(defn- trash-if-still-expired! [email trash!]
  (db/with-email-category-lock (:message-id email)
    #(if (db/still-expired? email) (trash!) :skipped)))

(defn- trash-one!
  "Move the stored e-mail message-id from its recorded folder to the trash. Returns :trashed, :missing
   when it is not in that folder any more (the user moved or deleted it), :elsewhere when its folder
   is not the one Plauna files the category into (an archive or the sent folder that was only read),
   or :protected when protect? and the user has taken the flag away (of a copy: the flagged copies go,
   the unflagged one stays and the e-mail counts as protected). :skipped means the stored e-mail no
   longer matches the candidate. category-folder-of returns the folder of a category name. An e-mail
   that Plauna moved to its category's holding folder carries :archive-folder: then that folder is
   the only one it is taken from."
  [folder-named category-folder-of ^String trash-name {:keys [message-id folder protect? category archive-folder] :as email}]
  (cond
    (same-folder-name? folder trash-name)
    (trash-if-still-expired! email #(do (db/mark-email-expired! message-id trash-name) :trashed))

    (not (same-folder-name? folder (or archive-folder (category-folder-of category))))
    :elsewhere

    :else
    (let [^IMAPFolder source (folder-named folder)
          found (seq (find-by-message-id source message-id))
          ;; The protection is decided per copy: a folder can hold the same e-mail twice, and the copy
          ;; the user unflagged to keep it must stay even when the other copy is still flagged.
          to-trash (if protect? (filterv flagged? found) found)
          kept? (< (count to-trash) (count found))]
      (cond
        (nil? found) :missing
        (empty? to-trash) :protected
        :else
        (let [target (folder-named trash-name)]
          ;; Allow category saves during IMAP lookups. Check again just before the move, with the
          ;; same message lock that category saves use.
          (trash-if-still-expired! email
            (fn []
              (cond
                (not (move-found-messages! source target to-trash)) :failed
                ;; A kept copy is still in the category folder: the record keeps pointing there.
                kept? :protected
                :else (do (db/mark-email-expired! message-id trash-name) :trashed)))))))))

(defn- on-connection!
  "Call (f store folder-named release!) on a dedicated Store of connection id for a non-empty list of its
   stored e-mails and return f's counts. A disconnected account counts every e-mail as :offline; an
   account that fails (a rejected login, a dropped connection) counts them as :failed instead of
   throwing, so one broken account never holds up the others."
  [^String id emails f]
  (let [^ConnectionData connection-data (connection-data-from-id id)]
    (cond
      (empty? emails) {}
      (not (and (some? connection-data) (connected? connection-data)))
      (do (t/log! :info ["IMAP store in connection" id "is not connected; its" (count emails) "e-mail(s) wait for the next run."])
          {:offline (count emails)})
      :else
      ;; The counts survive a failure that only comes after f finished (closing the folders or the
      ;; Store): the e-mails were handled, and reporting them all as failed would be wrong.
      (let [result (volatile! nil)]
        (try (with-dedicated-store (:config connection-data)
               (fn [store folder-named release!] (vreset! result (f store folder-named release!))))
             (catch Exception e
               (if-let [counts @result]
                 (do (t/log! {:level :warn :error e} ["The e-mails of connection" id "were handled, but closing its connection failed."])
                     counts)
                 (do (t/log! {:level :warn :error e} ["Could not work on the e-mails of connection" id])
                     {:failed (count emails)}))))))))

(defn- tally
  "Run (per-email email) for every e-mail and count the resulting keywords. The e-mails are handled
   folder by folder and each folder is released before the next one (see with-dedicated-store), so a
   run holds at most two folders open however many folders the e-mails are spread over. An e-mail
   whose folder no longer exists counts as :missing; one that throws otherwise counts as :failed and
   does not stop the others."
  [emails release! per-email]
  (apply merge-with + {}
         (for [[folder group] (group-by :folder emails)]
           (try
             (frequencies
              (map (fn [email]
                     (try (per-email email)
                          (catch FolderNotFoundException _ :missing)
                          (catch Exception e
                            (t/log! {:level :warn :error e} ["Could not handle the e-mail" (:message-id email)])
                            :failed)))
                   group))
             (finally
               ;; A folder that cannot be closed must not lose the counts of the e-mails handled in it.
               (try (release! folder)
                    (catch Exception e
                      (t/log! {:level :warn :error e} ["Could not close the folder" folder]))))))))

(defn trash-expired-emails!
  "Move retention candidates of one connection to its trash. Each candidate carries :message-id,
   :folder, :connection-id, :category, :category-id, :cutoff and :protect?. A candidate must still be
   expired in its category's folder at the time of the move. With :protect?, unflagged copies stay.
   Returns counts for :trashed, :missing, :elsewhere, :protected, :skipped, :failed, :offline or :no-trash."
  [^String id emails]
  (on-connection! id emails
                  (fn [store folder-named release!]
                    (if-let [trash-name (trash-folder-name store)]
                      (let [category-folder-of (memoize #(when % (structured-folder-name store %)))]
                        (tally emails release! #(trash-one! folder-named category-folder-of trash-name %)))
                      (do (t/log! :warn ["Connection" id "has no trash folder; its expired e-mails are kept."])
                          {:no-trash (count emails)})))))

(defn- archive-if-still-due! [email archive!]
  (db/with-email-category-lock (:message-id email)
    #(if (db/still-archive-due? email) (archive!) :skipped)))

(defn- in-holding-folder?
  "Whether the holding folder exists and holds message-id."
  [folder-named ^String archive-folder message-id]
  (try (boolean (seq (find-by-message-id (folder-named archive-folder) message-id)))
       (catch FolderNotFoundException _ false)))

(defn- archive-one!
  "Move the stored e-mail message-id from its category's folder to the category's holding folder
   (:archive-folder). Returns :archived, :missing, :elsewhere, :protected, :skipped or :failed like
   trash-one! does, and :no-holding-folder when the holding folder does not exist and cannot be
   created. With protect?, an e-mail with any unflagged copy stays as a whole: a moved flagged copy
   would sit in the holding folder without a record that points there, and never reach the trash."
  [folder-named category-folder-of target-exists? {:keys [message-id folder protect? category archive-folder archived-folder] :as email}]
  (cond
    ;; Plauna moved it to this holding folder before, and a category change without a move took the
    ;; mark away (A -> B -> A): it is in the holding folder already, its days start now.
    (and (some? archived-folder) (same-folder-name? folder archived-folder) (same-folder-name? folder archive-folder))
    (archive-if-still-due! email #(do (db/mark-email-archived! message-id archive-folder) :archived))

    ;; Also an e-mail that already sits in the holding folder: Plauna did not put it there.
    (not (same-folder-name? folder (category-folder-of category)))
    :elsewhere

    ;; The holding folder is the category's own folder: nothing to move, the retention starts now.
    (same-folder-name? folder archive-folder)
    (archive-if-still-due! email #(do (db/mark-email-archived! message-id archive-folder) :archived))

    :else
    (let [^IMAPFolder source (folder-named folder)
          found (seq (find-by-message-id source message-id))]
      (cond
        ;; A run that was stopped between the move and recording it left the e-mail in the holding
        ;; folder: record it now, so it still reaches the trash.
        (nil? found) (if (in-holding-folder? folder-named archive-folder message-id)
                       (archive-if-still-due! email #(do (db/mark-email-archived! message-id archive-folder) :archived))
                       :missing)
        (and protect? (not-every? flagged? found)) :protected
        (not (target-exists? archive-folder)) :no-holding-folder
        :else
        (archive-if-still-due! email
          (fn []
            (if (move-found-messages! source (folder-named archive-folder) found)
              (do (db/mark-email-archived! message-id archive-folder) :archived)
              :failed)))))))

(defn archive-due-emails!
  "Move the candidates of one connection that have been in their category long enough to the category's
   holding folder. Each candidate carries :message-id, :folder, :connection-id, :category,
   :category-id, :cutoff, :protect? and :archive-folder. Like the trash, only the category's own folder
   is cleaned up, and with :protect? an e-mail with an unflagged copy stays. Returns counts for
   :archived, :missing, :elsewhere, :protected, :skipped, :failed, :no-holding-folder or :offline."
  [^String id emails]
  (on-connection! id emails
                  (fn [^Store store folder-named release!]
                    (let [category-folder-of (memoize #(when % (structured-folder-name store %)))
                          ;; Asked once per folder and run: a server that refuses the name is reported once.
                          target-exists? (memoize
                                          (fn [^String folder-name]
                                            (try (ensure-folder-exists! (.getFolder store folder-name))
                                                 (catch Exception e
                                                   (t/log! {:level :warn :error e} ["Connection" id "cannot create the holding folder" folder-name
                                                                                    "- the e-mails due for it stay where they are and are not moved to the trash either."])
                                                   false))))]
                      (tally emails release! #(archive-one! folder-named category-folder-of target-exists? %))))))

(defn email-in-folder?
  "Whether connection id holds message-id in folder-name, searched over a dedicated Store: true, false
   (not there, or the folder does not exist any more), or nil when it cannot be told."
  [^String id ^String folder-name message-id]
  (let [^ConnectionData connection-data (connection-data-from-id id)]
    (when (and (some? connection-data) (connected? connection-data))
      (try
        (with-dedicated-store (:config connection-data)
          (fn [_ folder-named _]
            (boolean (seq (find-by-message-id (folder-named folder-name) message-id)))))
        (catch FolderNotFoundException _ false)
        (catch Exception e
          (t/log! {:level :warn :error e} ["Could not look for" message-id "in" folder-name])
          nil)))))

(defn apply-flags!
  "Set or clear the flags of stored e-mails of one connection ([{:message-id :folder :flag}], :flag a
   color id or :clear). An e-mail that also names its :category is only flagged in the folder Plauna
   files that category into, or in the holding folder Plauna moved it to (:archived-folder), like the
   clean-up (:elsewhere otherwise). Returns the counts {:flagged :missing :elsewhere :failed :offline}."
  [^String id emails]
  (on-connection! id emails
                  (fn [store folder-named release!]
                    (let [category-folder-of (memoize #(structured-folder-name store %))
                          own-folder? (fn [{:keys [folder category archived-folder]}]
                                        (or (same-folder-name? folder (category-folder-of category))
                                            (and (some? archived-folder) (same-folder-name? folder archived-folder))))]
                      (tally emails release!
                             (fn [{:keys [message-id folder flag category] :as email}]
                               (if (and (some? category) (not (own-folder? email)))
                                 :elsewhere
                                 (let [^IMAPFolder source (folder-named folder)]
                                   (if-let [found (seq (find-by-message-id source message-id))]
                                     (do (set-category-flag! source found flag) :flagged)
                                     :missing)))))))))

(defn- invalid-grant-error?
  "True only when the provider explicitly rejected the refresh token (HTTP 4xx with an
   invalid_grant error), as opposed to a transient network/5xx error or a timeout."
  [e]
  (let [{:keys [status body]} (ex-data e)]
    (boolean (and status (<= 400 status 499)
                  (re-find #"invalid_grant" (str body))))))

(defonce ^:private refresh-locks (atom {}))

(defonce ^:private last-refreshes (atom {}))

(def refresh-reuse-millis
  "A token refreshed this recently is used as it is: health check, scans, retention and bulk reads each
   open their own Store, and access tokens live for an hour or so."
  60000)

(declare refresh-access-token!)

(defn refresh-access-token
  "Refresh the OAuth access token of a connection. Calls for the same connection are serialized, and
   a refresh younger than refresh-reuse-millis is reused: a provider that rotates refresh tokens and
   detects reuse would reject the second of two concurrent refreshes with invalid_grant, and Plauna
   would then delete the token and need a manual login."
  [connection-config]
  (let [id (:id connection-config)
        lock (get (swap! refresh-locks update id #(or % (Object.))) id)]
    (locking lock
      (let [last-refresh (get @last-refreshes id)]
        (when-not (and last-refresh (< (- (System/currentTimeMillis) (long last-refresh)) refresh-reuse-millis))
          (when (refresh-access-token! connection-config)
            (swap! last-refreshes assoc id (System/currentTimeMillis))))))))

(defn- refresh-access-token!
  "One refresh against the provider. Returns true when a new access token was stored."
  [connection-config]
  (let [provider (db/get-auth-provider (:auth-provider connection-config))
        token-data (db/get-oauth-tokens (:id connection-config))]
    (if (s/blank? (:refresh-token token-data))
      ;; Nothing to refresh with (never authorized, or the token was deleted after an invalid_grant):
      ;; asking the provider with a nil token would only produce a misleading 'transient error'.
      (do (t/log! :warn ["Connection" (:user connection-config) "has no stored OAuth refresh token. Log in again from the Connections page."])
          false)
      (let [result (try {:token (oauth/exchange-refresh-token-for-access-token provider (:refresh-token token-data))}
                        (catch Exception e {:error e}))]
        (cond
          (some? (:token result))
          (do (db/update-access-token (:id connection-config) (:token result))
              true)

          (invalid-grant-error? (:error result))
          (do (t/log! :info ["Refresh token was rejected by the provider (invalid_grant). Deleting the stored token; the user must log in manually again."])
              (db/delete-access-token (:id connection-config))
              false)

          :else
          ;; Transient failure (network, 5xx, timeout, or empty response): keep the refresh token and retry on the next cycle.
          (do (t/log! {:level :error :error (:error result)}
                      ["Could not refresh the access token due to a transient error. Keeping the stored refresh token to retry later."])
              false))))))

(defn monitor-folder-name [folder-name]
  (if (or (nil? folder-name) (s/blank? folder-name)) "INBOX" folder-name))

;; Public Interface

(declare restore-connection-if-needed!)

(defonce ^:private intentional-closes
  ;; Ids whose store was closed on purpose (disconnect, delete). JavaMail delivers connection events
  ;; asynchronously, so the CLOSED event of an intentional close arrives after the close call has
  ;; returned; the id stays in this set until the account is connected again.
  (atom #{}))

(defonce ^:private recoveries-in-progress (atom #{}))

(def store-close-recovery-delay-seconds
  "Grace period between an unexpected store close and the reconnect attempt, so the store has finished
   its own cleanup and a short network blip can settle."
  3)

(defn unexpected-store-close?
  "True when a CLOSED/DISCONNECTED event from store belongs to the currently registered connection
   for id and nobody asked for that close. Events from a store that has since been replaced by a
   reconnect are ignored by identity."
  [id store]
  (let [connection-data (connection-data-from-id id)]
    (boolean (and (some? connection-data)
                  (identical? store (:store connection-data))
                  (not (contains? @intentional-closes id))))))

(defn- recover-dropped-connection!
  "Schedule the same repair the periodic health check performs, but right away (after a short grace
   period) instead of waiting for the next interval. At most one recovery runs per connection."
  [id context]
  (let [[before _] (swap-vals! recoveries-in-progress conj id)]
    (when-not (contains? before id)
      (t/log! :warn ["The IMAP store of connection" id "closed unexpectedly. Reconnecting in" store-close-recovery-delay-seconds "seconds."])
      (try
        ;; The scheduler only times the grace period; the blocking reconnect runs on its own thread so
        ;; several recoveries never starve the other connections' health checks on the small pool.
        (.schedule ^ScheduledExecutorService executor-service
                   ^Runnable (fn []
                               (async/thread
                                 (try
                                   (when-let [connection-data (connection-data-from-id id)]
                                     (when-not (contains? @intentional-closes id)
                                       (restore-connection-if-needed! connection-data context)))
                                   (catch Exception e
                                     (t/log! {:level :error :error e} ["Recovering connection" id "after an unexpected store close failed."]))
                                   (finally (swap! recoveries-in-progress disj id)))))
                   (long store-close-recovery-delay-seconds) TimeUnit/SECONDS)
        (catch java.util.concurrent.RejectedExecutionException _
          ;; Shutting down: the executor is gone and so is the need to recover.
          (swap! recoveries-in-progress disj id))))))

(defn- store-connection-listener
  "React to the server dropping the store without waiting for the next health check. An unexpected
   drop surfaces as CLOSED (IMAPStore's cleanup) or DISCONNECTED; both are handled the same way."
  [id context]
  (proxy [ConnectionAdapter] []
    (disconnected [^ConnectionEvent event]
      (when (unexpected-store-close? id (.getSource event))
        (recover-dropped-connection! id context)))
    (closed [^ConnectionEvent event]
      (when (unexpected-store-close? id (.getSource event))
        (recover-dropped-connection! id context)))))

(defonce ^:private idle-executor
  ;; Shared by every connection's IdleManager, which only uses it to run its selector loop. One pool
  ;; instead of one per connect avoids leaking a thread pool on every (re)connect; daemon threads never
  ;; keep the JVM alive after the shutdown hook.
  (Executors/newCachedThreadPool
   (reify ThreadFactory
     (newThread [_ runnable]
       (doto (Thread. ^Runnable runnable "plauna-imap-idle") (.setDaemon true))))))

(defn- new-idle-manager ^IdleManager [connection-config]
  (IdleManager. (config->session connection-config) idle-executor))

(defn construct-connection-data [connection-config context]
  (let [id (:id connection-config)
        store (login connection-config)]
    (try
      (let [folder-name-to-monitor (monitor-folder-name (:folder connection-config))
            folder (open-folder-in-store store folder-name-to-monitor)
            ;; Created only once login and folder open succeeded: an IdleManager starts a selector thread
            ;; that a failed connect attempt would otherwise leak every time.
            idle-manager (new-idle-manager connection-config)
            listener (message-count-listener id folder folder-name-to-monitor context)
            connection-data (->ConnectionData connection-config store folder idle-manager (capabilities store) listener)]
        (.addConnectionListener ^Store store (store-connection-listener id context))
        ;; Registering may close a previous registration of this id (marking that close as intentional),
        ;; so only afterwards is the fresh, deliberately opened store cleared of earlier intentional closes.
        (add-to-connections connection-data)
        (swap! intentional-closes disj id)
        connection-data)
      (catch Exception e
        ;; Opening the monitored folder failed: do not leak the connected store.
        (try (.close ^Store store) (catch Exception _ nil))
        (throw e)))))

(def backfill-message-limit
  "On every (re)connect, re-read at most this many of the most recent messages from the monitored
   folder so mail delivered while the IDLE monitor was down — a dropped connection the health check
   later restores, or the container being restarted — is still saved and categorized. IMAP IDLE only
   pushes messages that arrive while it is connected, so without this a gap is lost until a manual
   folder parse. Bounded because it runs on every connect: already-saved messages are skipped (see
   plauna.application/incoming-email-workflow), so only the genuinely-missed messages do real work.
   A gap larger than this window is still recoverable with the manual folder Parse control."
  200)

(defn backfill-monitored-folder!
  "Catch up on mail missed while the monitor was disconnected by re-reading the most recent messages
   of the monitored folder over a dedicated bulk-read connection (so the live IDLE monitor is left
   undisturbed). Safe to call on every (re)connect: messages already in the database are skipped, so
   this only saves and moves the ones that were actually missed. Processing happens asynchronously."
  [^ConnectionData connection-data context]
  (let [folder-name (monitor-folder-name (-> connection-data :config :folder))]
    (try
      (t/log! :info ["Backfilling up to" backfill-message-limit "recent messages from" folder-name "to catch up on any mail missed while disconnected."])
      (app/read-emails-from-folder connection-data folder-name
                                   ;; relocate?: a stored e-mail found in the monitored folder was moved back there.
                                   {:move? true :limit backfill-message-limit :relocate? true}
                                   context)
      (catch Exception e
        (t/log! {:level :error :error e} ["Could not back-fill missed messages from" folder-name])))))

;; Learning from manual moves: the category folders of every account are scanned periodically for
;; messages that arrived since the last scan. A message the user moved there in a mail client takes
;; the folder's category. A scan over a short-lived Store is used instead of IDLE on every category
;; folder, which would need one permanently open IMAP connection per folder.

(defn category-folders
  "The folders of an account that stand for exactly one category: {folder-name {:id :name}}. A
   category's folder is its destination folder, or the default 'Categories/<Name>'. Left out are the
   monitored folder (a category whose mail is left in place there says nothing about a move) and
   folders shared by several categories (a message there cannot tell which one it means)."
  [separator categories monitored-folder]
  (let [folder-of (fn [{:keys [name destination_folder]}]
                    (if (s/blank? destination_folder)
                      (str parent-folder-name separator (s/capitalize name))
                      (s/trim destination_folder)))
        monitored (monitor-folder-name monitored-folder)]
    (into {}
          (for [[folder categories-of-folder] (group-by folder-of categories)
                :when (= 1 (count categories-of-folder))
                :when (not (same-folder-name? folder monitored))]
            [folder (select-keys (first categories-of-folder) [:id :name])]))))

(def category-folder-scan-chunk-size
  "Messages whose envelope and UID are fetched with one IMAP command during a category folder scan."
  200)

(defn- last-uid-in-folder
  "The highest UID a message of the open folder can have right now: UIDNEXT - 1, or the UID of the last
   message when the server does not report UIDNEXT. 0 for an empty folder."
  ^long [^IMAPFolder folder]
  (let [uid-next (.getUIDNext folder)]
    (cond (pos? uid-next) (dec uid-next)
          (pos? (.getMessageCount folder)) (.getUID folder (.getMessage folder (.getMessageCount folder)))
          :else 0)))

(defn- learn-from-scanned-message!
  "Run one message of a category folder through app/learn-category-from-folder!. A message that cannot
   be read is recorded as a failure of the folder and reported as :errors."
  [context connection-id ^IMAPFolder folder folder-name category flag-job! ^IMAPMessage message]
  (try
    (set-message-as-peek message)
    (app/learn-category-from-folder! context {:connection-id connection-id
                                              :folder folder
                                              :folder-name folder-name
                                              :category category
                                              :flag-job! flag-job!
                                              :message-id (message-id-of message)
                                              :read-email (fn [] {:email (message->email message) :message message})})
    (catch Exception e
      (t/log! {:level :error :error e} ["A message in the category folder" folder-name "could not be read or processed; recording it as a failure."])
      (record-monitor-failure! context connection-id folder folder-name message e)
      :errors)))

(defn scan-category-folder!
  "Handle the messages that arrived in one category folder since the previous scan. The first scan of a
   folder (or one whose UIDVALIDITY changed) only records where the folder ends now: what is already in
   it was filed before and is not treated as a move. Progress is saved after every chunk. Returns
   {:folder :learned :saved :confirmed :errors} plus :baseline or :missing."
  [^Store store connection-id ^String folder-name category {:keys [db] :as context}]
  (let [^IMAPFolder folder (.getFolder store folder-name)
        summary {:folder folder-name :learned 0 :saved 0 :confirmed 0 :errors 0}]
    (if-not (.exists folder)
      (assoc summary :missing true)
      (try
        (.open folder Folder/READ_ONLY)
        (let [uid-validity (.getUIDValidity folder)
              last-uid (last-uid-in-folder folder)
              watermark (int/fetch-category-folder-watermark db connection-id folder-name)]
          (cond
            (or (nil? watermark) (not= uid-validity (:uid-validity watermark)))
            (do (int/save-category-folder-watermark db connection-id folder-name uid-validity last-uid)
                (t/log! :info ["Watching the category folder" folder-name "for e-mails moved there from now on."])
                (assoc summary :baseline true))

            (<= last-uid (:last-uid watermark))
            summary

            :else
            (let [messages (.getMessagesByUID folder (inc (long (:last-uid watermark))) last-uid)
                  profile (doto (FetchProfile.)
                            (.add FetchProfile$Item/ENVELOPE)
                            (.add UIDFolder$FetchProfileItem/UID))
                  ;; Flag changes are collected and applied over ONE extra connection after the
                  ;; folder, not one login per e-mail the user dragged in.
                  flag-jobs (atom [])
                  flag-job! #(swap! flag-jobs conj %)
                  scanned? (volatile! false)
                  ;; In a finally: the watermark is saved per chunk, so when a later chunk fails, the
                  ;; e-mails learned before it are never scanned again - their flags must be set now.
                  ;; A failure of the flags themselves fails the scan when the scan itself went through
                  ;; (it is reported like any failed folder); otherwise the scan's own error is kept.
                  apply-collected-flags! (fn [] (when (seq @flag-jobs)
                                                  (try (apply-flags! connection-id @flag-jobs)
                                                       (catch Exception e
                                                         (if @scanned?
                                                           (throw e)
                                                           (t/log! {:level :warn :error e} ["Could not set the flags of the e-mails learned in" folder-name]))))))
                  result (try
                          (let [scanned
                          (reduce (fn [summary chunk]
                                 (let [chunk-array (into-array Message chunk)]
                                   (.fetch folder chunk-array profile)
                                   (let [result (reduce (fn [summary message]
                                                          (update summary (learn-from-scanned-message! context connection-id folder folder-name category flag-job! message) inc))
                                                        summary
                                                        chunk)]
                                     ;; Failed messages are recorded as failures, so the scan moves past them as well.
                                     (int/save-category-folder-watermark db connection-id folder-name uid-validity
                                                                         (.getUID folder ^Message (last chunk)))
                                     result)))
                               summary
                               (partition-all category-folder-scan-chunk-size (remove nil? messages)))]
                            (vreset! scanned? true)
                            scanned)
                          (finally (apply-collected-flags!)))]
              result)))
        (finally (close-folder-without-expunge! folder))))))

(defn scan-category-folders!
  "Scan every category folder of a connection over a short-lived Store (the IDLE monitor is left
   undisturbed). One folder that cannot be scanned does not stop the others. Returns the summaries."
  [^ConnectionData connection-data {:keys [db] :as context}]
  (let [config (:config connection-data)
        id (:id config)]
    (when (oauth2? config) (refresh-access-token config))
    (with-open [^Store store (login config)]
      (let [separator (folder-separator store)
            all-folders (category-folders separator (int/fetch-categories db) (:folder config))
            ;; A category may file its e-mails into the trash, but the clean-up moves every expired
            ;; e-mail of the other categories there too: the trash says nothing about a category. Only a
            ;; custom destination can be the trash (see trash-folder-name), so the folder list is only
            ;; asked for then.
            trash (when (some #(not (s/starts-with? % (str parent-folder-name separator))) (keys all-folders))
                    (trash-folder-name store))
            folders (into {} (remove (fn [[folder-name _]] (and trash (same-folder-name? folder-name trash)))) all-folders)
            summaries (mapv (fn [[folder-name category]]
                              (try (scan-category-folder! store id folder-name category context)
                                   (catch Exception e
                                     (t/log! {:level :warn :error e} ["Could not scan the category folder" folder-name "of" (:user config)])
                                     {:folder folder-name :failed true})))
                            folders)
            totals (apply merge-with + (map #(select-keys % [:learned :saved :errors]) summaries))]
        (if (some pos? (vals totals))
          (t/log! :info ["Category folder scan of" (:user config) "-" (:learned totals 0) "recategorized," (:saved totals 0) "newly saved," (:errors totals 0) "failed"])
          (t/log! :debug ["Category folder scan of" (:user config) "found no moved e-mails."]))
        summaries))))

(defonce ^:private category-folder-scans
  ;; connection id -> the ScheduledFuture of its periodic category folder scan.
  (atom {}))

(defonce ^:private category-folder-scans-running (atom #{}))

(defn category-folder-scan-running?
  "True while a category folder scan of any connection is running."
  []
  (boolean (seq @category-folder-scans-running)))

(defn- run-category-folder-scan!
  "Scan the category folders of the connection registered under id on its own thread, unless a scan
   of it is still running. Does nothing while the connection is down: the scan picks up the moves
   made meanwhile once it is back, because it continues from the saved UIDs."
  [id context]
  (let [[before _] (swap-vals! category-folder-scans-running conj id)]
    (when-not (contains? before id)
      (async/thread
        (try
          (when-let [connection-data (connection-data-from-id id)]
            (when (and (pos? (p/category-folder-scan-interval)) (connected? connection-data))
              (scan-category-folders! connection-data context)))
          (catch Exception e
            (t/log! {:level :error :error e} ["The category folder scan of connection" id "failed."]))
          (finally (swap! category-folder-scans-running disj id)))))))

(defn- cancel-category-folder-scan! [id]
  (let [[before _] (swap-vals! category-folder-scans dissoc id)]
    (when-let [^ScheduledFuture scheduled (get before id)]
      (.cancel scheduled false))))

(def category-folder-scan-initial-delay-seconds
  "Wait after connecting before the first category folder scan, so it does not compete with the
   reconnect back-fill."
  60)

(defn schedule-category-folder-scans
  "Scan the connection's category folders every category-folder-scan-interval seconds (read when the
   connection is established; 0 schedules nothing). Replaces an earlier schedule of the same id."
  [connection-data context]
  (let [id (get-in connection-data [:config :id])
        interval (p/category-folder-scan-interval)]
    (cancel-category-folder-scan! id)
    (when (pos? interval)
      (let [scheduled (.scheduleWithFixedDelay ^ScheduledExecutorService executor-service
                                               ^Runnable (fn [] (run-category-folder-scan! id context))
                                               (long category-folder-scan-initial-delay-seconds) (long interval) TimeUnit/SECONDS)
            [before _] (swap-vals! category-folder-scans assoc id scheduled)]
        (when-let [^ScheduledFuture existing (get before id)]
          (.cancel existing false))))
    connection-data))

(defn disconnect [^AutoCloseable connection-data]
  ;; Mark the close as intentional BEFORE closing: the store's CLOSED event is delivered
  ;; asynchronously and must not be mistaken for a dropped connection.
  (when-let [id (get-in connection-data [:config :id])]
    (swap! intentional-closes conj id))
  (try (.close connection-data)
       (finally (forget-disconnected-cache!))))

(defn remove-connection!
  "Close a connection's live resources (monitor, folder, store) and drop it from the runtime
   registry. Used when a connection's configuration is deleted: without this the ConnectionData
   keeps monitoring the mailbox while no longer appearing anywhere in the UI."
  [id]
  (when-let [connection-data (connection-data-from-id id)]
    (try
      (disconnect connection-data)
      (catch Exception e
        (t/log! {:level :warn :error e} ["Error while closing connection" id "before removing it from the registry."])))
    (swap! connections dissoc id)
    ;; Nothing is registered under this id any more, so the store listener ignores its CLOSED event by
    ;; itself; the marker would otherwise outlive the connection.
    (swap! intentional-closes disj id)
    (forget-disconnected-cache!)))

(defn disconnect-all
  "Close every registered connection. One connection that fails to close must not keep the others open."
  []
  (doseq [connection (vals @connections)]
    (try (disconnect connection)
         (catch Exception e
           (t/log! {:level :warn :error e} ["Error while disconnecting" (get-in connection [:config :id])])))))

(defn stop-health-checks!
  "Cancel the periodic health checks and shut down the client's executors (health checks and IDLE)."
  []
  (doseq [[_ ^ScheduledFuture scheduled] @health-checks]
    (.cancel scheduled true))
  (reset! health-checks {})
  (doseq [[_ ^ScheduledFuture scheduled] @category-folder-scans]
    (.cancel scheduled true))
  (reset! category-folder-scans {})
  (.shutdownNow ^ScheduledExecutorService executor-service)
  (.shutdownNow ^ExecutorService idle-executor))

(defn reconnect [^ConnectionData connection-data]
  (try
    (t/log! :info ["Trying to reconnect to" (-> connection-data .config :host) "as" (-> connection-data .config :user)])
    (if (connected? connection-data)
      (do
        (t/log! :info ["IMAP store is already connected for" (-> connection-data .config :user) "- leaving it open."])
        connection-data)
      (do
        (when (oauth2? (.config connection-data)) (refresh-access-token (.config connection-data)))
        (login (.config connection-data) (.store connection-data))))
    (catch AuthenticationFailedException e (t/log! :error e))))

(defn start-monitoring [connection-data _context]
  (try
    ;; Attach the listener stored in the ConnectionData record — the same instance stop-monitoring
    ;; removes. Attaching a freshly created listener here would make the removal in stop-monitoring a
    ;; no-op, so every stop/start cycle (e.g. a category move on the monitored folder) would stack one
    ;; more listener and each new email would get processed once per stacked listener.
    (.addMessageCountListener ^IMAPFolder (:folder connection-data) ^MessageCountListener (:message-count-listener connection-data))
    (t/log! :info ["Started monitoring for" (:folder (:config connection-data)) "in" (.getURLName ^Store (:store connection-data))])
    (.watch ^IdleManager (:idle-manager connection-data) ^Folder (:folder connection-data))
    (catch Exception e
      (t/log! {:level :error :error e} (.getMessage e))))
  connection-data)

(defn stop-monitoring [connection-data]
  (t/log! :info ["Removing message count listener from folder" (-> connection-data :config :folder)])
  (let [connection-id (:id (:config connection-data))
        sf ^ScheduledFuture (get @health-checks connection-id)]
    (when (some? sf) (.cancel sf true))
    (cancel-category-folder-scan! connection-id))
  (.removeMessageCountListener ^IMAPFolder (:folder connection-data) (:message-count-listener connection-data))
  connection-data)

(defn create-category-folders!
  "Creates folders for the selected categories. Checks if the connection is still intact. Does nothing, if the connection is not intact."
  [connection-data categories]
  (if (connected? connection-data)
    (do (t/log! :info ["Creating directories from category names" categories])
        (let [result (create-folders (:store connection-data) categories)]
          (t/log! {:level :info
                   :data  {:result result}}
                  "Created the directories.")))
    (t/log! :info "Could not create directories on the IMAP server: The store is not connected."))
  connection-data)

(defn restore-connection-if-needed!
  "Reconnect a dropped store, back-fill mail missed meanwhile, reopen the monitored folder and resume
   IDLE. Shared by the periodic health check and the store's connection listener; the two are
   serialized per connection so a drop is never repaired twice at once."
  [^ConnectionData connection-data context]
  ;; The lock is the Store, not the record: replacing the IdleManager (ensure-idle-manager!) creates a
  ;; new record for the same store, and the health check's closure still holds the old one.
  (locking (:store connection-data)
   (let [^Store store (:store connection-data)
        ^Folder folder (:folder connection-data)
        config (:config connection-data)
        registered (connection-data-from-id (:id config))]
    (if-not (and (some? registered) (identical? store (:store registered)))
      ;; A stale health check of a connection that was reconnected or removed meanwhile: touching the
      ;; old store would only re-open a zombie IMAP session nobody listens to.
      (t/log! :debug ["Skipping the health check of a replaced connection" (:id config)])
    (try
      (t/log! :debug ["Checking if the connection for" (:user config) "is open"])
      (let [reconnected? (if (.isConnected store)
                           (do (t/log! :debug "Store is still connected.") false)
                           (do (t/log! :warn "Connection lost. Reconnecting to email server...")
                               (reconnect connection-data)
                               (.isConnected store)))
            _ (t/log! :debug ["Checking if the folder " (:folder config) "is open"])
            reopened? (if (.isOpen folder)
                        (do (t/log! :debug "Folder is still open.") false)
                        (do (t/log! :info "Folder is closed. Opening it again.")
                            (.open folder Folder/READ_WRITE)
                            true))]
        ;; While the store was down OR the folder was closed, no IDLE push could arrive and re-opening a
        ;; folder does not replay what arrived meanwhile: back-fill in both cases.
        (when (or reconnected? reopened?)
          (backfill-monitored-folder! connection-data context))
        (t/log! :debug "Idling and waiting for messages after a health check.")
        (start-idling-for-id (:id config)))
      (catch Exception e
        (t/log! {:level :error :error e} "There was an error during health check. The connection is probably in a broken state.")))))))

(defn schedule-health-checks [^ConnectionData connection-data context]
  (let [config (:config connection-data)
        scheduled-future (.scheduleAtFixedRate ^ScheduledExecutorService executor-service
                                               #(restore-connection-if-needed! connection-data context)
                                               120 (p/client-health-check-interval) TimeUnit/SECONDS)]
    ;; Two connects for the same id can interleave (the UI and the startup retry): only the connection
    ;; that is registered right now may own the health check; a check for a replaced (closed) store
    ;; would keep re-opening a zombie IMAP session.
    (if (identical? (connection-data-from-id (:id config)) connection-data)
      (swap-new-period-check (:id config) scheduled-future)
      (do (t/log! :info ["Connection" (:id config) "was replaced while connecting; not scheduling a health check for the replaced one."])
          (.cancel ^ScheduledFuture scheduled-future true)))
    connection-data))

(defn folder-from-connection [connection-data folder-name]
  (let [^Store store (:store connection-data)]
    (open-folder-in-store store folder-name)))

(defn id-from-connection [connection-data] (get-in connection-data [:config :id]))

(defn open-folder-for-bulk-read
  "Open folder-name on a DEDICATED Store connection, separate from the monitoring connection.
   Bulk reading and the IDLE monitor therefore never share a connection or folder object, which
   avoids deadlocking the monitored folder's IDLE. Returns a handle to close with close-folder-for-bulk-read."
  [connection-data folder-name]
  (let [connection-config (:config connection-data)]
    (when (oauth2? connection-config) (refresh-access-token connection-config))
    (let [^Store store (login connection-config)]
      (try
        (let [^IMAPFolder folder (open-folder-in-store store folder-name)]
          {:store store
           :folder folder
           :message-count (.getMessageCount folder)
           :connection-id (id-from-connection connection-data)})
        (catch Exception e
          ;; Opening/counting failed - don't leak the just-opened Store.
          (try (.close store) (catch Exception _ nil))
          (throw e))))))

(defn close-folder-for-bulk-read [bulk-handle]
  (let [^Folder folder (:folder bulk-handle)
        ^Store store (:store bulk-handle)]
    (when (some? folder)
      (try (when (.isOpen folder) (.close folder false))
           (catch Exception e (t/log! {:level :error :error e} "Error closing bulk-read folder"))))
    (when (some? store)
      (try (.close store)
           (catch Exception e (t/log! {:level :error :error e} "Error closing bulk-read store"))))))

(defn received-since-message-numbers
  "The sequence numbers (ascending) of the messages of an open folder that were received on or after the
   calendar day since (IMAP SEARCH SINCE on the INTERNALDATE: the server compares whole days and ignores
   the time of day and time zone). The date is built in the JVM's own zone because the mail library
   writes it into the command in that zone - any other zone could shift it onto a neighbouring day."
  [^IMAPFolder folder ^LocalDate since]
  (let [date (Date/from (.toInstant (.atStartOfDay since (ZoneId/systemDefault))))
        found (.search folder (ReceivedDateTerm. ComparisonTerm/GE date))]
    (vec (sort (map (fn [^Message message] (.getMessageNumber message)) found)))))

(defn refetch-message-by-id
  "Re-read a single message from the IMAP server by its Message-ID and return a freshly parsed Email,
   or nil if it cannot be found on any connected account. Searches the email's recorded folder first,
   then each account's monitored folder and INBOX. Uses a dedicated bulk-read connection so the IDLE
   monitor is left undisturbed."
  [message-id]
  (let [recorded (db/email-folder message-id)
        recorded-connection (db/email-connection-id message-id)
        candidate-folders (fn [^ConnectionData cd]
                            (distinct (remove s/blank? [recorded (-> cd :config :folder) "INBOX"])))
        ;; Look in the account the e-mail is known to belong to before trying the others.
        ordered-connections (sort-by (fn [^ConnectionData cd] (if (= recorded-connection (-> cd :config :id)) 0 1))
                                     (vals @connections))]
    (some (fn [^ConnectionData cd]
            (when (connected? cd)
              (some (fn [folder-name]
                      (let [bulk (try (open-folder-for-bulk-read cd folder-name)
                                      (catch Exception e
                                        (t/log! {:level :warn :error e} ["Could not open folder" folder-name "while re-fetching" message-id])
                                        nil))]
                        (when bulk
                          (try
                            (when-let [^IMAPMessage msg (first (find-by-message-id (:folder bulk) message-id))]
                              (set-message-as-peek msg)
                              (message->email msg))
                            (finally (close-folder-for-bulk-read bulk))))))
                    (candidate-folders cd))))
          ordered-connections)))

(defmulti connect (fn [config _] (:auth-type config)))

(defmethod connect "oauth2" [connection-config context]
  (refresh-access-token connection-config)
  (try (let [connection-data (-> (construct-connection-data connection-config context)
                                 (start-monitoring context)
                                 (schedule-health-checks context)
                                 (schedule-category-folder-scans context))]
         (backfill-monitored-folder! connection-data context)
         connection-data)
       (catch AuthenticationFailedException e (t/log! :error e))))

(defmethod connect :default [connection-config context]
  (let [connection-data (-> (construct-connection-data connection-config context)
                            (start-monitoring context)
                            (schedule-health-checks context)
                            (schedule-category-folder-scans context))]
    (backfill-monitored-folder! connection-data context)
    connection-data))

(defn connection-id-for-email
  "Tries to find out the id of the connection the email belongs to. Returns nil if no active connection is found."
  [connection-data-vec email]
  (loop  [connections connection-data-vec
          result nil]
    (if (or (some? result) (nil? (seq connections)))
      result
      (let [^ConnectionData connection (first connections)
            recipients (filterv #(= :receiver (:type %)) (:participants email))
            connection-user (get-in connection [:config :user])
            match (get (filterv (fn [sender] (= (:address sender) connection-user)) recipients) 0)]
        (if (some? match) (recur (rest connections) (get-in connection [:config :id])) (recur (rest connections) nil))))))

(defrecord ImapClient []
  int/EmailClient
  (start-monitor [_ config context] (connect config context))
  (connections [_] @connections)
  (create-category-directories! [_ connection-data category-names] (create-category-folders! connection-data category-names))
  (connection-id-for-email [_ connections email] (connection-id-for-email connections email))
  (move-email-between-categories [_ connection-id message-id old-category new-category context] (move-messages-by-id-between-category-folders connection-id message-id old-category new-category context))
  (move-email-to-category [_ connection-id message original-folder category] (move-message connection-id message original-folder category))
  (move-emails-by-id [_ connection-id moves] (move-emails-by-id! connection-id moves))
  (apply-flags [_ connection-id emails] (apply-flags! connection-id emails))
  (email-in-folder? [_ connection-id folder-name message-id] (email-in-folder? connection-id folder-name message-id))
  (prefetch-message-identities [_ folder from to]
    ;; One FETCH for a whole range of envelopes, so the per-message identity lookups that follow are
    ;; answered from the cache. Best effort: a range the server cannot serve is simply read one by one.
    (try
      (let [^IMAPFolder folder folder
            messages (.getMessages folder (int (min from to)) (int (max from to)))
            profile (doto (FetchProfile.) (.add FetchProfile$Item/ENVELOPE))]
        (.fetch folder messages profile)
        (count messages))
      (catch Exception e
        (t/log! :debug ["Could not prefetch envelopes" from "-" to ":" (.getMessage e)])
        0)))
  (message-numbers-since [_ folder since] (received-since-message-numbers folder since))
  (current-folder-name [_ folder] (.getFullName ^Folder folder))
  (open-folder-for-bulk-read [_ connection-data folder-name] (open-folder-for-bulk-read connection-data folder-name))
  (close-folder-for-bulk-read [_ bulk-handle] (close-folder-for-bulk-read bulk-handle))
  (nth-email-from-folder [_ n folder]
    (let [message (.getMessage ^IMAPFolder folder n)]
      (set-message-as-peek message)
      (t/log! :debug ["Reading message number" n "from" (.getName ^IMAPFolder folder)])
      {:email (message->email message)
       :message message}))
  (nth-message-id-from-folder [_ n folder]
    ;; Only the envelope (or, as a fallback, the header block) is loaded, not the body, so this stays
    ;; cheap for known messages.
    (let [^IMAPMessage message (.getMessage ^IMAPFolder folder n)]
      (set-message-as-peek message)
      (message-id-of message)))
  (nth-message-identity-from-folder [_ n folder]
    (let [^IMAPMessage message (.getMessage ^IMAPFolder folder n)
          attempt (fn [f] (try (f) (catch Exception _ nil)))]
      (set-message-as-peek message)
      {:uid (attempt #(.getUID ^IMAPFolder folder message))
       :uid-validity (attempt #(.getUIDValidity ^IMAPFolder folder))
       :message-id (attempt #(message-id-of message))
       :subject (attempt #(try (.getSubject message)
                               (catch MessagingException _ (decode-header-text (raw-header message "Subject")))))}))
  (email-by-uid-from-folder [_ uid folder]
    (when-let [^IMAPMessage message (.getMessageByUID ^IMAPFolder folder (long uid))]
      (set-message-as-peek message)
      (t/log! :debug ["Reading message with UID" uid "from" (.getName ^IMAPFolder folder)])
      {:email (message->email message)
       :message message
       :uid-validity (try (.getUIDValidity ^IMAPFolder folder) (catch Exception _ nil))})))
