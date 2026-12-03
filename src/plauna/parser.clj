(ns plauna.parser
  (:require
   [plauna.core.email :refer [construct-email] :as core-email]
   [plauna.core.events :as events]
   [plauna.messaging :as messaging]
   [clojure.string :as st]
   [clojure.java.io :refer [input-stream]]
   [clojure.core.async :refer [chan sub] :as async]
   [taoensso.telemere :as t])
  (:import
   (java.io InputStream)
   (org.apache.james.mime4j.stream MimeConfig$Builder)
   (org.apache.james.mime4j.message BodyPart DefaultMessageBuilder)
   (org.apache.james.mime4j.dom Entity Message Header TextBody SingleBody Multipart)
   (org.apache.james.mime4j.dom.address Group Mailbox)))

(set! *warn-on-reflection* true)

(defn parse-participants
  "The participants an address stands for: one for a mailbox, one per mailbox of a group."
  [message-id type address]
  (if (instance? Mailbox address)
    [{:name (.getName ^Mailbox address)
      :address (.getAddress ^Mailbox address)
      :contact-key (core-email/contact-key (.getName ^Mailbox address) (.getAddress ^Mailbox address))
      :message-id message-id
      :type type}]
    (mapcat #(parse-participants message-id type %) (.getMailboxes ^Group address))))

(defn message-id
  "The Message-ID of a parsed mbox message, or a stable synthetic one when the header is missing. A
   fragment without Message-ID, Date, From and Subject is not a message: it gets nil and is dropped
   (see with-message-id?)."
  [^Message message]
  (let [message-id (.getMessageId message)]
    (if (not (st/blank? message-id))
      (core-email/storable-message-id (st/trim message-id))
      (let [date (.getDate message)
            from (first (.getFrom message))
            subject (.getSubject message)]
        (when (or date from (not (st/blank? subject)))
          (core-email/synthetic-message-id (when date (quot (.getTime date) 1000))
                                           (when from (.getAddress ^Mailbox from))
                                           subject))))))

(defn- part-text
  "The text of a single part's body. The bytes are decoded here instead of with getReader: mime4j reads
   a part without a charset as US-ASCII and turns every umlaut into a replacement character (see
   core-email/decode-text). A text part the parser kept as binary is decoded like one without a usable
   charset, and yields an empty text when that fails."
  [^SingleBody body]
  (if (instance? TextBody body)
    (core-email/decode-text (.readAllBytes (.getInputStream body)) (.getMimeCharset ^TextBody body))
    (try (core-email/decode-text (.readAllBytes (.getInputStream body)) nil)
         (catch Exception e (t/log! {:level :error :error e} (.getMessage e)) ""))))

(defn- entity-part
  "The stored form of a single message or body part."
  [message-id ^Entity entity]
  {:mime-type (.getMimeType entity)
   :charset (.getCharset entity)
   :message-id message-id
   :transfer-encoding (.getContentTransferEncoding entity)
   :content (when (core-email/text-content? (.getMimeType entity)) (part-text (.getBody entity)))
   :content-disposition (.getDispositionType entity)
   :filename (.getFilename entity)})

(defn- as-embedded-part
  "A part of a message attached to the e-mail (message/rfc822, e.g. a forwarded .eml): it belongs to
   that attachment, so it is marked as one and never chosen as the e-mail's own text."
  [part]
  (assoc part :content-disposition "attachment"))

(defn- body-parts
  "The parts of a message, multipart or body part in order, as one flat seq."
  [message-id entity]
  (if (instance? Multipart entity)
    (mapcat #(body-parts message-id %) (.getBodyParts ^Multipart entity))
    (let [body (.getBody ^Entity entity)]
      (cond
        (instance? Multipart body) (body-parts message-id body)
        (and (instance? BodyPart entity) (instance? Message body)) (map as-embedded-part (body-parts message-id body))
        :else [(entity-part message-id entity)]))))

(defn parse-headers [^Message message]
  {:message-id (message-id message)
   :in-reply-to (some-> (.getField ^Header (.getHeader message) "In-Reply-To") (.getBody))
   :subject (.getSubject message)
   :date (some-> (.getDate message) (.getTime) (quot 1000))
   :mime-type (.getMimeType message)})

(defn parse-email [^InputStream is]
  (t/log! :debug "Parsing new email from input stream")
  (let [mime-config (-> (MimeConfig$Builder.)
                        (.setMaxLineLen -1)
                        (.setMaxHeaderLen -1)
                        (.setMaxHeaderCount -1)
                        (.build))
        message-builder (let [builder (DefaultMessageBuilder.)]
                          (.setMimeEntityConfig builder mime-config) builder)
        message (.parseMessage message-builder is)
        headers (parse-headers message)
        id (:message-id headers)
        participants-of (fn [type addresses] (mapcat #(parse-participants id type %) addresses))
        ;; As for IMAP (see plauna.client/create-participants): :sender is the Sender header, else the
        ;; first From address; :from every From address.
        envelope-sender (or (.getSender message) (first (.getFrom message)))
        participants (concat (when envelope-sender (parse-participants id :sender envelope-sender))
                             (participants-of :from (.getFrom message))
                             (participants-of :receiver (.getTo message))
                             (participants-of :cc (.getCc message))
                             (participants-of :bcc (.getBcc message)))]
    (construct-email headers (body-parts id message) participants)))

(defn with-message-id? [parsed-email]
  (let [message-id (get-in parsed-email [:header :message-id])]
    (if (empty? message-id)
      (do (t/log! {:level :error} ["Dropping parsed-email with headers" (into {} (:header parsed-email)) "Reason: message-id is empty"])
          false)
      true)))

(defn parsed-email-event [original-event parsed-email]
  (if (true? (:enrich (:options original-event)))
    (events/create-event :parsed-enrichable-email parsed-email nil original-event)
    (events/create-event :parsed-email parsed-email nil original-event)))

(defn discarded-email-event
  "Published for a :received-email that produced no e-mail (unparseable, or without any identity), so a
   producer waiting on the outcome of every message it sent (see messaging/channel-limiter) is not left
   waiting forever."
  [original-event reason]
  (events/create-event :discarded-email {:reason reason} nil original-event))

(defn- parse-or-discard
  "[original-event parsed-email-or-nil]; a parse failure is logged and yields nil instead of killing
   the pipeline's item."
  [[original-event payload]]
  [original-event
   (try (parse-email (input-stream payload))
        (catch Exception e
          (t/log! {:level :error :error e} ["Could not parse a received e-mail; it is discarded:" (.getMessage e)])
          nil))])

(defn parser-event-loop
  "Listens to :received-email.

  Options:
  :enrich - boolean

  If :enrich is true, emits a :parsed-enrichable-email event. Otherwise emits a :parsed-email event.
  A message that cannot be parsed, or has no Message-ID and nothing to derive one from, is answered
  with a :discarded-email event instead."
  [publisher events-channel]
  (let [local-channel (chan 256)]
    (sub publisher :received-email local-channel)
    (async/pipeline 4
                    events-channel
                    (map (fn [event]
                           (if (messaging/barrier-event? event)
                             ;; Passed on in order, behind every e-mail received before it (see messaging/barrier!).
                             (assoc event :type :parsed-enrichable-email)
                             (let [[original-event parsed-email] (parse-or-discard [event (:payload event)])]
                               (cond
                                 (nil? parsed-email) (discarded-email-event original-event :unparseable)
                                 (with-message-id? parsed-email) (parsed-email-event original-event parsed-email)
                                 :else (discarded-email-event original-event :no-message-id))))))
                    local-channel
                    true
                    (fn [^Throwable th]
                      (t/log! {:level :error :error th} (.getMessage th))
                      (.printStackTrace th)))))
