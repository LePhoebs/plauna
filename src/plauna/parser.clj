(ns plauna.parser
  (:require
   [plauna.core.email :refer [construct-email] :as core-email]
   [plauna.core.events :as events]
   [plauna.messaging :as messaging]
   [clojure.string :as st]
   [clojure.java.io :refer [input-stream copy]]
   [clojure.core.async :refer [chan sub] :as async]
   [taoensso.telemere :as t])
  (:gen-class)
  (:import
   (java.io InputStream Reader)
   (org.apache.james.mime4j.stream MimeConfig$Builder Field)
   (org.apache.james.mime4j.message MessageImpl MultipartImpl DefaultMessageBuilder BodyPart)
   (org.apache.james.mime4j.dom Message Header TextBody BinaryBody Multipart)
   (org.apache.james.mime4j.dom.address Group Mailbox)))

(set! *warn-on-reflection* true)

(defn stream->bytes [is]
  (let [baos (java.io.ByteArrayOutputStream.)]
    (copy is baos)
    (.toByteArray baos)))

(defn uuid [^String name] (str (java.util.UUID/nameUUIDFromBytes (.getBytes name java.nio.charset.StandardCharsets/UTF_8))))

(defn parse-participants [message-id type mailbox]
  (cond (instance? Mailbox mailbox)
        {:name (.getName ^Mailbox mailbox)
         :address (.getAddress ^Mailbox mailbox)
         :contact-key (uuid (str (.getName ^Mailbox mailbox) (.getAddress ^Mailbox mailbox)))
         :message-id message-id
         :type type}
        (instance? Group mailbox) (map (fn [inner-mailbox] (parse-participants message-id type inner-mailbox)) (.getMailboxes ^Group mailbox))
        :else (do (t/log! :error ["Wrong type of mailbox for participants" (class mailbox)])
                  {:name "n/a" :address "n/a" :contact-key nil :message-id message-id :type type})))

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

(defn decode-body [^BinaryBody body]
  ;; A text part the parser kept as binary: decode it like any text part without a usable charset
  ;; (UTF-8 when valid, else Windows-1252; see core-email/decode-text). Fall back to empty on any failure.
  (try (core-email/decode-text (stream->bytes (.getInputStream body)) nil)
       (catch Exception e (t/log! {:level :error :error e} (.getMessage e)) "")))

(defn reader->string [^Reader reader]
  (with-open [r reader] (slurp r)))

(defmulti parse-body-content (fn [body] (type body)))

(defmethod parse-body-content TextBody [^TextBody text-body]
  ;; Decode the bytes ourselves instead of using getReader: mime4j reads a part without a charset as
  ;; US-ASCII and turns every umlaut into a replacement character (see core-email/decode-text).
  (core-email/decode-text (stream->bytes (.getInputStream text-body)) (.getMimeCharset text-body)))

(defmethod parse-body-content BinaryBody [^BinaryBody binary-body] (decode-body binary-body))

(defmulti parse-body (fn [_ _ message] (type message)))

(defmethod parse-body MessageImpl [message-id bodies ^Message message]
  (let [body (.getBody message)]
    (if (instance? MultipartImpl body)
      (parse-body message-id bodies body)
      (conj bodies
            {:mime-type (.getMimeType message)
             :charset (.getCharset message)
             :message-id message-id
             :transfer-encoding (.getContentTransferEncoding message)
             :content (when (core-email/text-content? (.getMimeType message)) (parse-body-content body))
             :content-disposition (.getDispositionType message)
             :filename (.getFilename message)}))))

(defmethod parse-body MultipartImpl [message-id bodies ^Multipart message]
  (let [body-parts (.getBodyParts message)
        results (conj bodies (mapv #(parse-body message-id bodies %) body-parts))]
    results))

(defn- as-embedded-part
  "A part of a message attached to the e-mail (message/rfc822, e.g. a forwarded .eml): it belongs to
   that attachment, so it is marked as one and never chosen as the e-mail's own text."
  [part]
  (assoc part :content-disposition "attachment"))

(defmethod parse-body BodyPart [message-id bodies ^BodyPart body-part]
  (let [body (.getBody body-part)]
    (cond
      (instance? MessageImpl body)
      (conj bodies (mapv as-embedded-part (flatten (parse-body message-id [] body))))

      (instance? MultipartImpl body)
      (parse-body message-id bodies body)

      :else
      (conj bodies
            {:mime-type (.getMimeType body-part)
             :charset (.getCharset body-part)
             :message-id message-id
             :transfer-encoding (.getContentTransferEncoding body-part)
             :content (when (core-email/text-content? (.getMimeType body-part)) (parse-body-content (.getBody body-part)))
             :content-disposition (.getDispositionType body-part)
             :filename (.getFilename body-part)}))))

(defn parse-date [^MessageImpl message]
  (let [date (.getDate message)]
    (if (nil? date)
      nil
      (quot (.getTime date) 1000))))

(defn parse-headers [^MessageImpl message]
  (t/log! :debug "Parsing headers.")
  (let [in-reply-to-field ^Field (.getField ^Header (.getHeader message) "In-Reply-To")]
    {:message-id (message-id message)
     :in-reply-to (if (some? in-reply-to-field) (.getBody in-reply-to-field) nil)
     :subject (.getSubject message)
     :date (parse-date message)
     :mime-type (.getMimeType message)}))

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
        ;; As for IMAP (see plauna.client/create-participants): :sender is the Sender header, else the
        ;; first From address; :from every From address.
        envelope-sender (or (.getSender message) (first (.getFrom message)))
        senders (concat (when envelope-sender [(parse-participants (message-id message) :sender envelope-sender)])
                        (flatten (map (partial parse-participants (message-id message) :from) (.getFrom message))))
        receivers (flatten (map (partial parse-participants (message-id message) :receiver) (.getTo message)))
        cc (flatten (map (partial parse-participants (message-id message) :cc) (.getCc message)))
        bcc (flatten (map (partial parse-participants (message-id message) :bcc) (.getBcc message)))
        participants (concat senders receivers cc bcc)]
    (construct-email headers (flatten (parse-body (:message-id headers) [] message)) participants)))

(defn with-message-id? [parsed-email]
  (let [message-id (get-in parsed-email [:header :message-id])]
    (if (or (nil? message-id) (empty? message-id))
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
