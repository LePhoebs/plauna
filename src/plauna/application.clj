(ns plauna.application
  (:require [plauna.interfaces :as int]
            [plauna.i18n :as i18n]
            [taoensso.telemere :as t]
            [clojure.core.async :as async]
            [clojure.string :as str]
            [plauna.core.email :as core-email]
            [plauna.core.flags :as flags]
            [plauna.preferences :as preferences]
            [plauna.util.page :as page]
            [plauna.util.sql :as sql]
            [cheshire.core :as json])
  (:import (jakarta.mail Folder)))

(def ^:private like-contains
  "See plauna.util.sql/like-contains: the same escaping the database layer uses for its own LIKE scans."
  sql/like-contains)

(def ^:private default-fulltext-min-token-length 3)

(def ^:private innodb-default-stopwords
  "The built-in InnoDB stopword list. Falling back to LIKE for these words preserves the literal
   search semantics even though MATCH cannot return them. A server with stopwords disabled may do
   a little extra work for these uncommon searches, but never returns an incorrect empty result."
  #{"a" "about" "an" "are" "as" "at" "be" "by" "com" "de" "en" "for" "from"
    "how" "i" "in" "is" "it" "la" "of" "on" "or" "that" "the" "this" "to" "was"
    "what" "when" "where" "who" "will" "with" "und" "www"})

(defn- search-units
  "Parse a user query into quoted phrases and unquoted tokens, each with the text as typed (:text) and
   its indexable words. Boolean-mode operators are not passed through: search input is always treated
   as text, never as MariaDB query syntax."
  [search-text]
  (keep (fn [[_ phrase unquoted]]
          (let [text (or phrase unquoted)
                words (re-seq #"[\p{L}\p{N}_]+" text)]
            (when-not (str/blank? text)
              {:type (if phrase :phrase :word) :text (str/trim text) :words words})))
        (re-seq #"\"([^\"]+)\"|(\S+)" search-text)))

(defn- fulltext-search-plan
  "Translate plain user input into a safe MariaDB boolean query plus LIKE fallbacks. Unquoted words
   are required prefix matches; quoted text is a required phrase. A phrase or token with a word InnoDB
   does not index (too short, a stopword) is searched with LIKE instead - as typed, punctuation
   included, so \"Nr. 5\" or e-mail still find the text that contains them."
  [search-text min-token-length]
  (reduce (fn [plan {:keys [type text words]}]
            (if (and (seq words)
                     (every? #(and (>= (count %) min-token-length)
                                   (not (contains? innodb-default-stopwords (str/lower-case %))))
                             words))
              (update plan :boolean-parts into
                      (if (= :phrase type)
                        [(str "+\"" (str/join " " words) "\"")]
                        (map #(str "+" % "*") words)))
              (update plan :like-terms conj text)))
          {:boolean-parts [] :like-terms []}
          (search-units search-text)))

(defn- maria-fulltext-condition
  [search-text min-token-length]
  (let [{:keys [boolean-parts like-terms]} (fulltext-search-plan search-text min-token-length)
        conditions (concat
                    (when (seq boolean-parts)
                      [[:raw ["MATCH(bodies.content) AGAINST ("
                               [:lift (str/join " " boolean-parts)]
                               " IN BOOLEAN MODE)"]]])
                    (map #(like-contains :bodies.content %) like-terms))]
    (cond
      ;; Input containing only punctuation has no FULLTEXT token. Keep literal substring semantics
      ;; for that edge case instead of accidentally turning a non-blank search into no condition.
      (empty? conditions) (like-contains :bodies.content search-text)
      (= 1 (count conditions)) (first conditions)
      :else (into [:and] conditions))))

(defn- filter->where
  "The list's views: every e-mail, those with category and language (\"enriched-only\"), those
   without a category, and those whose category the model assigned and nobody confirmed yet - an
   explicit choice is stored with a confidence of 1.0."
  [filter]
  (cond
    (= filter "enriched-only") [:and [:<> :metadata.category nil] [:<> :metadata.language nil]]
    (= filter "without-category") [:= :metadata.category nil]
    (= filter "model-assigned") [:and [:<> :metadata.category nil] [:< :metadata.category-confidence 1.0]]
    :else nil))

(defn- related-message->where
  "Build a semi-join from headers to a related table. With an active date filter, use a correlated
   EXISTS so the optimizer can start with the indexed headers.date range and only probe related rows
   for those headers. Without a date filter, retain the non-correlated IN form, which resolves the
   related message ids once instead of probing the related table for every header in the mailbox."
  [table message-id-column related-condition date-filter-active?]
  (if date-filter-active?
    [:exists {:select [message-id-column]
              :from [table]
              :where [:and
                      [:= message-id-column :headers.message-id]
                      related-condition]}]
    [:in :headers.message-id
     {:select [message-id-column]
      :from [table]
      :where related-condition}]))

(def max-inlined-search-ids
  "Up to this many body-search matches are inlined as an IN list instead of repeating the LIKE subquery.
   Well below SQLite's default bind-variable limit (32766), and a bigger result set means the search is
   not selective anyway."
  5000)

(defn- literal-search-text
  "The text the substring search (SQLite) looks for: the input without its double quotes, which mark a
   phrase - the substring search treats all input as one phrase anyway, and a literal quote would make
   \"invoice\" find nothing."
  [search-text]
  (some-> search-text (str/replace "\"" "") str/trim))

(defn- resolve-search-ids
  "SQLite only: resolve the message ids whose body contains search-text so the page and count can share
   them instead of each scanning bodies with LIKE. date-where (nil without a date filter) restricts the
   scan to the e-mails of the date range up front. nil when unavailable (the caller keeps the subquery)."
  [db db-type search-text date-where]
  (when (= :sqlite db-type)
    (try (int/fetch-content-match-ids db (literal-search-text search-text) date-where)
         (catch Exception e
           (t/log! {:level :warn :error e} "Could not pre-resolve the body search; using the subquery instead.")
           nil))))

(defn- content->where
  "Build a where-clause matching e-mails whose body content contains search-text. A blank/nil
   search-text adds no filter. When a date filter is active, correlated? selects a date-first EXISTS
   plan; otherwise the matching message ids are resolved once with a non-correlated IN subquery.
   MariaDB uses its FULLTEXT index; SQLite retains the literal substring search and, when the ids were
   resolved up front (resolved-ids, see resolve-search-ids), inlines them."
  [search-text correlated? fulltext-min-token-length resolved-ids]
  (when-not (str/blank? (literal-search-text search-text))
    (cond
      fulltext-min-token-length
      (related-message->where :bodies :bodies.message-id
                              (maria-fulltext-condition search-text fulltext-min-token-length)
                              correlated?)

      (and (some? resolved-ids) (empty? resolved-ids))
      [:= 1 0]

      (and (some? resolved-ids) (<= (count resolved-ids) max-inlined-search-ids))
      [:in :headers.message-id (vec resolved-ids)]

      ;; Too many ids for bind variables: pass them as ONE JSON array parameter instead of repeating the
      ;; LIKE scan over every body in the list, count and category statements (SQLite's json_each).
      (some? resolved-ids)
      [:in :headers.message-id {:select [:value] :from [[[:json_each (json/generate-string (vec resolved-ids))]]]}]

      :else
      (related-message->where :bodies :bodies.message-id
                              (like-contains :bodies.content (literal-search-text search-text))
                              correlated?))))

(defn- contact-keys->where
  "Build a where-clause for e-mails with a participant of one of participant-types (e.g.
   [\"sender\" \":sender\"] — legacy rows may store the type with a leading colon, see the defensive
   strip in core.email/construct-participants). selection is {:include [...]} to match only those
   contact-keys, or {:exclude [...]} to hide the e-mails that involve one of those contact-keys (the
   checklist UI starts with whichever list is shorter — see email-filters.js — so a mailbox
   with hundreds of senders never has to send hundreds of query parameters just to exclude a few).
   Exclusion is a NOT over the excluded participants, not a semi-join over the remaining ones: an
   e-mail with no participant of the type at all (the user was only in Cc, or the sender could not be
   parsed) is shown while the filter is untouched and must not vanish because ONE named sender was
   unchecked - the same rule subject-values->where applies to missing subjects.
   Both empty adds no filter, same as every other filter field's 'blank means unfiltered' convention.
   :none? is the explicit empty selection and therefore matches no rows."
  [participant-types {:keys [include exclude none?]} correlated?]
  (cond
    none? [:= 1 0]

    (seq include)
    (related-message->where :communications :communications.message-id
                            [:and
                             [:in :communications.type participant-types]
                             [:in :communications.contact-key include]]
                            correlated?)

    (seq exclude)
    [:not (related-message->where :communications :communications.message-id
                                  [:and
                                   [:in :communications.type participant-types]
                                   [:in :communications.contact-key exclude]]
                                  correlated?)]

    :else nil))

(defn- sender-keys->where [selection correlated?]
  ;; "from" too: the From filter finds an e-mail by its From address and by its sender (the Sender
  ;; header, the only one stored for e-mails saved before both were kept).
  (contact-keys->where ["sender" ":sender" "from"] selection correlated?))

(defn- recipient-keys->where [selection correlated?]
  (contact-keys->where ["receiver" ":receiver"] selection correlated?))

(defn- subject-values->where
  "selection is {:include [...]} to match only those subjects, or {:exclude [...]} to match every
   subject EXCEPT those (see contact-keys->where for why). Both empty adds no filter.
   Exclusion must keep NULL-subject rows explicitly: NOT IN is UNKNOWN for NULL, so unchecking one
   named subject would otherwise also hide every email with a missing subject, even though missing
   subjects never appear in the checklist."
  [{:keys [include exclude none?]}]
  (cond
    none? [:= 1 0]
    (seq include) [:in :headers.subject include]
    (seq exclude) [:or [:not-in :headers.subject exclude] [:is :headers.subject nil]]
    :else nil))

(defn- date-string->epoch-seconds
  "Convert a 'YYYY-MM-DD' string to a unix timestamp at the start of that day in the configured zone,
   or the start of the following day when next-day? is true (used for an inclusive upper bound)."
  [date-str next-day? zone-id]
  (let [^java.time.LocalDate base (java.time.LocalDate/parse date-str)
        ^java.time.LocalDate day (if next-day? (.plusDays base 1) base)]
    (.toEpochSecond (.atStartOfDay day zone-id))))

(defn- date-bound
  "The epoch-second bound for one date field, or nil when the field is blank OR not a valid ISO date
   (a hand-edited URL or a browser without a native date input): a malformed bound is ignored like an
   empty one instead of failing the whole e-mail list."
  [date-str next-day? zone-id]
  (when-not (str/blank? date-str)
    (try (date-string->epoch-seconds (str/trim date-str) next-day? zone-id)
         (catch java.time.format.DateTimeParseException _
           (t/log! :debug ["Ignoring an unparseable date filter value:" date-str])
           nil))))

(defn- date->where
  "Build a where-clause filtering headers.date (stored as unix seconds) between the given dates.
   Either bound may be blank/nil. The upper bound is inclusive of the whole 'to' day. Uses the fully
   qualified column (rather than relying on database.clj's key-lookup postwalk, which only runs for
   the main e-mail-list query) so this fragment can also be reused directly in the checklist filters'
   scoped distinct-value queries — see other-filters-where."
  [date-from date-to zone-id]
  (let [from (date-bound date-from false zone-id)
        to (date-bound date-to true zone-id)]
    (cond
      (and from to) [:and [:>= :headers.date from] [:< :headers.date to]]
      from [:>= :headers.date from]
      to [:< :headers.date to]
      :else nil)))

(defn- combine-wheres
  "AND together the active where-clauses; nil (no filter at all) when none are active."
  [wheres]
  (let [active (remove nil? wheres)]
    (cond (empty? active) nil
          (= 1 (count active)) (first active)
          :else (into [:and] active))))

(def uncategorized-token
  "Sentinel value for the 'n/a' checkbox in the category filter, distinguishing 'no category was
   selected at all' (an absent/blank category-ids param) from 'the uncategorized bucket was selected'."
  "n-a")

(defn- category-tokens->numeric-ids
  "Parse every token except uncategorized-token as a category id; non-numeric tokens are dropped."
  [tokens]
  (keep (fn [token] (when (not= uncategorized-token token) (try (Integer/parseInt token) (catch NumberFormatException _ nil))))
        tokens))

(defn- category-ids->where
  "Build a where-clause for the category checklist. uncategorized-token stands for 'no category'
   (metadata.category IS NULL).
   - selection's :include matches only those categories.
   - selection's :exclude matches every category EXCEPT those (the checklist UI submits whichever
     list is shorter — see emails.html's submitFilterForm — so this only kicks in once more than
     half the checkboxes are checked, keeping the query string short either way).
   Both empty adds no filter, same as every other filter field's 'blank means unfiltered' convention
   (also how an Excel column filter behaves before you touch it: nothing unchecked yet). :none? is
   the explicit empty selection and therefore matches no rows."
  [{:keys [include exclude none?]}]
  (let [include-uncategorized? (contains? (set include) uncategorized-token)
        include-ids (vec (category-tokens->numeric-ids include))
        exclude-uncategorized? (contains? (set exclude) uncategorized-token)
        exclude-ids (vec (category-tokens->numeric-ids exclude))]
    ;; The branches test the PARSED selection: a list made only of unknown tokens (a hand-crafted URL)
    ;; must never render `IN ()`, which is a syntax error on MariaDB.
    (cond
      none? [:= 1 0]

      ;; Only unknown categories were selected: nothing can match them.
      (and (seq include) (not include-uncategorized?) (empty? include-ids)) [:= 1 0]

      (or include-uncategorized? (seq include-ids))
      (cond
        (and include-uncategorized? (seq include-ids)) [:or [:in :metadata.category include-ids] [:= :metadata.category nil]]
        include-uncategorized? [:= :metadata.category nil]
        :else [:in :metadata.category include-ids])

      (or exclude-uncategorized? (seq exclude-ids))
      (cond
        ;; Excluding "n/a" too: a real, non-excluded category is required.
        (and exclude-uncategorized? (seq exclude-ids)) [:and [:<> :metadata.category nil] [:not-in :metadata.category exclude-ids]]
        exclude-uncategorized? [:<> :metadata.category nil]
        ;; "n/a" is not excluded, so an uncategorized e-mail still passes alongside any non-excluded category.
        :else [:or [:not-in :metadata.category exclude-ids] [:= :metadata.category nil]])

      :else nil)))

(defn- batch->where
  "Restrict the list to the e-mails newly saved by one folder parse run (see read-emails-from-folder's
   :batch-id). Fully qualified column names: the :message-id shorthand is rewritten to headers.message_id
   by the database layer, which would break inside this subquery."
  [batch-id]
  (when-not (str/blank? batch-id)
    [:in :headers.message-id {:select [:parse-batch-emails.message-id]
                              :from [:parse-batch-emails]
                              :where [:= :parse-batch-emails.batch-id batch-id]}]))

(def ^:private suggestion-sender-types
  "The participant types that count as an e-mail's sender for the suggestion filter (see
   sender-keys->where: legacy rows may store the type with a leading colon)."
  ["sender" ":sender" "from"])

(def suggestion-methods
  "How the suggestion filter finds e-mails that may belong into a category: \"sender\" - a sender
   address that already has e-mails in the category; \"domain\" - the same for the sender's domain;
   \"model\" - the stored model score for the category (see the category_scores table) reaches the
   minimum probability."
  #{"sender" "domain" "model"})

(def default-suggestion-min-percent 50)

(defn suggestion-parameters
  "The suggestion filter's parameters, cleaned: {:category-id :method :min-percent}, or nil when it is
   off (no or an invalid category id). An unknown method falls back to \"sender\"; the minimum
   probability of the model method is a whole percentage from 1 to 99 (default 50)."
  [parameters]
  (when-let [category-id (some-> (:suggest-category parameters) str str/trim parse-long)]
    (let [min-percent (some-> (:suggest-min parameters) str str/trim parse-long)]
      {:category-id category-id
       :method (if (contains? suggestion-methods (:suggest-by parameters)) (:suggest-by parameters) "sender")
       :min-percent (if (and min-percent (<= 1 min-percent 99)) min-percent default-suggestion-min-percent)})))

(defn- suggestion-score
  "The stored model score of the current e-mail (headers.message_id) for category-id, as a subquery to
   sort by. The id is inlined, not bound: the list's count query drops the ORDER BY clause (see
   db/convert-to-count) but would keep a bound parameter of it. It is a parsed number, so inlining is
   safe."
  [category-id]
  {:select [:suggest-score.confidence]
   :from [[:category-scores :suggest-score]]
   :where [:and [:= :suggest-score.message-id :headers.message-id] [:= :suggest-score.category-id [:inline (long category-id)]]]})

(defn- suggestion->where
  "E-mails that are NOT in the suggestion's category but whose sender address (method \"sender\") or
   sender domain (\"domain\") also occurs on an e-mail that is. Addresses are compared ignoring case,
   and by address rather than contact key: a contact key includes the display name, so the same
   address with another name would not match. Fully qualified, aliased names only - the database
   layer rewrites bare keys like :message-id or :category (see db/key-lookup)."
  [{:keys [category-id method min-percent]}]
  (cond
    (nil? category-id) nil

    (= method "model")
    [:and
     [:or [:= :metadata.category nil] [:<> :metadata.category category-id]]
     [:in :headers.message-id {:select [:suggest-scores.message-id]
                               :from [[:category-scores :suggest-scores]]
                               :where [:and [:= :suggest-scores.category-id category-id]
                                       [:>= :suggest-scores.confidence (/ (double min-percent) 100.0)]]}]]

    :else
    (let [address-key (fn [column]
                        (if (= method "domain")
                          [:substr [:lower column] [:+ [:instr column "@"] 1]]
                          [:lower column]))
          category-senders {:select-distinct [[(address-key :suggest-contacts-in.address) :suggest-address]]
                            :from [[:communications :suggest-comms-in]]
                            :join [[:contacts :suggest-contacts-in] [:= :suggest-contacts-in.contact-key :suggest-comms-in.contact-key]
                                   [:metadata :suggest-metadata-in] [:= :suggest-metadata-in.message-id :suggest-comms-in.message-id]]
                            :where [:and
                                    [:in :suggest-comms-in.type suggestion-sender-types]
                                    [:= :suggest-metadata-in.category category-id]
                                    [:like :suggest-contacts-in.address "%@%"]]}]
      [:and
       [:or [:= :metadata.category nil] [:<> :metadata.category category-id]]
       [:in :headers.message-id {:select [:suggest-comms.message-id]
                                 :from [[:communications :suggest-comms]]
                                 :join [[:contacts :suggest-contacts] [:= :suggest-contacts.contact-key :suggest-comms.contact-key]]
                                 :where [:and
                                         [:in :suggest-comms.type suggestion-sender-types]
                                         [:in (address-key :suggest-contacts.address) category-senders]]}]])))

(defn- suggestion-filter-label
  "Chip text for an active suggestion filter."
  [categories {:keys [category-id method min-percent]}]
  (let [category-name (or (:name (first (filter #(= category-id (:id %)) categories))) (str category-id))]
    (case method
      "domain" (i18n/t :list.suggested-domain [category-name])
      "model" (i18n/t :list.suggested-model [category-name min-percent])
      (i18n/t :list.suggested-sender [category-name]))))

(defn- count-emails [db where]
  (or (:total (int/fetch-emails db {:entity :enriched-email :strict false :page (page/page-request 1 1) :with-bodies false}
                                (cond-> {:order-by [[:date :desc]]} where (assoc :where where))))
      0))

(def suggestion-method-order
  "The suggestion methods in the order the category page shows them."
  ["sender" "domain" "model"])

(defn suggestion-counts
  "How many e-mails each suggestion method finds for the category (see suggestion->where), as
   {\"sender\" n \"domain\" n \"model\" n}, with min-percent for the model method. methods limits it
   to some of them (each count is a query over the whole mailbox)."
  ([context category-id min-percent] (suggestion-counts context category-id min-percent suggestion-method-order))
  ([context category-id min-percent methods]
   (let [db (:db context)]
     (into {} (for [method suggestion-method-order
                    :when (some #{method} methods)]
                [method (count-emails db (suggestion->where (suggestion-parameters {:suggest-category (str category-id)
                                                                                    :suggest-by method
                                                                                    :suggest-min (str min-percent)})))])))))

(defn category-email-count
  "How many e-mails have the category."
  [context category-id]
  (count-emails (:db context) [:= :metadata.category category-id]))

(def max-suggestion-candidates
  "How many suggested e-mails a category page groups at most (the most likely, else the newest)."
  500)

(defn suggestion-candidates
  "The e-mails a suggestion method finds for the category, without bodies: for the model method the
   most likely first, otherwise the newest first. At most max-suggestion-candidates."
  [context category-id method min-percent]
  (let [{:keys [method] :as suggestion} (suggestion-parameters {:suggest-category (str category-id) :suggest-by method
                                                                :suggest-min (str min-percent)})]
    (:data (int/fetch-emails (:db context)
                             {:entity :enriched-email :strict false :with-bodies false
                              :page (page/page-request 1 max-suggestion-candidates)}
                             {:where (suggestion->where suggestion)
                              :order-by (if (= method "model")
                                          [[(suggestion-score category-id) :desc] [:date :desc]]
                                          [[:date :desc]])}))))

(defn- suggestion-sender
  "The address a suggested e-mail is grouped by: its From address, else its envelope sender."
  [email]
  (let [contacts (:participants email)
        contact (or (first (filter #(contains? #{:from "from" ":from"} (:type %)) contacts))
                    (first (filter #(contains? #{:sender "sender" ":sender"} (:type %)) contacts)))]
    contact))

(defn group-suggestions
  "Group suggested e-mails by sender address (by the part after the @ for the domain method), the
   largest group first - for the model method the group with the most likely e-mail first.
   scores: {message-id confidence} of the category, for the model method. Every group:
   {:key :name :count :emails [{:message-id :subject :date :confidence}] :min-confidence :max-confidence}."
  [emails method scores]
  (let [key-of (fn [email]
                 (let [address (some-> (suggestion-sender email) :address str/lower-case str/trim)]
                   (cond (str/blank? address) "?"
                         (= method "domain") (let [at (str/last-index-of address "@")] (if at (subs address (inc at)) address))
                         :else address)))
        groups (for [[k group] (group-by key-of emails)
                     :let [rows (mapv (fn [email]
                                        {:message-id (get-in email [:header :message-id])
                                         :subject (get-in email [:header :subject])
                                         :date (get-in email [:header :date])
                                         :confidence (get scores (get-in email [:header :message-id]))})
                                      group)
                           confidences (keep :confidence rows)
                           names (keep (comp not-empty str/trim str :name suggestion-sender) group)]]
                 {:key k
                  :name (when-not (= method "domain") (first names))
                  :count (count rows)
                  :emails (if (= method "model") (vec (sort-by #(- (double (or (:confidence %) 0.0))) rows)) rows)
                  :min-confidence (when (seq confidences) (apply min confidences))
                  :max-confidence (when (seq confidences) (apply max confidences))})]
    (vec (if (= method "model")
           (sort-by (juxt #(- (double (or (:max-confidence %) 0.0))) #(- (long (:count %)))) groups)
           (sort-by (juxt #(- (long (:count %))) :key) groups)))))

(defn recent-category-emails
  "The newest e-mails of a category, without bodies - the category page's E-mails tab."
  [context category-id n]
  (:data (int/fetch-emails (:db context) {:entity :enriched-email :strict false :with-bodies false :page (page/page-request 1 n)}
                           {:where [:= :metadata.category category-id] :order-by [[:date :desc]]})))

(defn- batch-filter-label
  "Chip text for an active batch filter; falls back to the bare id when the run is unknown."
  [db batch-id]
  (let [batch (when-not (str/blank? batch-id) (int/fetch-parse-batch db batch-id))]
    (cond (nil? batch) (i18n/t :list.batch-unknown [batch-id])
          :else (i18n/t :list.batch [(:folder batch) (:processed batch)]))))

(defn- success-result [result-type data] (conj {:result result-type} data))

(defn- error-result [exception alert-content] {:result :error :exception exception :message {:type :alert :content alert-content}})

(def default-category-color
  "Used for the 'n/a' pseudo-category and any category saved before color-coding existed."
  "#9ca3af")

(defn- valid-hex-color?
  "True for a '#' followed by exactly 6 hex digits, the format <input type=\"color\"> always submits.
   Rejects anything else so a hand-crafted request can't smuggle arbitrary text into the color
   attribute rendered on every category select."
  [color]
  (boolean (re-matches #"#[0-9a-fA-F]{6}" (or color ""))))

(defn- clean-color
  "A valid hex color, trimmed; nil for a blank or invalid one so it falls back to default-category-color."
  [color]
  (let [trimmed (when (string? color) (str/trim color))]
    (when (valid-hex-color? trimmed) trimmed)))

(defn categories
  "There is no entry for 'no category' in the database. This function adds one (id nil, named in the
   interface language) to the actual list."
  [db] (conj (int/fetch-categories db) {:id nil :name (i18n/t :category.none) :color default-category-color}))

(defonce ^:private connect-locks (atom {}))

(declare connect-to-client*)

(defn- connect-lock
  "One lock object per connection id."
  [id]
  (or (get @connect-locks id)
      (get (swap! connect-locks (fn [locks] (if (contains? locks id) locks (assoc locks id (Object.))))) id)))

(defn with-connection-lock
  "Call f while no connect of connection id runs (see connect-to-client): deleting or disconnecting a
   connection during a slow login would otherwise let that login register a monitor afterwards."
  [id f]
  (locking (connect-lock id) (f)))

(defn connect-to-client
  "Returns {:result :ok}, {:result :redirect :provider provider} in case of oauth2, or
   {:result :error ...} when the connection could not be established. Connects of the same connection
   run one after the other: the startup retry, the Connect button and the OAuth callback can overlap,
   and two interleaved connects would each register their store and could cancel each other's health
   check and folder scan."
  [context id]
  (locking (connect-lock id)
    (connect-to-client* context id)))

(defn- connect-to-client*
  [{:keys [db client] :as context} id]
  (try
    ;; start-monitor returns nil when the login fails (the client catches
    ;; AuthenticationFailedException); treat that as an error instead of reporting :ok for a
    ;; connection that never came up.
    (let [connection (int/fetch-connection db id)
          monitor-result (fn [] (if (some? (int/start-monitor client connection context))
                                  (success-result :ok nil)
                                  (error-result nil "Could not connect. Please see the logs for the details.")))]
      (if (= "oauth2" (:auth-type connection))
        (let [auth-provider (int/fetch-auth-provider db (:auth-provider connection))
              oauth-data (int/fetch-oauth-token-data db id)]
          (cond
            ;; Only the id and address in the data: the exception is logged with its data, and the
            ;; connection record holds the stored password.
            (nil? auth-provider) (throw (ex-info "Auth type is 'oauth2' but there is no auth provider."
                                                 {:connection-id id :user (:user connection) :host (:host connection)}))
            (or (nil? oauth-data) (nil? (:access-token oauth-data)) (nil? (:refresh-token oauth-data)))
            (do
              (t/log! :warn ["Connection" (:user connection) (:host connection) "is set to use oauth2 but has no tokens in the db. You need to login manually from the 'Connections' page first."])
              (success-result :redirect {:provider (int/fetch-auth-provider db (:auth-provider connection))}))
            :else (monitor-result)))
        (monitor-result)))
    (catch Exception e (do (t/log! :error ["There was an error when trying to log in:" e])
                           (error-result e "There was an error when trying to log in.")))))

(defn- checklist-selection
  "Normalize a checklist filter's raw request parameters into
   {:include [...] :exclude [...] :none? boolean}.
   Exactly one side is ever populated by the UI (see email-filters.js), but both are
   defensively blank-filtered here."
  [parameters include-key exclude-key none-key]
  {:include (remove str/blank? (get parameters include-key))
   :exclude (remove str/blank? (get parameters exclude-key))
   :none? (= "true" (get parameters none-key))})

(defn- selection-filter-active? [{:keys [include exclude none?]}]
  (boolean (or none? (seq include) (seq exclude))))

(defn- selection-filter-label
  "Chip text of a column filter, label-key naming the column (see i18n texts list.column-*)."
  [label-key {:keys [include exclude none?]}]
  (let [label (i18n/t label-key)]
    (cond
      none? (i18n/t :list.filter-none [label])
      (seq include) (i18n/t :list.filter-selected [label (count include)])
      (seq exclude) (i18n/t :list.filter-except [label (count exclude)])
      :else nil)))

(defn- selection-filter-badge [{:keys [include exclude none?]}]
  (cond none? "0"
        (seq include) (str (count include))
        (seq exclude) (str "−" (count exclude))
        :else nil))

(defn- annotate-checked-by
  "Mark each item's :checked? state to match selection {:include [...] :exclude [...]}:
   - Both empty (the default, unfiltered state — nothing has been unchecked yet): every item checked.
   - :include non-empty: only items whose (key-fn item) appears in it are checked.
   - :exclude non-empty: every item is checked EXCEPT those whose (key-fn item) appears in it.
   - :none? true: every item is unchecked."
  [items {:keys [include exclude none?]} key-fn]
  (cond
    none?
    (mapv (fn [item] (assoc item :checked? false)) items)

    (seq include)
    (let [selected (set include)]
      (mapv (fn [item] (assoc item :checked? (contains? selected (str (key-fn item))))) items))

    (seq exclude)
    (let [excluded (set exclude)]
      (mapv (fn [item] (assoc item :checked? (not (contains? excluded (str (key-fn item)))))) items))

    :else
    (mapv (fn [item] (assoc item :checked? true)) items)))

(defn- other-filters-where
  "Combine every active filter's where-clause EXCEPT the one named by excluding (one of :category
   :subject :from :to). This scopes a column filter's checklist to values that are still reachable
   given every OTHER active filter — e.g. once a category is picked, the From checklist only offers
   senders who actually have mail in that category — the same way Excel's own AutoFilter narrows a
   column's dropdown as other filters are applied."
  [parameters date-filter content-where excluding category-selection subject-selection from-selection to-selection]
  (let [date-filter-active? (some? date-filter)]
    (combine-wheres
     [date-filter
      (batch->where (:batch parameters))
      (filter->where (:filter parameters))
      (suggestion->where (suggestion-parameters parameters))
      content-where
      (when-not (= excluding :subject) (subject-values->where subject-selection))
      (when-not (= excluding :from) (sender-keys->where from-selection date-filter-active?))
      (when-not (= excluding :to) (recipient-keys->where to-selection date-filter-active?))
      (when-not (= excluding :category) (category-ids->where category-selection))])))

(defn- reachable-category-tokens
  "The set of category tokens (a numeric id, stringified, or uncategorized-token) that occur among
   headers matching other-filters-where."
  [db other-filters-where]
  (into #{} (map (fn [row] (str (or (:category row) uncategorized-token))))
        (int/fetch-header-categories db other-filters-where)))

(defn- context-zone-id
  "The time zone that decides which calendar day it is: the context's :time-zone when given (tests),
   otherwise the configured preference."
  [context]
  (if-let [configured-zone (:time-zone context)]
    (java.time.ZoneId/of configured-zone)
    (preferences/zone-id)))

(defn- filter-scope
  "Everything the e-mail list and its column checklists share: the parsed selection of every column
   filter, the date and body-search where-clauses, and other-where — a function of a column (:category
   :subject :from :to) returning the where-clause of every active filter EXCEPT that column's own."
  [context parameters]
  (let [db (:db context)
        category-selection (checklist-selection parameters :category-ids :category-ids-exclude :category-ids-none)
        subject-selection (checklist-selection parameters :subject-values :subject-values-exclude :subject-values-none)
        from-selection (checklist-selection parameters :from-keys :from-keys-exclude :from-keys-none)
        to-selection (checklist-selection parameters :to-keys :to-keys-exclude :to-keys-none)
        zone-id (context-zone-id context)
        date-filter (date->where (:date-from parameters) (:date-to parameters) zone-id)
        date-filter-active? (some? date-filter)
        fulltext-min-token-length (when (= :mariadb (:db-type context))
                                    (long (or (:fulltext-min-token-length context)
                                              default-fulltext-min-token-length)))
        search-text (:search-text parameters)
        ;; On the list request the page query and count share this body-search predicate.
        content-where (content->where search-text date-filter-active? fulltext-min-token-length
                                      (when-not (or (str/blank? (literal-search-text search-text)) fulltext-min-token-length)
                                        (resolve-search-ids db (:db-type context) search-text date-filter)))]
    {:db db
     :selections {:category category-selection :subject subject-selection :from from-selection :to to-selection}
     :date-filter date-filter
     :date-filter-active? date-filter-active?
     :content-where content-where
     :other-where (fn [excluding]
                    (other-filters-where parameters date-filter content-where excluding
                                         category-selection subject-selection from-selection to-selection))}))

(defn- contact-label [{:keys [name address]}]
  (if (str/blank? name) (str address) (str name " - " address)))

(defn- contact-sort-key [item]
  [(str/lower-case (str (:address item))) (str/lower-case (str (:name item))) (str (:contact_key item))])

(def ^:private checklist-columns
  "The column filters whose checklist values come from the e-mails themselves and are therefore capped
   at int/distinct-value-limit: how to fetch them, the key a checkbox submits, the column that key is
   stored in, and the columns the server-side search of the checklist looks at."
  {:subject {:fetch int/fetch-distinct-subjects :key-fn :subject :label-fn :subject
             :key-column :headers.subject :search-columns [:headers.subject]
             :sort-key (fn [item] [(str/lower-case (str (:subject item))) (str (:subject item))])}
   :from {:fetch int/fetch-distinct-senders :key-fn :contact_key :label-fn contact-label
          :key-column :communications.contact-key :search-columns [:contacts.address :contacts.name]
          :sort-key contact-sort-key}
   :to {:fetch int/fetch-distinct-recipients :key-fn :contact_key :label-fn contact-label
        :key-column :communications.contact-key :search-columns [:contacts.address :contacts.name]
        :sort-key contact-sort-key}})

(defn- checklist-values
  "The values a column's checklist offers, annotated with :checked?, and whether the list was cut off
   at int/distinct-value-limit. A cut-off list keeps the values of the newest e-mails (see
   db/distinct-subjects). The values of the column's own selection are added when they fell off, so
   a value applied via the server-side search (see filter-options) is still shown when reachable."
  [db {:keys [fetch key-fn key-column sort-key]} where selection]
  (let [items (vec (fetch db where))
        truncated? (>= (count items) int/distinct-value-limit)
        present (into #{} (map (comp str key-fn)) items)
        missing (vec (distinct (remove present (map str (concat (:include selection) (:exclude selection))))))
        extra (when (and truncated? (seq missing))
                (remove #(contains? present (str (key-fn %)))
                        (fetch db (combine-wheres [where [:in key-column missing]]))))
        all-items (if (seq extra) (vec (sort-by sort-key (concat items extra))) items)]
    {:items (annotate-checked-by all-items selection key-fn)
     :truncated? truncated?}))

(defn- checklist-option [key-fn label-fn item]
  {:value (str (key-fn item))
   :label (str (label-fn item))
   :checked (boolean (:checked? item))})

(defn filter-checklist
  "Load one column's initial options, scoped by the other applied filters."
  [context parameters column]
  (cond
    (= column :category)
    (let [{:keys [db selections other-where]} (filter-scope context parameters)
          reachable (reachable-category-tokens db (other-where :category))
          token #(or (:id %) uncategorized-token)
          items (filter #(contains? reachable (str (token %))) (categories db))]
      {:options (mapv (fn [category]
                        (assoc (checklist-option token :name category)
                               :color (or (clean-color (:color category)) default-category-color)))
                      (annotate-checked-by items (:category selections) token))
       :truncated false})

    (contains? checklist-columns column)
    (let [{:keys [db selections other-where]} (filter-scope context parameters)
          {:keys [key-fn label-fn] :as spec} (get checklist-columns column)
          {:keys [items truncated?]} (checklist-values db spec (other-where column) (get selections column))]
      {:options (mapv (partial checklist-option key-fn label-fn) items)
       :truncated truncated?})

    :else {:options [] :truncated false}))

(defn- search-needles
  "The lower-case needle, plus what it looks like in a column lowered by SQLite: its lower() folds only
   ASCII letters, so \"Österreich\" stays \"Österreich\" and the needle \"öster\" alone misses it.
   Every mix of lower- and upper-case non-ASCII letters is tried (up to four such letters; beyond that
   only all lower and all upper). MariaDB lowers everything, where the extra variants never match."
  [needle]
  (let [non-ascii (vec (keep-indexed (fn [i c] (when (and (> (int c) 127) (not= c (Character/toUpperCase (char c)))) i)) needle))
        upper-at (fn [positions] (let [chars (vec needle)]
                                   (apply str (reduce (fn [cs i] (update cs i #(Character/toUpperCase (char %)))) chars positions))))]
    (cond (empty? non-ascii) [needle]
          (> (count non-ascii) 4) (distinct [needle (upper-at non-ascii)])
          :else (distinct (for [mask (range (bit-shift-left 1 (count non-ascii)))]
                            (upper-at (keep-indexed (fn [bit i] (when (bit-test mask bit) i)) non-ascii)))))))

(defn filter-options
  "The values of the column filter column (:subject :from :to) that contain query, ignoring case,
   scoped like that column's initial checklist (see filter-checklist). The checklist is cut off at
   int/distinct-value-limit values; its search box asks for the values that did not fit.
   Returns at most int/distinct-value-limit [{:value :label :checked}], where :checked follows
   the column's applied selection."
  [context parameters column query]
  (let [{:keys [fetch key-fn label-fn search-columns] :as spec} (get checklist-columns column)
        needle (some-> query str str/trim str/lower-case)]
    (if (or (nil? spec) (str/blank? needle))
      []
      (let [{:keys [db selections other-where]} (filter-scope context parameters)
            search-where (into [:or] (for [column-name search-columns
                                           variant (search-needles needle)]
                                       [:> [:instr [:lower column-name] variant] 0]))
            items (vec (fetch db (combine-wheres [(other-where column) search-where])))]
        (mapv (partial checklist-option key-fn label-fn)
              (annotate-checked-by items (get selections column) key-fn))))))

(defn fetch-emails
  "Returns a list of emails. Customizable by parameters which can contain the following keys:
   :size, :page, :filter (all, enrieched-only, or without-category), :search-text (matches the
   e-mail body content), :date-from, :date-to, and for each Excel-style column filter (subject,
   from, to, category) an :xxx-values/:xxx-values-exclude (or :xxx-keys/:xxx-keys-exclude, or
   :category-ids/:category-ids-exclude) pair of collections — the checklist UI submits whichever
   one is shorter for a new selection. Each checklist is loaded separately by filter-checklist.
   The per-row category reassignment dropdown always offers every category."
  [context parameters]
  (let [{:keys [db selections date-filter date-filter-active? content-where]} (filter-scope context parameters)
        {category-selection :category subject-selection :subject from-selection :from to-selection :to} selections
        cat-list (categories db)
        column-filter-active? (boolean (some selection-filter-active? [subject-selection from-selection to-selection category-selection]))
        show-column-filters? (or column-filter-active? (= "on" (:filters parameters)))
        batch-where (batch->where (:batch parameters))
        suggestion (suggestion-parameters parameters)
        where (combine-wheres [date-filter
                               batch-where
                               (filter->where (:filter parameters))
                               (suggestion->where suggestion)
                               content-where
                               (subject-values->where subject-selection)
                               (sender-keys->where from-selection date-filter-active?)
                               (recipient-keys->where to-selection date-filter-active?)
                               (category-ids->where category-selection)])
        ;; Model suggestions come most likely first: the list is meant to be reviewed from the top. The
        ;; Message-ID last makes the order total: rows with the same date (or none) could otherwise come
        ;; in another order for each page on MariaDB, and one would show up twice while another never did.
        customization-clause (cond-> {:order-by (if (= "model" (:method suggestion))
                                                  [[(suggestion-score (:category-id suggestion)) :desc] [:date :desc] [:headers.message-id :desc]]
                                                  [[:date :desc] [:headers.message-id :desc]])}
                               where (assoc :where where))
        page-req (page/page-request (:page parameters) (:size parameters))
        ;; :with-bodies false — the list renders no body content, so don't materialize
        ;; up to 500 e-mails' full MIME bodies per page.
        fetch-page (fn [page-req] (int/fetch-emails db {:entity :enriched-email :strict false :page page-req :with-bodies false} customization-clause))
        first-result (fetch-page page-req)
        ;; A page beyond the end (the last page was just assigned away, or an old link) shows the last
        ;; page instead of nothing - and never "491–201 of 201".
        last-page (page/calculate-pages-total (or (:total first-result) 0) (:size page-req))
        result (if (and (empty? (:data first-result)) (> (long (or (:page first-result) 1)) last-page))
                 (fetch-page (assoc page-req :page last-page))
                 first-result)]
    (let [subject-active? (selection-filter-active? subject-selection)
          from-active? (selection-filter-active? from-selection)
          to-active? (selection-filter-active? to-selection)
          category-active? (selection-filter-active? category-selection)
          search-active? (not (str/blank? (:search-text parameters)))
          date-active? (some? date-filter)
          batch-active? (some? batch-where)
          suggestion-active? (some? suggestion)
          metadata-active? (contains? #{"enriched-only" "without-category" "model-assigned"} (:filter parameters))]
      {:data (:data result)
       :parameters {:filter (:filter parameters)
                  :batch (when batch-active? (:batch parameters))
                  :batch-active? batch-active?
                  :batch-filter-label (when batch-active? (batch-filter-label db (:batch parameters)))
                  :suggest-category (:category-id suggestion)
                  :suggest-by (or (:method suggestion) "sender")
                  :suggest-min (or (:min-percent suggestion) default-suggestion-min-percent)
                  :suggestion-active? suggestion-active?
                  :suggestion-filter-label (when suggestion-active? (suggestion-filter-label cat-list suggestion))
                  :total-pages (page/calculate-pages-total (:total result) (:size page-req))
                  :size (:size page-req)
                  :page (:page result)
                  :total (:total result)
                  ;; "21–40 of 128" above and below the list.
                  :first-index (if (pos? (long (or (:total result) 0))) (inc (* (dec (long (or (:page result) 1))) (long (:size page-req)))) 0)
                  :last-index (min (long (or (:total result) 0)) (* (long (or (:page result) 1)) (long (:size page-req))))
                  ;; The header filters show only after "Filter" was pressed - or while one is active.
                  :column-filter-active? column-filter-active?
                  :show-column-filters? show-column-filters?
                  :search-text (:search-text parameters)
                  :subject-values (:include subject-selection)
                  :subject-values-exclude (:exclude subject-selection)
                  :subject-values-none (when (:none? subject-selection) "true")
                  :subject-filter-active? subject-active?
                  :subject-filter-label (selection-filter-label :list.column-subject subject-selection)
                  :subject-filter-badge (selection-filter-badge subject-selection)
                  :from-keys (:include from-selection)
                  :from-keys-exclude (:exclude from-selection)
                  :from-keys-none (when (:none? from-selection) "true")
                  :from-filter-active? from-active?
                  :from-filter-label (selection-filter-label :list.column-from from-selection)
                  :from-filter-badge (selection-filter-badge from-selection)
                  :to-keys (:include to-selection)
                  :to-keys-exclude (:exclude to-selection)
                  :to-keys-none (when (:none? to-selection) "true")
                  :to-filter-active? to-active?
                  :to-filter-label (selection-filter-label :list.column-to to-selection)
                  :to-filter-badge (selection-filter-badge to-selection)
                  :category-ids (:include category-selection)
                  :category-ids-exclude (:exclude category-selection)
                  :category-ids-none (when (:none? category-selection) "true")
                  :category-filter-active? category-active?
                  :category-filter-label (selection-filter-label :list.column-category category-selection)
                  :category-filter-badge (selection-filter-badge category-selection)
                  :date-from (:date-from parameters)
                  :date-to (:date-to parameters)
                  :date-chip-from (if (str/blank? (:date-from parameters)) "…" (:date-from parameters))
                  :date-chip-to (if (str/blank? (:date-to parameters)) "…" (:date-to parameters))
                  :search-active? search-active?
                  :date-active? date-active?
                  :metadata-active? metadata-active?
                  :any-filter-active? (boolean (or search-active? date-active? metadata-active? batch-active? suggestion-active?
                                                   subject-active? from-active? to-active? category-active?))}
       :optional {:categories cat-list}})))

(defn category-name-problem
  "Why a category name cannot be used, or nil when it is fine. Category names become IMAP folder names
   ('Categories/<Name>'), so they must not be blank and must not contain the characters IMAP servers
   use as hierarchy separators or LIST wildcards, nor control characters."
  ([category-name] (category-name-problem category-name []))
  ([category-name existing-names]
   (let [trimmed (some-> category-name str str/trim)]
     (cond
       (str/blank? trimmed) "The category name must not be empty."
       ;; Names that differ only in case share one IMAP folder (Categories/<Name> is capitalized), and
       ;; MariaDB's unique index rejects them with an error page.
       (some #(= (str/lower-case trimmed) (str/lower-case (str/trim (str %)))) existing-names)
       "A category with this name already exists."
       (> (count trimmed) 100) "The category name must not exceed 100 characters."
       (re-find #"[\p{Cntrl}]" trimmed) "The category name must not contain control characters."
       ;; The dot is the hierarchy separator of Maildir++ servers (e.g. many Dovecot setups): "Amazon.de"
       ;; would become the folder "Amazon" with a subfolder "de".
       (re-find #"[/\\*%\".]" trimmed) "The category name must not contain / \\ * % . or double quotes: they have a special meaning in IMAP folder names."
       :else nil))))

(def max-retention-days
  "Ten years: anything longer is as good as keeping the e-mails forever, and a typo of a huge number
   must not overflow the cutoff computation."
  3650)

(defn clean-retention-days
  "A whole number of days between 1 and max-retention-days, or nil (keep forever) for anything else,
   including a blank field."
  [days]
  (let [n (cond (integer? days) days
                (string? days) (parse-long (str/trim days))
                :else nil)]
    (when (and (some? n) (<= 1 n max-retention-days)) n)))

(def default-archive-folder
  "The holding folder of a category that moves its e-mails there without naming a folder."
  "Temporary")

(defn clean-archive-folder
  "A trimmed folder name, or nil (the default-archive-folder) for a blank one or one with control
   characters or the IMAP LIST wildcards * and %."
  [folder]
  (let [trimmed (some-> folder str str/trim)]
    (when-not (or (str/blank? trimmed) (re-find #"[\p{Cntrl}*%]" trimmed))
      trimmed)))

(defn archive-folder-of
  "The holding folder a category moves its e-mails to (a category row with :archive_folder)."
  [category]
  (or (clean-archive-folder (:archive_folder category)) default-archive-folder))

(defn- same-folder?
  "Folder names that may mean the same folder. IMAP only makes INBOX case-insensitive, but Gmail
   labels and Exchange folders are case-insensitive throughout; refusing a holding folder too often
   is harmless, letting a collision through is not."
  [a b]
  (= (str/lower-case (str/trim (str a))) (str/lower-case (str/trim (str b)))))

(def trash-folder-names
  "Last folder name segments (lower case) that mean the trash on servers without SPECIAL-USE."
  #{"trash" "deleted" "deleted messages" "deleted items" "papierkorb" "gelöschte elemente" "gelöschte objekte"})

(defn- trash-like?
  "Whether a folder name ends in a well-known trash name ('Trash', 'INBOX.Trash', 'Papierkorb')."
  [folder]
  (contains? trash-folder-names (str/lower-case (or (last (str/split (str/trim (str folder)) #"[/.]")) ""))))

(defn- category-folder-names
  "The names a category's own folder can have: its destination folder, or the default
   'Categories/<Name>' with either common hierarchy separator."
  [{:keys [name destination_folder]}]
  (if (str/blank? destination_folder)
    (let [folder (str/capitalize (str/trim (str name)))]
      #{(str "Categories/" folder) (str "Categories." folder)})
    #{(str/trim destination_folder)}))

(defn holding-folder-problem
  "Why a category's holding folder cannot be used, as [text-key & args] for a message, or nil.
   category is the submitted {:id :name :destination-folder :archive-days :archive-folder} (:id nil for
   a new one), categories the stored rows and watched-folders the folders the connections watch for
   new mail (blank: INBOX). A holding folder name must be usable (see clean-archive-folder) and must
   not be INBOX or another watched folder, nor the folder of another category: the category folder
   scan would give the e-mails moved there that category. For the same reason a category's own folder
   must not be the holding folder of another category. Several categories may share one holding
   folder, and a category may hold its e-mails in its own folder."
  ([category categories] (holding-folder-problem category categories []))
  ([{:keys [id name destination-folder archive-days archive-folder]} categories watched-folders]
   (let [others (remove #(and (some? id) (= (str id) (str (:id %)))) categories)
         holding (when (clean-retention-days archive-days) (archive-folder-of {:archive_folder archive-folder}))
         own-folders (category-folder-names {:name name :destination_folder destination-folder})
         watched (conj (set (map #(if (str/blank? %) "INBOX" (str/trim %)) watched-folders)) "INBOX")
         in? (fn [folder folders] (some #(same-folder? folder %) folders))]
     (or (when (and (not (str/blank? archive-folder)) (nil? (clean-archive-folder archive-folder)))
           [:msg.holding-folder-invalid])
         (when holding
           (cond
             (in? holding watched)
             [:msg.holding-folder-is-watched holding]

             ;; The server may empty its trash on its own, long before the days until the trash.
             (trash-like? holding)
             [:msg.holding-folder-is-trash holding]

             :else
             (when-let [other (first (filter #(in? holding (category-folder-names %)) others))]
               [:msg.holding-folder-is-category-folder holding (:name other)])))
         (when-let [other (first (filter #(and (clean-retention-days (:archive_days %))
                                               (in? (archive-folder-of %) own-folders))
                                         others))]
           [:msg.folder-is-holding-folder (archive-folder-of other) (:name other)])))))

(defn watched-folder-problem
  "Why a connection cannot watch folder (blank: INBOX), as [text-key & args] for a message, or nil: it
   must not be the holding folder of a category (see holding-folder-problem). categories are the
   stored rows."
  [folder categories]
  (let [watched (if (str/blank? folder) "INBOX" (str/trim folder))]
    (when-let [category (first (filter #(and (clean-retention-days (:archive_days %))
                                             (same-folder? watched (archive-folder-of %)))
                                       categories))]
      [:msg.watched-folder-is-holding-folder watched (:name category)])))

(defn- clean-archive [{:keys [archive-days archive-folder]}]
  {:archive-days (clean-retention-days archive-days)
   :archive-folder (clean-archive-folder archive-folder)})

(defn create-new-category!
  "options: {:flag-color :retention-days :archive-days :archive-folder}, all optional and validated (see
   update-category!)."
  ([context category destination-folder color] (create-new-category! context category destination-folder color {}))
  ([context category destination-folder color {:keys [flag-color retention-days] :as options}]
   (let [db (:db context)
         client (:client context)
         cleaned (when-not (str/blank? destination-folder) (str/trim destination-folder))]
     (int/save-category db category cleaned (clean-color color) (flags/valid-color flag-color) (clean-retention-days retention-days)
                        (clean-archive options))
     (doseq [connection-data (vals (int/connections client))]
       (int/create-category-directories! client connection-data [category])))))

(defn update-category!
  "Persist the destination folder, display color, flag color, retention and holding folder of a
   category, and make sure the folder exists on every active connection. A blank destination-folder
   restores the default 'Categories/<Name>' behaviour; an invalid or blank color falls back to
   default-category-color; an unknown flag color means no flag, an invalid retention means keeping
   the e-mails forever and invalid archive days mean never moving them to the holding folder (a blank
   or invalid archive folder means default-archive-folder). Existing emails are neither moved nor
   flagged. options ({:flag-color :retention-days :archive-days :archive-folder}) is required: the form
   always submits them, and a missing value would silently erase the setting."
  [context id category-name destination-folder color {:keys [flag-color retention-days] :as options}]
  (let [db (:db context)
        client (:client context)
        cleaned (when-not (str/blank? destination-folder) (str/trim destination-folder))]
    (int/update-category db id cleaned (clean-color color) (flags/valid-color flag-color) (clean-retention-days retention-days)
                         (clean-archive options))
    (doseq [connection-data (vals (int/connections client))]
      (int/create-category-directories! client connection-data [category-name]))))

(defn move-email-to-category
  "Prefer the account recorded with the e-mail's metadata (see incoming-email-workflow). Without it,
   fall back to guessing: the recipient address is usually the connection's user name, unless a mail
   masking service is used, in which case every active connection is tried in turn. This all
   presupposes that the message-id is really unique."
  [email category {:keys [client] :as context}]
  (let [connections (vals (int/connections client))
        active-ids (set (map #(get-in % [:config :id]) connections))
        recorded-id (-> email :metadata :connection-id)
        connection-id-guess (if (contains? active-ids recorded-id)
                              recorded-id
                              (int/connection-id-for-email client connections email))
        message-id (-> email :header :message-id)
        old-category (-> email :metadata :category)]
    (try
      (cond (nil? (seq connections))
            (error-result nil "There are no active connections.")

            :else
            ;; Try the most likely account first; when it does not hold the message (:not-found), fall
            ;; back to every other active connection - a recorded account is a strong hint, not proof.
            (let [all-ids (map #(get-in % [:config :id]) connections)
                  ordered (if connection-id-guess
                            (cons connection-id-guess (remove #{connection-id-guess} all-ids))
                            all-ids)
                  results (loop [ids ordered results []]
                            (if (empty? ids)
                              results
                              (let [id (first ids)
                                    _ (t/log! :debug ["Trying to move message-id" message-id "via connection" id])
                                    result (int/move-email-between-categories client id message-id old-category category context)]
                                (if (true? result)
                                  (conj results result)
                                  (recur (rest ids) (conj results result))))))]
              (cond
                (some true? results) (success-result :ok nil)
                (every? #(= :not-found %) results) (success-result :not-found nil)
                :else (error-result nil "Moving email failed. Please check the logs."))))

      (catch Exception e (t/log! :error e) (error-result e "Moving email failed. Please check the logs.")))))

(defn- move-message [move? folder connection-id email-message category {:keys [db client]}]
  (let [message-id (-> email-message :email :header :message-id)
        ;; The email stays in the folder it arrived in. Record that folder so a later recategorization
        ;; can find it even after the category's destination is changed.
        record-current-folder! (fn []
                                 (when (some? folder)
                                   (let [current-folder (int/current-folder-name client folder)]
                                     (when-not (str/blank? current-folder)
                                       (int/update-email-folder db message-id current-folder)))))]
    (if (and (true? move?) (some? category))
      ;; The e-mail is already saved when this runs. A move that throws (target folder missing, the
      ;; connection dropped, a server NO) must therefore never surface as 'the message could not be
      ;; read': it is logged and the e-mail is recorded in its current folder like any other failed move.
      (let [moved-to-folder (try (int/move-email-to-category client connection-id (:message email-message) folder category)
                                 (catch Exception e
                                   (t/log! {:level :warn :error e} ["Moving the e-mail with subject" (-> email-message :email :header :subject) "to its category folder failed."])
                                   nil))]
        (if (string? moved-to-folder)
          (do (int/update-email-folder db message-id moved-to-folder)
              (t/log! :debug ["Email with subject:" (-> email-message :email :header :subject) "was successfully moved to the corresponding folder"]))
          ;; The move did not complete (e.g. the copy+delete fallback failed). The email is still in
          ;; its source folder, so record that rather than leaving the location unknown.
          (do (t/log! :warn ["Email with subject:" (-> email-message :email :header :subject) "could not be moved; recording its current folder so it stays findable."])
              (record-current-folder!))))
      (do (t/log! :debug ["move option:" move? "category:" category "the email" (-> email-message :email :header :subject) "will not move moved"])
          (record-current-folder!)
          :na))))

(defonce ^:private messages-in-flight (atom #{}))

(defn messages-in-progress
  "How many incoming e-mails are being saved right now (see incoming-email-workflow)."
  []
  (count @messages-in-flight))

(defonce ^:private bulk-work-stopped
  ;; Set for the switch to MariaDB (see plauna.server/enter-maintenance!): folder parses and moves to
  ;; category folders end at their next e-mail instead of writing on.
  (atom false))

(defn stop-bulk-work!
  "Make running folder parses and moves stop at the next e-mail; new ones end at once."
  []
  (reset! bulk-work-stopped true))

(defn bulk-work-stopped? [] @bulk-work-stopped)

(defn- claim-message!
  "True when message-id was not being processed yet and is now claimed by the caller."
  [message-id]
  (let [[before _] (swap-vals! messages-in-flight conj message-id)]
    (not (contains? before message-id))))

(declare incoming-email-workflow*)

(defn- incoming-email-workflow
  "Save, categorize and (optionally) move one freshly read message. Returns {:status :skipped} when the
   message is already stored - or is being processed right now: the IDLE monitor and the back-fill
   after a (re)connect can both see a message that arrives during the connect, and both would pass
   the already-stored check - otherwise {:status :processed :move <move-message result>}."
  [email-message connection-id folder options context]
  (let [message-id (-> email-message :email :header :message-id)]
    (if (and (some? message-id) (not (claim-message! message-id)))
      (do (t/log! :info ["Email" message-id "is being processed already — skipping it here"])
          {:status :skipped})
      (try (incoming-email-workflow* email-message connection-id folder options context)
           (finally (when (some? message-id) (swap! messages-in-flight disj message-id)))))))

(defn- relocate-known-email!
  "Record that a stored e-mail now sits in the monitored folder: the user moved it back there (out of a
   category folder, say) in a mail client. Without this a later recategorization would search the old
   folder and report the e-mail as missing. Only when the recorded folder no longer holds it: a second
   copy with the same Message-ID (a list mail that also came in Cc, the same mail on two accounts) must
   not take over the record of the copy Plauna filed, and neither must a stale view of the folder while
   the other path has just moved the e-mail. Without a Message-ID nothing can be searched. Best effort."
  [{:keys [db client]} message-id connection-id folder-name]
  (try
    (let [{:keys [folder] :as state} (int/fetch-email-category-state db message-id)
          recorded-account (or (:connection-id state) connection-id)]
      (when (and (some? state) (some? folder-name) (not= folder-name folder)
                 (not (core-email/synthetic-message-id? message-id))
                 (or (nil? folder)
                     (false? (int/email-in-folder? client recorded-account folder message-id))))
        (int/update-email-folder db message-id folder-name)
        (when (some? connection-id) (int/update-email-connection db message-id connection-id))
        (t/log! :info ["The stored e-mail" message-id "is in" folder-name "now; recorded its new location."])))
    (catch Exception e
      (t/log! {:level :warn :error e} ["Could not record the new location of" message-id]))))

(defn- incoming-email-workflow*
  [email-message connection-id folder {:keys [move? assigned-category assigned-category-id relocate?]} {:keys [analyzer db] :as context}]
  (let [message-id (-> email-message :email :header :message-id)]
    (if (int/email-exists? db message-id)
      (do (t/log! :info ["Email" message-id "already in database — skipping re-categorization"])
          (when (and relocate? (instance? Folder folder))
            (relocate-known-email! context message-id connection-id (.getFullName ^Folder folder)))
          {:status :skipped})
      (if (some? assigned-category)
        (let [language-result (int/detect-language analyzer (:email email-message))
              enriched-email (core-email/construct-enriched-email (:email email-message) {:language (:code language-result) :language-confidence (:confidence language-result)} {:category assigned-category :category-id assigned-category-id :category-confidence 1} connection-id)]
          (int/save-email db enriched-email)
          (t/log! :debug ["Email with subject:" (-> email-message :email :header :subject) "was successfully saved to the database"])
          {:status :processed :move (move-message move? folder connection-id email-message assigned-category context)})
        (let [enriched-email (cond-> (int/enrich-email analyzer (:email email-message))
                               ;; Remember the account the e-mail arrived on, so a later move needs no guessing.
                               (some? connection-id) (assoc-in [:metadata :connection-id] connection-id))
              category (:category (:metadata enriched-email))]
          (t/log! :debug ["Email with subject:" (-> email-message :email :header :subject) "was categorized as" category])
          (int/save-email db enriched-email)
          (t/log! :debug ["Email with subject:" (-> email-message :email :header :subject) "was successfully saved to the database"])
          {:status :processed :move (move-message move? folder connection-id email-message category context)})))))

(defn- category-flag-colors
  "{category-id flag-color} of every category with a valid flag color."
  [db]
  (into {} (keep (fn [{:keys [id flag_color]}] (when-let [color (flags/valid-color flag_color)] [id color])))
        (int/fetch-categories db)))

(defn- sync-flag!
  "Let the flag of an e-mail that changed category in the mail client follow the new category: the new
   category's color, or Plauna's flag removed when only the old category had one. The flag job is
   handed to flag-job! (the folder scan collects them and applies them over one connection) or,
   without one, applied at once. Best effort - a failure is logged and the category change stands."
  [{:keys [db client]} flag-job! connection-id message-id folder-name old-category-id new-category-id]
  (try
    (let [colors (category-flag-colors db)
          old-color (get colors old-category-id)
          new-color (get colors new-category-id)
          flag (flags/flag-change old-color new-color)
          job {:message-id message-id :folder folder-name :flag flag}]
      (when (and (some? flag) (some? connection-id) (not= old-category-id new-category-id))
        (if flag-job!
          (flag-job! job)
          (int/apply-flags client connection-id [job]))))
    (catch Exception e
      (t/log! {:level :warn :error e} ["Could not update the flag of" message-id "in" folder-name]))))

(defn learn-category-from-folder!
  "Handle one message that arrived in a category folder of an account - moved there by the user in a
   mail client, or filed there by Plauna itself. The folder stands for exactly one category, so:
   - a stored e-mail with another (or no) category takes the folder's category as an explicit user
     decision (confidence 1.0, like a change on the e-mail page) and its new location: :learned
   - a stored e-mail that already has that category only gets its location recorded: :confirmed
   - a stored e-mail that is still where Plauna last recorded it (nobody moved it since) and whose
     category was decided by hand (confidence 1.0) keeps it: one set in Plauna after the filing -
     cleared, or changed without moving the e-mail - is the newer decision. :confirmed as well. A
     model's guess (a folder parse records the folder it read, too) still gives way to the folder
   - an unknown e-mail is read with read-email (returning {:email :message}), saved with the folder's
     category and left where it is: :saved
   category is {:id :name}; folder is the open IMAP folder, folder-name its full name. flag-job!
   (optional) receives the flag change the e-mail needs instead of applying it (see sync-flag!)."
  [{:keys [db] :as context} {:keys [connection-id folder folder-name category message-id read-email flag-job!]}]
  (let [state (int/fetch-email-category-state db message-id)
        record-location! (fn []
                           (when (not= folder-name (:folder state))
                             (int/update-email-folder db message-id folder-name))
                           (when (and (some? connection-id) (not= connection-id (:connection-id state)))
                             (int/update-email-connection db message-id connection-id)))]
    (cond
      (nil? state)
      (let [{:keys [status]} (incoming-email-workflow (read-email) connection-id folder
                                                      {:move? false :assigned-category (:name category) :assigned-category-id (:id category)}
                                                      context)]
        (when (= :processed status)
          (sync-flag! context flag-job! connection-id message-id folder-name nil (:id category))
          (t/log! :info ["Saved the new e-mail" message-id "found in" folder-name "with its category" (:name category)]))
        (if (= :processed status) :saved :confirmed))

      (and (some? (:category-id state)) (== (:category-id state) (:id category)))
      (do (record-location!) :confirmed)

      (and (= folder-name (:folder state))
           (or (nil? connection-id) (= connection-id (:connection-id state)))
           (some-> (:category-confidence state) double (>= 1.0)))
      :confirmed

      :else
      (do (int/update-email-category db message-id (:id category) 1.0)
          (record-location!)
          (sync-flag! context flag-job! connection-id message-id folder-name (:category-id state) (:id category))
          (t/log! :info ["Learned category" (:name category) "for" message-id "from its move into" folder-name])
          :learned))))

(defn handle-incoming-imap-email
  "Handle incoming emails synchronously on a single thread. Returns a result."
  [parsed-email {:keys [connection-id origin-folder message] :as options} context]
  (try (let [process-result (incoming-email-workflow {:email parsed-email :message message} connection-id origin-folder options context)]
         (success-result :ok {:move (:move process-result)}))
       (catch Exception e (error-result e "Error encountered when processing incoming email"))))

(defn- record-parse-failure-safely!
  "Keep a trace of a message that could not be read or processed, so it can be listed and retried
   later. Identification is best effort and must never turn one failure into two."
  [client db n folder-name folder connection-id ^Exception error]
  (try
    (let [identity (try (int/nth-message-identity-from-folder client n folder)
                        (catch Exception _ {}))]
      (int/record-parse-failure db (merge identity
                                          {:connection-id connection-id
                                           :folder folder-name
                                           :message-number n
                                           :error (str (.getMessage error))})))
    (catch Throwable inner
      (t/log! {:level :warn :error inner} ["Could not record the failure of message" n "in" folder-name]))))

(defn- known-failures
  "The identities of the folder's recorded failures, loaded once per run so the loop only issues a
   DELETE for messages that actually have an entry. Empty when the lookup is unavailable."
  [db connection-id folder-name]
  (try (or (int/parse-failure-keys db connection-id folder-name) {:uids #{} :message-ids #{}})
       (catch Throwable _ {:uids #{} :message-ids #{}})))

(defn- resolve-parse-failures-safely!
  "Clear the failure entry of a message that is stored now - only when one exists for its UID or Message-ID."
  [db connection-id folder-name uid message-id {:keys [uids message-ids]}]
  (when (or (and (some? uid) (contains? uids uid))
            (and (some? message-id) (contains? message-ids message-id)))
    (try (int/resolve-parse-failures db connection-id folder-name uid message-id)
         (catch Throwable e (t/log! {:level :warn :error e} ["Could not clear recorded failures for" message-id])))))

(defn- finish-processed-email!
  "Bookkeeping shared by the sequence-number and UID paths after a message went through the workflow."
  [db email-message status connection-id folder-name uid options]
  (let [message-id (-> email-message :email :header :message-id)]
    ;; Membership is recorded only for e-mails this run actually saved, so the batch view shows
    ;; exactly what needs reviewing.
    (when (and (= :processed status) (some? (:batch-id options)))
      (int/record-parse-batch-email db (:batch-id options) message-id))
    ;; A message that is stored now is no longer a failure, whichever way it got in.
    (when (contains? #{:processed :skipped} status)
      (resolve-parse-failures-safely! db connection-id folder-name uid message-id (:known-failures options)))
    status))

(defn- recategorize-known-email!
  "A parse run with an assigned category and :recategorize-known? gives that category to an e-mail Plauna
   has stored already - e.g. old e-mails in the trash that should teach the model a new category. Like a
   manual change: confidence 1, the retention starts now, the location becomes the folder it was found
   in. With move? it goes to the category's folder (and gets its flag there); otherwise it stays where it
   is, and its flag is set only when that is the category's own folder (see :flag-jobs, applied after
   the run). Returns :recategorized, or nil when it has that category already."
  [client n folder-name folder options {:keys [db] :as context} connection-id message-id]
  (let [category-id (:assigned-category-id options)
        category (:assigned-category options)
        state (int/fetch-email-category-state db message-id)]
    (when (not= category-id (:category-id state))
      (int/update-email-category db message-id category-id 1.0)
      (when (some? connection-id) (int/update-email-connection db message-id connection-id))
      (if (:move? options)
        ;; move-message records where the e-mail ends up, and the client flags it on the way.
        (move-message true folder connection-id (int/nth-email-from-folder client n folder) category context)
        (do (int/update-email-folder db message-id folder-name)
            (when-let [flag (let [colors (category-flag-colors db)]
                              (flags/flag-change (get colors (:category-id state)) (get colors category-id)))]
              (some-> (:flag-jobs options)
                      (swap! conj {:message-id message-id :folder folder-name :flag flag :category category})))))
      (t/log! :info ["Gave the stored e-mail" message-id "in" folder-name "the category" category])
      :recategorized)))

(defn- process-nth-email-from-folder
  "Process message number n of a folder opened for bulk reading. Returns :processed, :skipped or :error.
   The Message-ID is read on its own first: an already stored message is recognised from that one
   small header fetch, so re-scanning a folder that is mostly known does not download every body again."
  [client n folder-name folder options {:keys [db] :as context} messages-result]
  (let [connection-id (:connection-id messages-result)]
    (try
      (let [known-message-id (int/nth-message-id-from-folder client n folder)]
        (if (and (some? known-message-id) (int/email-exists? db known-message-id))
          (or
           (when (and (:recategorize-known? options) (some? (:assigned-category-id options)))
             (recategorize-known-email! client n folder-name folder options context connection-id known-message-id))
           (let [location (try (int/fetch-email-location db known-message-id) (catch Throwable _ nil))
                ;; Stored from THIS folder by an earlier run (still here until moved), or a duplicate of an
                ;; e-mail that was stored from another folder or account.
                outcome (if (= folder-name (:folder location)) :skipped-here :skipped-elsewhere)]
            (t/log! :debug ["Email number" n "(" known-message-id ") already in database — skipping (" (name outcome) ")"])
            (when (and (:relocate? options) (= :skipped-elsewhere outcome))
              (relocate-known-email! context known-message-id connection-id folder-name))
            (resolve-parse-failures-safely! db connection-id folder-name nil known-message-id (:known-failures options))
            outcome))
          (let [email-message (int/nth-email-from-folder client n folder)
                {:keys [status]} (incoming-email-workflow email-message connection-id folder options context)]
            (finish-processed-email! db email-message status connection-id folder-name nil options))))
      (catch Exception e
        (t/log! :error ["Skipping email number" n "from folder" folder-name "because it could not be read or processed:" e])
        (record-parse-failure-safely! client db n folder-name folder connection-id e)
        :error))))

(defn- retry-one-failure!
  "Re-read one previously failed message by UID. Returns :processed, :skipped, :gone or :errors."
  [client db folder folder-name connection-id options {:keys [uid] :as failure} context]
  (if (nil? uid)
    ;; Without a UID the message cannot be addressed; the entry stays for information.
    :errors
    (try
      (if-let [email-message (int/email-by-uid-from-folder client uid folder)]
        (let [message-id (-> email-message :email :header :message-id)
              ;; The UID may name another message now: the folder was recreated (another UIDVALIDITY),
              ;; or the recorded Message-ID differs. Then the failed message is not there any more - it
              ;; would be found again under its new UID by the next parse - and this one is left alone.
              other-message? (or (and (some? (:uid-validity failure)) (some? (:uid-validity email-message))
                                      (not= (long (:uid-validity failure)) (long (:uid-validity email-message))))
                                 (and (not (str/blank? (str (:message-id failure)))) (some? message-id)
                                      (not= (:message-id failure) message-id)))]
          (cond
            other-message?
            (do (t/log! :info ["UID" uid "in" folder-name "belongs to another message now - dropping the failure entry without touching it."])
                (resolve-parse-failures-safely! db connection-id folder-name uid nil (:known-failures options))
                :gone)

            (and (some? message-id) (int/email-exists? db message-id))
            (do (resolve-parse-failures-safely! db connection-id folder-name uid message-id (:known-failures options))
                :skipped)

            :else
            (let [{:keys [status]} (incoming-email-workflow email-message connection-id folder options context)]
              (finish-processed-email! db email-message status connection-id folder-name uid options)
              (if (= :processed status) :processed :skipped))))
        (do (t/log! :info ["Message with UID" uid "no longer exists in" folder-name "- dropping its failure entry."])
            (resolve-parse-failures-safely! db connection-id folder-name uid nil (:known-failures options))
            :gone))
      (catch Exception e
        (t/log! :error ["Retrying message with UID" uid "from folder" folder-name "failed again:" e])
        (try (int/record-parse-failure db (assoc failure :error (str (.getMessage e))))
             (catch Throwable _ nil))
        :errors))))

(defn- run-completing!
  "Run body-fn on a background thread and ALWAYS hand a summary to on-complete: a Throwable escaping
   the loop is turned into an aborted summary instead of leaving the run marked as running forever."
  [label on-complete base-summary body-fn]
  (async/thread
    (let [result (try
                   (body-fn)
                   (catch Throwable t
                     (t/log! {:level :error :error t} [label "aborted unexpectedly"])
                     (assoc base-summary :aborted (str "aborted: " (.getMessage t)))))]
      (try (on-complete result)
           (catch Throwable e (t/log! {:level :error :error e} [label "completion callback failed"]))))))

(defn retry-failed-messages!
  "Re-read previously failed messages of one folder by their IMAP UID and run them through the normal
   workflow (categorize, save, optionally move). Runs on a background thread. options are those of
   read-emails-from-folder (:move? :batch-id :assigned-category ... :on-complete); the summary passed
   to :on-complete is {:folder :processed :skipped :gone :errors :examined :remaining 0 :batch-size nil}
   where :gone counts messages that no longer exist on the server (their failure entries are dropped)."
  [connection-data folder-name failures options {:keys [client db] :as context}]
  (let [bulk (int/open-folder-for-bulk-read client connection-data folder-name)
        folder (:folder bulk)
        connection-id (:connection-id bulk)
        options (assoc options :known-failures (known-failures db connection-id folder-name))
        on-complete (or (:on-complete options) (fn [_] nil))
        base {:folder folder-name :message-count (:message-count bulk) :batch-size nil
              :processed 0 :skipped 0 :gone 0 :errors 0 :examined 0 :remaining 0}]
    (run-completing! (str "Retrying failed messages of " folder-name) on-complete base
                     (fn []
                       (let [result (try
                                      (reduce (fn [summary failure]
                                                (if @bulk-work-stopped
                                                  (reduced (assoc summary :aborted "stopped because Plauna is pausing for the switch to MariaDB"))
                                                  (let [outcome (retry-one-failure! client db folder folder-name connection-id options failure context)]
                                                    (-> summary (update outcome inc) (update :examined inc)))))
                                              base
                                              failures)
                                      (finally (int/close-folder-for-bulk-read client bulk)))]
                         (t/log! :info ["Finished retrying" (:examined result) "failed message(s) in" folder-name "-" (:processed result) "new," (:skipped result) "already stored," (:gone result) "gone," (:errors result) "failed again"])
                         result)))
    (count failures)))

(def ^:private batch-move-chunk-size
  "E-mails per database fetch and per IMAP move call: small enough for SQLite's bind-variable limit
   (999 on older builds), large enough to keep the round trips few."
  200)

(defn move-emails-to-category-folders!
  "Move every listed stored e-mail that has a category into that category's IMAP folder on the given
   connection. E-mails without a category stay where they are. Works in chunks over ONE dedicated IMAP
   connection (see int/move-emails-by-id). progress-fn is called with the running summary after every
   chunk; the final summary {:total :uncategorized :moved :in-place :not-found :failed} (merged into
   base-summary) is returned."
  [{:keys [db client]} connection-id message-ids base-summary progress-fn]
  (let [chunks (partition-all batch-move-chunk-size message-ids)
        summary (atom (merge {:total 0 :uncategorized 0 :moved 0 :in-place 0 :not-found 0 :failed 0} base-summary))]
    (doseq [chunk chunks
            :while (not @bulk-work-stopped)
            :let [emails (int/fetch-emails db {:entity :enriched-email :strict true :with-bodies false}
                                           {:where [:in :headers.message-id (vec chunk)]})
                  categorized (filter #(some? (-> % :metadata :category)) emails)
                  moves (mapv (fn [email] {:message-id (-> email :header :message-id) :category (-> email :metadata :category)}) categorized)
                  results (if (seq moves)
                            (try (int/move-emails-by-id client connection-id moves)
                                 (catch Exception e
                                   (t/log! {:level :error :error e} ["Moving a chunk of e-mails on connection" connection-id "failed"])
                                   (repeat (count moves) false)))
                            [])]]
      (swap! summary (fn [current]
                       (reduce (fn [acc result]
                                 (update acc (cond (true? result) :moved
                                                   (= :in-place result) :in-place
                                                   (= :not-found result) :not-found
                                                   :else :failed) inc))
                               (-> current
                                   (update :total + (count moves))
                                   (update :uncategorized + (- (count emails) (count categorized))))
                               results)))
      (progress-fn @summary))
    @summary))

(defn move-parse-batch-emails!
  "Move the categorized e-mails of one parse batch into their category folders: the fix for a batch
   that was parsed with 'move' unchecked."
  [{:keys [db] :as context} batch-id connection-id progress-fn]
  (move-emails-to-category-folders! context connection-id (int/fetch-parse-batch-message-ids db batch-id)
                                    {:batch-id batch-id} progress-fn))

(defn move-folder-emails!
  "Move every stored, categorized e-mail whose recorded location is the given folder into its category
   folder - regardless of which parse run (or the live monitor) stored it."
  [{:keys [db] :as context} connection-id folder progress-fn]
  (move-emails-to-category-folders! context connection-id (int/fetch-categorized-message-ids-in-folder db connection-id folder)
                                    {:folder folder} progress-fn))

(defn- empty-folder-summary [folder-name message-count batch-size]
  {:folder folder-name :message-count message-count :batch-size batch-size
   :processed 0 :skipped 0 :skipped-elsewhere 0 :errors 0 :examined 0 :remaining 0})

(def ^:private prefetch-chunk-size
  "Sequence numbers whose envelopes are fetched with one IMAP command before they are examined."
  100)

(def ^:private consecutive-error-limit
  "Consecutive unreadable messages after which a run gives up: that many failures in a row mean the
   folder or the connection is gone, and going on would record one failure per remaining message."
  50)

(defn- contiguous-runs
  "Split sequence numbers into [from to] pairs of consecutive numbers. The numbers of a date search can
   have gaps, and one FETCH over min..max would then also load the envelopes of every message between."
  [numbers]
  (reduce (fn [runs n]
            (let [[_ to] (peek runs)]
              (if (and (some? to) (= n (inc to)))
                (conj (pop runs) [(first (peek runs)) n])
                (conj runs [n n]))))
          []
          (sort numbers)))

(defn- prefetch-identities-safely! [client folder numbers]
  (doseq [[from to] (contiguous-runs numbers)]
    (try (int/prefetch-message-identities client folder from to)
         (catch Throwable _ nil))))

(defn- process-folder-messages!
  "Walk the sequence numbers of a folder from newest to oldest and process each message, stopping
   early once batch-size messages were newly saved, or when consecutive-error-limit messages in a row
   could not be read (the summary then carries :aborted). Returns the summary map."
  [client folder-name folder options context bulk sequence-numbers summary]
  (let [batch-size (:batch-size options)]
    (loop [remaining-numbers sequence-numbers
           prefetched #{}
           consecutive-errors 0
           summary summary]
      (cond
        (empty? remaining-numbers)
        (assoc summary :remaining 0)

        @bulk-work-stopped
        (assoc summary :remaining (count remaining-numbers) :aborted "stopped because Plauna is pausing for the switch to MariaDB")

        (and (some? batch-size) (>= (:processed summary) batch-size))
        (assoc summary :remaining (count remaining-numbers))

        (>= consecutive-errors consecutive-error-limit)
        (do (t/log! :error [consecutive-errors "consecutive messages of" folder-name "could not be read - the folder or the connection is probably gone. Giving up on this run."])
            (assoc summary :remaining (count remaining-numbers)
                   :aborted (str consecutive-errors " consecutive messages could not be read; the connection to the folder is probably lost")))

        :else
        (let [n (first remaining-numbers)
              prefetched (if (contains? prefetched n)
                           prefetched
                           (let [chunk (take prefetch-chunk-size remaining-numbers)]
                             (prefetch-identities-safely! client folder chunk)
                             (set chunk)))
              outcome (process-nth-email-from-folder client n folder-name folder options context bulk)
              ;; A re-categorized known e-mail is still a known one: it does not count towards the batch.
              counter (case outcome :processed :processed (:skipped :skipped-here :skipped-elsewhere :recategorized) :skipped :errors)]
          (recur (rest remaining-numbers)
                 prefetched
                 (if (= :errors counter) (inc consecutive-errors) 0)
                 (-> summary
                     (update counter inc)
                     (update :examined inc)
                     (cond-> (= :skipped-elsewhere outcome) (update :skipped-elsewhere inc))
                     (cond-> (= :recategorized outcome) (update :recategorized (fnil inc 0))))))))))

(defn- since-date
  "The calendar day a :since-days run reaches back to: that many days before today in the configured zone."
  [days context]
  (.minusDays (java.time.LocalDate/now ^java.time.ZoneId (context-zone-id context)) (long days)))

(defn- sequence-numbers-to-read
  "The sequence numbers a run examines, newest (highest) first: the whole folder, its most recent :limit
   messages or - with :since-days - the messages received within that many days (again capped by :limit).
   Throws when the server cannot answer the date search."
  [client bulk {:keys [limit since-days]} context]
  (let [message-count (:message-count bulk)]
    (if (some? since-days)
      (if (pos? message-count)
        (cond->> (sort > (int/message-numbers-since client (:folder bulk) (since-date since-days context)))
          (some? limit) (take limit))
        [])
      ;; Sequence numbers are 1-based; higher = more recent. With :limit take only the top N, without it
      ;; everything down to 1.
      (let [lowest (if limit (max 1 (- (inc message-count) limit)) 1)]
        (range message-count (dec lowest) -1)))))

(defn read-emails-from-folder
  "Read emails from a folder and process them. Returns the number of messages in the folder.
   Emails are read over a DEDICATED IMAP connection (separate from the IDLE monitor, so the two never
   contend for the same folder/connection) and processed on another thread.

   options may include:
   - :limit N to process only the N most recent messages (the highest sequence numbers) instead of the
     whole folder. The reconnect back-fill uses this so a large mailbox isn't fully re-scanned every
     time; already-saved messages are skipped either way (see incoming-email-workflow), so a bounded
     scan still catches up every genuinely-missed message within the window.
   - :since-days N to process only the messages RECEIVED within the last N days (whole calendar days,
     today included: with 7 on the 14th, everything received since the 7th). This finds e-mails that
     were moved into the folder later - e.g. out of the spam folder - wherever they ended up in the
     folder, while everything already stored is skipped as usual. Combines with :limit and :batch-size.
   - :batch-size N to stop after N messages were NEWLY saved and categorized. Already stored messages
     do not count towards the batch, so repeating the same parse works through a large folder in
     batches of N: each run skips what earlier runs stored and continues with the next N unknown
     messages.
   - :batch-id, an identifier under which every NEWLY saved e-mail is recorded (int/record-parse-batch-email)
     so the run can be reviewed afterwards as a filtered e-mail list.
   - :on-complete, a function called with a summary map once the background thread has finished:
     {:folder :message-count :batch-size :processed :skipped :skipped-elsewhere :errors :examined :remaining}
     where :remaining is the number of (older) messages that were not examined because the batch was
     full and :skipped-elsewhere the part of :skipped that was stored from another folder (duplicates).
     A :since-days run adds :since-days to the summary."
  [connection-data folder-name options {:keys [client db] :as context}]
  (let [bulk (int/open-folder-for-bulk-read client connection-data folder-name)
        folder (:folder bulk)
        message-count (:message-count bulk)
        batch-size (:batch-size options)
        since-days (:since-days options)
        options (cond-> (assoc options :known-failures (known-failures db (:connection-id bulk) folder-name))
                  ;; Flags of re-categorized e-mails that stay in place: applied over one connection after
                  ;; the run instead of one login per e-mail.
                  (:recategorize-known? options) (assoc :flag-jobs (atom [])))
        on-complete (or (:on-complete options) (fn [_] nil))
        ;; Searching can fail (e.g. the connection dropped): the dedicated Store opened above must not leak.
        sequence-numbers (try (sequence-numbers-to-read client bulk options context)
                              (catch Throwable e
                                (int/close-folder-for-bulk-read client bulk)
                                (throw e)))
        to-process (count sequence-numbers)
        summary (cond-> (empty-folder-summary folder-name message-count batch-size)
                  (some? since-days) (assoc :since-days since-days))]
    (if (pos? to-process)
      (do
        (t/log! :info ["There are" message-count "emails in" folder-name "-" to-process "will get processed asynchronously"
                       (if since-days (str "(received in the last " since-days " day(s))") "")
                       (if batch-size (str "(stopping after " batch-size " newly saved emails)") "")])
        ;; A real thread (run-completing! uses async/thread), not async/go: each email does blocking JDBC
        ;; and IMAP work, and a long blocking loop inside a go block would tie up a shared dispatch thread.
        (run-completing! (str "Parsing " folder-name) on-complete summary
                         (fn []
                           (let [result (try
                                          ;; Iterate sequence numbers high -> low. When move? is enabled a processed message is moved
                                          ;; out and expunged, which shifts the sequence numbers of all HIGHER messages down by one.
                                          ;; Going downward means the numbers we have not processed yet are never affected, so no
                                          ;; message is skipped or referenced after it moved. (Sequence numbers are 1-based.)
                                          (process-folder-messages! client folder-name folder options context bulk
                                                                    sequence-numbers summary)
                                          (finally
                                            (int/close-folder-for-bulk-read client bulk)
                                            (when-let [jobs (some-> (:flag-jobs options) deref seq)]
                                              (try (int/apply-flags client (:connection-id bulk) (vec jobs))
                                                   (catch Exception e
                                                     (t/log! {:level :warn :error e} ["Could not set the flags of the re-categorized e-mails in" folder-name]))))))]
                             (t/log! :info ["Finished parsing" folder-name "-" (:processed result) "new," (:skipped result) "already stored,"
                                            (:errors result) "failed," (:remaining result) "not examined" (or (:aborted result) "")])
                             result))))
      (do
        (int/close-folder-for-bulk-read client bulk)
        (t/log! :info [(if since-days
                         (str "No emails were received in " folder-name " within the last " since-days " day(s). Doing nothing.")
                         "There are no emails in the folder. Doing nothing.")])
        (on-complete summary)))
    message-count))
