(ns plauna.preferences
  (:require
   [clojure.core.cache.wrapped :as w]
   [plauna.settings :as settings]))

(def cache (w/ttl-cache-factory {} :ttl 6000))

(def fetch-fn (atom settings/fetch-setting))

(def converters {clojure.lang.Keyword (fn [^String s] (keyword (cond-> s (.startsWith s ":") (.substring 1))))
                 java.lang.Double (fn [v] (if (instance? Number v) (double v) (Double/parseDouble (str v))))
                 java.lang.Long   (fn [v] (if (instance? Number v) (long v)   (Long/parseLong (str v))))})

(defmacro preference-with-default [property pred default]
  `(let [value# (~pred (@fetch-fn ~property) ~default)
         default-type# (class ~default)
         type# (class value#)]
     (if (= default-type# type#)
       value#
       ((get converters default-type#) value#))))

(defn update-preference [key value]
  (settings/update-setting! key value)
  (w/evict cache key))

(defn log-level [] (w/lookup-or-miss cache
                                     :log-level
                                     (fn [key] (preference-with-default key or :info))))

(defn language-detection-threshold [] (w/lookup-or-miss cache
                                                        :language-detection-threshold
                                                        (fn [key] (preference-with-default key or 0.80))))

(defn categorization-threshold [] (w/lookup-or-miss cache
                                                    :categorization-threshold
                                                    (fn [key] (preference-with-default key or 0.65))))

(defn canonical-categorization-model
  "Normalise both Plauna's stable setting names and the OpenNLP constants stored by older versions."
  [value]
  (case (some-> value str clojure.string/lower-case)
    ("maxent" "max-ent") "maxent"
    ("maxent-qn" "maxent_qn" "maxentqn" "max-ent-qn" "lbfgs" "l-bfgs") "maxent-qn"
    ("naivebayes" "naive-bayes" "naive_bayes") "naive-bayes"
    "naive-bayes"))

(defn categorization-model []
  (w/lookup-or-miss cache
                    :categorization-algorithm
                    (fn [key] (canonical-categorization-model (@fetch-fn key)))))

(defn client-health-check-interval [] (w/lookup-or-miss cache
                                                        :client-health-check-interval
                                                        (fn [key] (preference-with-default key or 60))))

(defn category-folder-scan-interval
  "Seconds between two scans of the category folders for e-mails moved there in a mail client; 0 turns
   the scan off."
  [] (w/lookup-or-miss cache
                       :category-folder-scan-interval
                       (fn [key] (preference-with-default key or 300))))

(defn automatic-training-time [] (w/lookup-or-miss cache
                                                   :automatic-training-time
                                                   (fn [key] (preference-with-default key or "02:00"))))

(defn time-zone [] (w/lookup-or-miss cache
                                    :time-zone
                                    (fn [key] (preference-with-default key or
                                                                       (.getId (java.time.ZoneId/systemDefault))))))

(defn zone-id []
  (try
    (java.time.ZoneId/of (time-zone))
    (catch Exception _ (java.time.ZoneId/systemDefault))))

(defn session-generation
  "Increases whenever the web credentials change; sessions remember the generation they logged in with,
   so a bump ends every session established with the old credentials. Anything that is not a whole
   number counts as generation 0."
  []
  (w/lookup-or-miss cache
                    :session-generation
                    (fn [key]
                      (let [value (@fetch-fn key)]
                        (cond (number? value) (long value)
                              :else (try (Long/parseLong (str value)) (catch Exception _ 0)))))))

(defn- revoked-session-map
  "The sessions a logout ended before their time, as {session-id expiry-millis}."
  [value]
  (if (map? value)
    (into {} (keep (fn [[k v]] (when (number? v) [(name k) (long v)]))) value)
    {}))

(defn session-revoked?
  "True when the session with this id was ended by a logout. The cookie store keeps sessions in the
   browser only, so a copied cookie would otherwise stay valid after the logout until it expires."
  [session-id]
  (and (some? session-id)
       (contains? (w/lookup-or-miss cache :revoked-sessions (fn [key] (revoked-session-map (@fetch-fn key))))
                  (str session-id))))

(defn revoke-session!
  "Remember that the session ended (until expiry-millis, after which it would be refused anyway) and
   forget every entry that has expired, so the list only holds sessions still young enough to matter."
  [session-id expiry-millis]
  (let [now (System/currentTimeMillis)]
    (settings/swap-settings!
     (fn [settings]
       (assoc settings :revoked-sessions
              (into {} (filter (fn [[_ expiry]] (> (long expiry) now)))
                    (assoc (revoked-session-map (:revoked-sessions settings)) (str session-id) (long expiry-millis))))))
    (w/evict cache :revoked-sessions)))

(defn bump-session-generation!
  "End every session: increase the generation in one locked read-change-write (see
   settings/swap-settings!), so two credential changes at once cannot write the same new value."
  []
  (settings/swap-settings! (fn [settings]
                             (update settings :session-generation
                                     (fn [g] (inc (long (cond (number? g) g
                                                              :else (or (parse-long (str g)) 0))))))))
  (w/evict cache :session-generation))

(defn last-successful-training-at []
  (some-> (settings/fetch-setting :last-successful-training-at) str java.time.Instant/parse))

(defn record-successful-training! [instant]
  (settings/update-setting! :last-successful-training-at (str instant)))

(defn model-scores-info
  "When the e-mails were last scored with the model (see the category pages' model suggestions), how
   many got scores, with which model type and training they were made, and whether that run finished:
   {:at Instant-or-nil :emails n-or-nil :model type-or-nil :trained-at string-or-nil :complete? bool}.
   Scores stored before these fields existed count as complete."
  []
  {:at (some-> (settings/fetch-setting :model-scores-at) str java.time.Instant/parse)
   :emails (settings/fetch-setting :model-scores-emails)
   :model (some-> (settings/fetch-setting :model-scores-model) str)
   :trained-at (some-> (settings/fetch-setting :model-scores-trained-at) str)
   :complete? (not (false? (settings/fetch-setting :model-scores-complete)))})

(defn record-model-scores-started!
  "A scoring run starts replacing the stored scores: until it finishes they are incomplete."
  []
  (settings/update-settings! {:model-scores-complete false}))

(defn record-model-scores!
  "A scoring run finished at instant with scores for scored-emails e-mails, made with the given model
   type and training (the training's time as a string, or nil); complete? is false when some pages could
   not be stored."
  [instant scored-emails model trained-at complete?]
  (settings/update-settings! {:model-scores-at (str instant) :model-scores-emails scored-emails
                              :model-scores-model model :model-scores-trained-at trained-at
                              :model-scores-complete (boolean complete?)}))

(def ui-languages
  "The interface language setting: follow the browser, or always German or English."
  #{"auto" "de" "en"})

(defn ui-language
  "The interface language setting: \"auto\" (follow the browser), \"de\" or \"en\"."
  []
  (w/lookup-or-miss cache :ui-language
                    (fn [key] (let [value (some-> (@fetch-fn key) str)]
                                (if (contains? ui-languages value) value "auto")))))
