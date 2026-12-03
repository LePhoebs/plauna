(ns plauna.preferences
  (:require
   [clojure.core.cache.wrapped :as w]
   [clojure.string :as str]
   [plauna.settings :as settings]))

(def cache
  "The settings read in the last few seconds: a page reads several of them, and some are read on every
   request."
  (w/ttl-cache-factory {} :ttl 6000))

(defn- setting
  "A setting from settings.json, its default (see settings/default) when it has none."
  [k]
  (w/lookup-or-miss cache k #(let [v (settings/fetch-setting %)] (if (nil? v) (settings/default %) v))))

;; settings.json stores what the preferences form sent; a hand-edited file may hold numbers as strings.
(defn- as-double [v] (if (number? v) (double v) (Double/parseDouble (str v))))
(defn- as-long [v] (if (number? v) (long v) (Long/parseLong (str v))))

(defn update-preference [key value]
  (settings/update-setting! key value)
  (w/evict cache key))

(defn log-level
  "The log level as a keyword; a stored \":debug\" (as Selmer serializes a keyword) counts as :debug."
  []
  (keyword (str/replace-first (str (setting :log-level)) #"^:" "")))

(defn language-detection-threshold [] (as-double (setting :language-detection-threshold)))

(defn categorization-threshold [] (as-double (setting :categorization-threshold)))

(defn canonical-categorization-model
  "Normalise both Plauna's stable setting names and the OpenNLP constants stored by older versions."
  [value]
  (case (some-> value str str/lower-case)
    ("maxent" "max-ent") "maxent"
    ("maxent-qn" "maxent_qn" "maxentqn" "max-ent-qn" "lbfgs" "l-bfgs") "maxent-qn"
    ("naivebayes" "naive-bayes" "naive_bayes") "naive-bayes"
    "naive-bayes"))

(defn categorization-model [] (canonical-categorization-model (setting :categorization-algorithm)))

(defn client-health-check-interval [] (as-long (setting :client-health-check-interval)))

(defn category-folder-scan-interval
  "Seconds between two scans of the category folders for e-mails moved there in a mail client; 0 turns
   the scan off."
  []
  (as-long (setting :category-folder-scan-interval)))

(defn automatic-training-time [] (str (setting :automatic-training-time)))

(defn time-zone [] (str (setting :time-zone)))

(defn zone-id []
  (try
    (java.time.ZoneId/of (time-zone))
    (catch Exception _ (java.time.ZoneId/systemDefault))))

(defn session-generation
  "Increases whenever the web credentials change; sessions remember the generation they logged in with,
   so a bump ends every session established with the old credentials. Anything that is not a whole
   number counts as generation 0."
  []
  (let [value (setting :session-generation)]
    (if (number? value) (long value) (or (parse-long (str value)) 0))))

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
       (contains? (revoked-session-map (setting :revoked-sessions)) (str session-id))))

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
  (let [s (settings/load-settings)]
    {:at (some-> (:model-scores-at s) str java.time.Instant/parse)
     :emails (:model-scores-emails s)
     :model (some-> (:model-scores-model s) str)
     :trained-at (some-> (:model-scores-trained-at s) str)
     :complete? (not (false? (:model-scores-complete s)))}))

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
  (let [value (some-> (setting :ui-language) str)]
    (if (contains? ui-languages value) value "auto")))
