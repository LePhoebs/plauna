(ns plauna.analysis-test
  (:require [clojure.test :refer :all]
            [clojure.string :as s]
            [clojure.java.io :as io]
            [plauna.analysis :as analysis]
            [plauna.util.text-transform :as tt]))

;; Normalization tests

(deftest normalization-1
  (let [res (analysis/normalize (slurp (io/resource "test/normalization/original-text-1.txt")))]
    (is (= (s/trim (slurp (io/resource "test/normalization/normalized-text-1.txt"))) res))))

(deftest normalization-2
  (let [res (analysis/normalize (slurp (io/resource "test/normalization/greek-lorem-ipsum.txt")))]
    (is (= (s/trim (slurp (io/resource "test/normalization/normalized-greek-lorem-ipsum.txt"))) res))))

(deftest training-and-prediction-share-namespaced-features
  (let [email {:header {:subject "Invoice Ready"}
               :participants [{:type :sender :address "Billing@Example.COM"}
                              {:type :receiver :address "me@example.net"}]
               :body [{:mime-type "text/plain"
                       :content (s/join " " (repeat 510 "Payment"))}]
               :metadata {:category-id 7}}
        tokens (analysis/classification-tokens email)
        training-line (analysis/format-training-lines [[(get-in email [:metadata :category-id]) (analysis/training-tokens-text email)]])]
    (is (= ["sender-address:billing@example.com"
            "sender-domain:example.com"
            "subject:invoice"
            "subject:ready"]
           (subvec tokens 0 4)))
    (is (= analysis/max-body-features
           (count (filter #(s/starts-with? % "body:") tokens)))
        "Long bodies are bounded before either training or prediction")
    (is (= (str "7 " (s/join " " tokens) "\n") training-line)
        "The serialized training example contains exactly the prediction features")))

(def ^:private shop-and-friends
  "Training examples: label 1 for the shop's invoices, label 2 for a friend's dinner."
  (str "1 sender-domain:shop.example subject:invoice body:payment\n"
       "2 sender-domain:friends.example subject:dinner body:tomorrow\n"))

(def ^:private invoice-tokens ["sender-domain:shop.example" "subject:invoice" "body:payment"])

(defn- with-temp-file
  "Call (f file) with a new temporary file holding content (nil leaves it empty); it is deleted afterwards."
  [suffix content f]
  (let [file (java.io.File/createTempFile "plauna-test-" suffix)]
    (try (when content (spit file content))
         (f file)
         (finally (io/delete-file file true)))))

(defn- with-trained-model
  "Train model-type on the training lines samples and call (f model-file) with the serialized model;
   progress-fn gets the training's progress events."
  ([samples f] (with-trained-model samples "naive-bayes" (fn [_] nil) f))
  ([samples model-type progress-fn f]
   (with-temp-file ".train" samples
     (fn [training-file]
       (let [trained (first (analysis/train-data [{:language "eng" :file training-file}] model-type progress-fn))]
         (with-temp-file ".bin" nil
           (fn [model-file]
             (with-open [os (io/output-stream model-file)]
               (analysis/serialize-and-write-model! (:model trained) os))
             (f model-file))))))))

(deftest naive-bayes-and-maxent-can-train-the-same-feature-data
  (doseq [model ["naive-bayes" "maxent"]]
    (with-trained-model (str shop-and-friends
                             "1 sender-domain:shop.example subject:receipt body:purchase\n"
                             "1 sender-domain:billing.example subject:invoice body:amount\n"
                             "2 sender-domain:friends.example subject:weekend body:meeting\n"
                             "2 sender-domain:club.example subject:invitation body:party\n")
      model (fn [_] nil)
      (fn [model-file]
        (is (= "1" (:name (analysis/categorize-tokens invoice-tokens model-file)))
            (str model " produces a readable classifier"))))))

(deftest maxent-training-reports-iteration-progress
  (let [events (atom [])]
    (with-temp-file ".train" shop-and-friends
      (fn [training-file]
        (let [trained (analysis/train-data [{:language "eng" :file training-file}] "maxent" #(swap! events conj %))]
          (is (= 1 (count trained)))
          (is (some? (:model (first trained))))
          (is (= {:language "eng" :iteration 0 :iterations analysis/training-iterations}
                 (first @events))
              "Training announces the language before the first iteration")
          (is (some #(and (pos? (:iteration %)) (= "eng" (:language %))) @events)
              "MaxEnt reports finished iterations")
          (is (:done? (last @events)) "The final event marks the end of training"))))))

(deftest training-file-outcomes-counts-samples-and-labels
  (with-temp-file ".train" "1 subject:a body:b\n1 subject:c\n\n2 subject:d\n"
    #(is (= {:samples 3 :labels #{"1" "2"}} (analysis/training-file-outcomes %)))))

(deftest a-failing-language-does-not-abort-the-other-models
  (with-temp-file ".train" shop-and-friends
    (fn [good]
      (with-temp-file ".train" "1 sender-domain:shop.example subject:invoice body:payment\n"
        (fn [single]
          (let [results (analysis/train-data [{:language "eng" :file good} {:language "deu" :file single}] "naive-bayes")]
            (is (= ["eng" "deu"] (mapv :language results)))
            (is (some? (:model (first results))) "The trainable language still yields a model")
            (is (nil? (:model (second results))))
            (is (instance? Exception (:error (second results))) "The single-outcome language reports its error instead of throwing")))))))

(deftest lbfgs-maxent-trains-and-predicts
  (let [events (atom [])]
    (with-trained-model (str shop-and-friends
                             "1 sender-domain:shop.example subject:receipt body:purchase\n"
                             "2 sender-domain:friends.example subject:weekend body:meeting\n")
      "maxent-qn" #(swap! events conj %)
      (fn [model-file]
        (is (= "1" (:name (analysis/categorize-tokens invoice-tokens model-file))))
        (is (= "2" (:name (analysis/categorize-tokens ["sender-domain:friends.example" "subject:dinner"] model-file))))
        (is (not= "1" (:name (analysis/categorize-tokens invoice-tokens model-file #(not= "1" %))))
            "The label of a deleted category never wins")
        (is (:done? (last @events)) "A trainer without iteration callbacks still reports completion")))))

(deftest training-parameters-carry-algorithm-and-threads
  (let [params (analysis/training-parameters "maxent-qn" 4)]
    (is (= "MAXENT_QN" (.getStringParameter params "Algorithm" "")))
    (is (= 4 (.getIntParameter params "Threads" 1))))
  (is (= "MAXENT" (.getStringParameter (analysis/training-parameters "maxent") "Algorithm" "")))
  (is (= "NAIVEBAYES" (.getStringParameter (analysis/training-parameters "naive-bayes") "Algorithm" "")))
  (is (= 1 (.getIntParameter (analysis/training-parameters "maxent") "Threads" 0)) "Single-threaded unless asked otherwise"))

(deftest format-training-lines-skips-unusable-pairs
  (is (= "1 subject:a body:b\n2 subject:c\n"
         (analysis/format-training-lines [[1 "subject:a body:b"] [nil "subject:x"] [2 "subject:c"] [3 ""] [4 nil]]))))

(deftest training-tokens-text-matches-the-classification-tokens
  (let [email {:header {:message-id "m" :subject "Invoice"}
               :participants [{:type :sender :address "shop@example.com"}]
               :body [{:mime-type "text/plain" :content "please pay"}]}]
    (is (= (clojure.string/join " " (analysis/classification-tokens email)) (analysis/training-tokens-text email)))
    (is (clojure.string/includes? (analysis/training-tokens-text email) "sender-domain:example.com"))))

(deftest categorization-models-are-loaded-once-and-reloaded-when-the-file-changes
  (with-trained-model shop-and-friends
    (fn [model-file]
      (let [first-load (analysis/categorizer-for model-file)]
        (is (identical? first-load (analysis/categorizer-for model-file))
            "The deserialized model is reused for the next e-mail instead of being read from disk again")
        (is (= "1" (:name (analysis/categorize-tokens invoice-tokens model-file))))
        (.setLastModified model-file (+ (.lastModified model-file) 5000))
        (is (not (identical? first-load (analysis/categorizer-for model-file)))
            "A replaced model file (new stamp) is loaded afresh"))))
  "Categorizing thousands of e-mails deserializes each model once, not once per e-mail")

(deftest language-detection-never-throws
  (with-redefs [cld.core/detect (fn [_] (throw (RuntimeException. "detector exploded")))]
    (is (= analysis/undetected-language (analysis/detect-language "some text that is long enough"))))
  (is (= analysis/undetected-language (analysis/detect-language "ab")) "Too short to detect")
  (is (nil? (analysis/detect-language nil)))
  "A detector failure marks the language as undetected instead of dropping the e-mail")

(deftest a-failing-categorization-still-yields-the-email
  (with-redefs [analysis/category-for-email (fn [& _] (throw (ex-info "model broken" {})))]
    (let [enriched (analysis/detect-language-and-categorize-email
                    {:header {:message-id "x" :subject "Hello"}
                     :body [{:mime-type "text/plain" :content "Hello world, this is a short english text about invoices."}]
                     :participants []})]
      (is (= "x" (-> enriched :header :message-id)))
      (is (nil? (-> enriched :metadata :category)))
      (is (some? (-> enriched :metadata :language)) "The language was still detected")))
  "An exception in the categorizer must not lose the e-mail in the enrichment pipeline")

(deftest category-scores-list-every-label-most-likely-first-regardless-of-the-threshold
  (with-trained-model (str shop-and-friends "3 sender-domain:club.example subject:training body:saturday\n")
    (fn [model-file]
      (with-redefs [plauna.preferences/categorization-threshold (constantly 1.0)]
        (let [scores (analysis/category-scores-for-tokens invoice-tokens model-file)]
          (is (nil? (:name (analysis/categorize-tokens invoice-tokens model-file))) "Below the threshold nothing is assigned")
          (is (= #{"1" "2" "3"} (set (map :name scores))) "Yet every label still has a score")
          (is (= "1" (:name (first scores))))
          (is (apply >= (map :confidence scores)) "Most likely first")
          (is (< 0.99 (reduce + (map :confidence scores)) 1.01))))
      (is (= [] (analysis/category-scores-for-tokens [] model-file)))))
  (is (= [] (analysis/category-scores-for-tokens ["x"] (java.io.File. "/nonexistent/model.bin")))))

(deftest an-mbox-email-that-is-already-stored-is-not-categorized-again
  (with-redefs [plauna.database/email-exists? (fn [message-id] (= "<stored@x>" message-id))
                analysis/detect-language-and-categorize-event (fn [event] (:payload event))]
    (is (nil? (analysis/handle-enrichment {:type :parsed-enrichable-email :payload {:header {:message-id "<stored@x>"}}}))
        "Re-importing must not overwrite the stored category with the model's guess")
    (is (= :enriched-email (:type (analysis/handle-enrichment {:type :parsed-enrichable-email :payload {:header {:message-id "<new@x>"}}}))))))

(deftest sender-and-from-are-separate-features
  (let [email {:header {:subject "Hallo\u00a0Welt"}
               :participants [{:type :sender :address "bounce@mcsv.net"} {:type :from :address "news@shop.de"}]}
        tokens (set (analysis/classification-tokens email nil))]
    (is (every? tokens ["sender-address:bounce@mcsv.net" "sender-domain:mcsv.net" "from-address:news@shop.de" "from-domain:shop.de"]))
    (is (every? tokens ["subject:hallo" "subject:welt"]) "A no-break space separates words like in the training file")))

(deftest labels-are-category-ids
  (with-redefs-fn {#'analysis/categories-by-id (fn [] {2 {:id 2 :name "7"} 7 {:id 7 :name "Invoices"}})}
    (fn []
      (is (= 7 (:id (analysis/label->category "7"))) "A label is the id of its category, never its name")
      (is (nil? (analysis/label->category "9")) "A deleted category's label resolves to nothing")
      (is (nil? (analysis/label->category "Invoices")))
      (is (nil? (analysis/label->category nil))))))

(deftest stored-scores-need-a-language-and-tokens
  (is (nil? (analysis/category-scores-for-tokens-text "subject:hello" nil)) "No language, no model to ask")
  (is (nil? (analysis/category-scores-for-tokens-text "  " "de")) "No tokens, nothing to score"))

(deftest broken-rtf-yields-no-text-instead-of-an-error
  (is (= "Hello" (s/trim (tt/rtf->string "{\\rtf1\\ansi Hello}"))))
  (is (= "" (tt/rtf->string "{\\rtf1{\\colortbl;\\red0\\green0\\blue0;}\\cf2 Text}")) "A colour beyond the colour table")
  (is (= "" (tt/rtf->string "{\\rtf1 Text}}}}")) "Too many closing braces"))
