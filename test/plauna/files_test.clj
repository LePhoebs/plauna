(ns plauna.files-test
  (:require [clojure.test :refer :all]
            [clojure.java.io :as io]
            [plauna.files :as files]
            [clojure.core.async :refer [<!! chan close!]])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn resource->is [resource-path]
  (io/input-stream (io/resource resource-path)))

(deftest model-file-is-published-only-after-a-successful-write
  (let [temp-dir (.toFile (Files/createTempDirectory "plauna-model-test-" (make-array FileAttribute 0)))]
    (try
      (with-redefs [files/file-dir (fn [] (.getAbsolutePath temp-dir))]
        (let [target (files/model-file "deu")]
          (spit target "old model")
          (files/write-model-file-atomically!
           "deu"
           (fn [os]
             (.write os (.getBytes "new model"))
             (is (= "old model" (slurp target))
                 "Readers keep seeing the complete old model while the replacement is written")))
          (is (= "new model" (slurp target))))
        (let [target (files/model-file "eng")]
          (spit target "working model")
          (is (thrown-with-msg? Exception #"serialization failed"
                                (files/write-model-file-atomically!
                                 "eng"
                                 (fn [os]
                                   (.write os (.getBytes "partial model"))
                                   (throw (ex-info "serialization failed" {}))))))
          (is (= "working model" (slurp target))
              "A failed serialization leaves the previous model untouched")))
      (finally
        (doseq [file (reverse (file-seq temp-dir))]
          (io/delete-file file true)))))
  "Training never exposes a partially written model to categorization")

(deftest categorization-model-families-are-kept-side-by-side
  (let [temp-dir (.toFile (Files/createTempDirectory "plauna-model-family-test-" (make-array FileAttribute 0)))]
    (try
      (with-redefs [files/file-dir (fn [] (.getAbsolutePath temp-dir))]
        (let [legacy (files/model-file "deu")]
          (spit legacy "legacy-naive-bayes")
          (is (= (.getAbsolutePath legacy)
                 (.getAbsolutePath (files/model-file "deu" "naive-bayes")))
              "An existing pre-migration Naive Bayes model remains usable")
          (files/write-model-file-atomically! "deu" "maxent"
                                              #(.write % (.getBytes "maxent")))
          (files/write-model-file-atomically! "deu" "naive-bayes"
                                              #(.write % (.getBytes "new-naive-bayes")))
          (is (= "maxent" (slurp (files/model-file "deu" "maxent"))))
          (is (= "new-naive-bayes" (slurp (files/model-file "deu" "naive-bayes"))))
          (is (= "legacy-naive-bayes" (slurp legacy))
              "Training either family never overwrites the legacy fallback file")))
      (finally
        (doseq [file (reverse (file-seq temp-dir))]
          (io/delete-file file true))))))

(deftest read-single-item-mbox
  (let [test-chan (chan 20)]
    (files/read-emails-from-mbox (resource->is "test/email_corpus/test-email-1.mbox") test-chan)
    (close! test-chan)
    (loop [result (<!! test-chan)
           results []]
      (if (nil? result)
        (is (= 1 (count results)))
        (recur (<!! test-chan) (conj results result))))))

(deftest read-larger-mbox
  (let [test-chan (chan 20)]
    (files/read-emails-from-mbox (resource->is  "test/email_corpus/weird-mbox.mbox") test-chan)
    (close! test-chan)
    (loop [result (<!! test-chan)
           results []]
      (if (nil? result)
        (is (= 17 (count results)))
        (recur (<!! test-chan) (conj results result))))))

(deftest parse-config-with-explicit-config
  "The selected config file supplies base values, but another explicit CLI value still wins."
  (let [config-file (files/parse-config-from-cli-arguments ["--config-file" "./resources/test/test.edn"
                                                            "--server-port" "6060"])]
    (is (and (= 6060 (-> config-file :server :port)) (= "./tmp/" (:data-folder config-file))))))

(deftest config-precedence-is-cli-then-environment-then-file-then-defaults
  (with-redefs [files/config-from-file (fn [_] {:server {:port 4000 :bind "127.0.0.1"}
                                                :data-folder "/from/file"
                                                :file-only true})]
    (binding [plauna.files/system-env (fn [key]
                                        (get {"SERVER_PORT" "5000"
                                              "DATA_FOLDER" "/from/environment"}
                                             key))]
      (let [config (files/parse-config-from-cli-arguments
                    ["--config-file" "test.edn" "--server-port" "6000"])]
        (is (= 6000 (get-in config [:server :port])) "CLI wins over the environment and file")
        (is (= "/from/environment" (:data-folder config)) "Environment wins over the file")
        (is (= "127.0.0.1" (get-in config [:server :bind])) "Nested unrelated file values survive")
        (is (true? (:file-only config)))))))

(deftest parse-config-with-arguments
  "If --data-folder and --server-port arguments are given, they must be used."
  (let [config-file (files/parse-config-from-cli-arguments ["--server-port" "8081" "--data-folder" "/dev/null"])]
    (is (and (= 8081 (-> config-file :server :port)) (= "/dev/null" (:data-folder config-file))))))

(deftest parse-config-default
  "If no arguments are given, use the default config"
  (let [config-file (files/parse-config-from-cli-arguments [])]
    (is (and (= 8080 (-> config-file :server :port)) (= "/var/lib/plauna/" (:data-folder config-file))))))

(deftest env-variables-override-defaults
  "Environment variablles override defaults."
  (binding [plauna.files/system-env (fn [key] (get {"SERVER_PORT" "3000" "DATA_FOLDER" "/var/test"} key))]
    (let [config-file (files/parse-config-from-cli-arguments [])]
      (is (and (= 3000 (-> config-file :server :port)) (= "/var/test" (:data-folder config-file)))))))

(deftest cli-arguments-override-env-variables
  "Cli arguments override environment variablles."
  (binding [plauna.files/system-env (fn [key] (get {"SERVER_PORT" "3000" "DATA_FOLDER" "/var/test"} key))]
    (let [config-file (files/parse-config-from-cli-arguments ["--server-port" "4000" "--data-folder" "/var/test2"])]
      (is (and (= 4000 (-> config-file :server :port)) (= "/var/test2" (:data-folder config-file)))))))

(deftest training-file-names-round-trip-any-language-code
  (is (= "eng" (files/file-language "train-eng.train")))
  (is (= "zh-cn" (files/file-language "train-zh-cn.train"))
      "The language is read up to the suffix, not as a fixed three characters")
  (is (nil? (files/file-language "train-eng-maxent.bin")) "Model files are no training files")
  (is (nil? (files/file-language "something-else.train")))
  (is (nil? (files/file-language ".train-eng.train-123.tmp"))))

(deftest mbox-bytes-reach-the-parser-unchanged
  ;; A Latin-1 body byte (0xE4, ä) must not be replaced by U+FFFD before the MIME parser applies the
  ;; declared charset.
  (let [raw (str "From sender@example.com Mon Jan  1 00:00:00 2024\r\nFrom: sender@example.com\r\nSubject: Umlaut\r\nContent-Type: text/plain; charset=iso-8859-1\r\n\r\nGrüße\r\n")
        bytes (.getBytes raw "ISO-8859-1")
        test-chan (chan 20)]
    (files/read-emails-from-mbox (java.io.ByteArrayInputStream. bytes) test-chan)
    (close! test-chan)
    (let [event (<!! test-chan)
          payload ^bytes (:payload event)]
      (is (some? event))
      (is (= (seq bytes) (seq payload)) "Every byte of the message is passed through unchanged")))
  "8-bit bodies in an mbox are decoded with their own charset, not mangled as UTF-8")
