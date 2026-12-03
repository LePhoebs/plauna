(ns plauna.util.async
  (:require [clojure.core.async :refer [timeout alts!!]])
  (:import [java.util.concurrent ThreadFactory]))

(defn daemon-thread-factory
  "A ThreadFactory for daemon threads named thread-name: they never keep the JVM alive after the
   shutdown hook."
  ^ThreadFactory [^String thread-name]
  (-> (Thread/ofPlatform) (.name thread-name) (.daemon true) (.factory)))

(defmacro fetch-or-timeout!!
  "Blocking. Either fetch a value from the channel or timeout after x milliseconds."
  [chan milliseconds]
  `(let [timeout# (timeout ~milliseconds)
         [value# port#] (alts!! [~chan timeout#])]
     (if (= ~chan port#)
       value#
       :timed-out)))
