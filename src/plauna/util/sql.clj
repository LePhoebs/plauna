(ns plauna.util.sql
  "LIKE helpers for the query builders in plauna.application."
  (:require [clojure.string :as str]))

(defn escape-like
  "Escape LIKE wildcards (% and _) and the escape character itself so user input matches literally.
   Paired with an explicit ESCAPE '\\' in the LIKE expression (see like-contains)."
  [text]
  (str/replace (str text) #"([\\%_])" "\\\\$1"))

(defn like-contains
  "A honeysql LIKE condition matching rows whose column contains text literally."
  [column text]
  [:like column [:escape (str "%" (escape-like text) "%") "\\"]])
