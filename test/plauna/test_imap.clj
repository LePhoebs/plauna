(ns plauna.test-imap
  "A throwaway IMAP server (GreenMail) for tests."
  (:import (com.icegreen.greenmail.util GreenMail ServerSetupTest)))

(defmacro with-greenmail
  "Run body with sym bound to a started GreenMail IMAP server that has the user (password \"secret\"),
   and stop the server afterwards."
  [[sym user] & body]
  `(let [~sym (doto (GreenMail. ServerSetupTest/IMAP) (.start))]
     (try
       (.setUser ~sym ~user "secret")
       ~@body
       (finally (.stop ~sym)))))
