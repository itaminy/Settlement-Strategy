(ns settlement.protocol
  (:require [clojure.edn :as edn])
  (:import [java.io PushbackReader StringReader]))

(defn read-message [message]
  (let [reader (PushbackReader. (StringReader. message))
        eof (Object.)
        options {:eof eof}
        request (edn/read options reader)]
    (when-not (and (map? request)
                   (identical? eof (edn/read options reader)))
      (throw (ex-info "Expected one EDN request map" {})))
    request))

(defn write-message [message]
  (pr-str message))
