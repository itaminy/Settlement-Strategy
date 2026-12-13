(ns settlement.resources)

(defn resource? [kind]
  (contains? #{:wood :stone} kind))
