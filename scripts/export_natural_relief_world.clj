(require '[clojure.string :as str] '[settlement.landscape :as l] '[settlement.layout :as layout])
;; The server-only layout exports terrain and objects. Full layouts additionally
;; provide visual decorations for the same CSV format.
(def decorations
  (or (some-> (ns-resolve 'settlement.layout 'decorations) deref) {}))

(let [items (merge decorations layout/initial-objects)
      rows (for [[x y :as p] (sort (keys items))]
             (str x "," y "," (name (items p))))]
  (spit (or (first *command-line-args*) ".relief-v642-world.csv")
        (str (str/join "\n" rows) "\n")))
