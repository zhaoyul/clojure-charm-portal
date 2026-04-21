(ns teamleader-tui.storage
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]))

(defn load-projects [path]
  (let [f (io/file path)]
    (if (.exists f)
      (:projects (edn/read-string (slurp f)))
      [])))

(defn save-projects! [path projects]
  (spit path (pr-str {:projects projects})))
