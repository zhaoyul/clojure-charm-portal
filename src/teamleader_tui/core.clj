(ns teamleader-tui.core
  (:gen-class)
  (:require [teamleader-tui.app :as app]))

(defn -main [& args]
  (apply app/-main args))
