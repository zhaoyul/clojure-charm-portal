(ns teamleader-tui.ui
  (:require [teamleader-tui.view :as view]))

(defn clear-screen! []
  (print "\u001b[2J\u001b[H"))

(defn render! [state]
  (clear-screen!)
  (println (view/render state))
  (flush))

(defn command->event [cmd]
  (case cmd
    "" {:type :show-detail}
    "j" {:type :select-next}
    "k" {:type :select-prev}
    "r" {:type :refresh-current}
    "a" {:type :refresh-all}
    "d" {:type :show-detail}
    "l" {:type :show-list}
    "q" {:type :quit}
    {:type :noop}))
