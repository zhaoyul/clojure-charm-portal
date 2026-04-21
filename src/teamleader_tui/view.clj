(ns teamleader-tui.view
  (:require [clojure.string :as str]
            [teamleader-tui.model :as model]))

(defn- status-line [{:keys [name status progress summary last-updated]} selected?]
  (str (if selected? ">" " ")
       " "
       (format "%-18s" name)
       "  "
       (format "%-10s" (clojure.core/name (or status :unknown)))
       "  "
       (format "%3s%%" (or progress 0))
       "  "
       (or summary "")
       (when last-updated
         (str "  @" last-updated))))

(defn render-list [state]
  (let [projects (:projects state)
        selected (:selected-idx state)]
    (str/join
     "\n"
     (concat
      [(str "Teamleader Monitor - " (count projects) " project(s)")
       ""
       "j/k or arrows: move   Enter: detail   r: refresh   a: refresh all   q: quit"
       ""]
      (map-indexed (fn [idx p]
                     (status-line p (= idx selected)))
                   projects)
      [""]
      (when-let [err (:error state)]
        [(str "Error: " err)])))))

(defn render-detail [state]
  (if-let [p (model/selected-project state)]
    (str/join
     "\n"
     [(str "Project: " (:name p))
      (str "ID: " (:id p))
      (str "Status: " (clojure.core/name (:status p)))
      (str "Progress: " (or (:progress p) 0) "%")
      (str "Summary: " (or (:summary p) ""))
      (str "Risk: " (or (:risk p) "none"))
      (str "Next step: " (or (:next-step p) ""))
      ""
      "p: ask progress   t: ask status   b: ask blockers   n: ask next step   esc: back"
      ""])
    "No project selected"))

(defn render [state]
  (case (:view state)
    :detail (render-detail state)
    (render-list state)))
