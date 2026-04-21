(ns teamleader-tui.model)

(def default-state
  {:projects []
   :selected-idx 0
   :view :list
   :loading? false
   :error nil
   :messages []})

(defn selected-project [state]
  (get-in state [:projects (:selected-idx state)]))

(defn clamp-selected-index [state]
  (let [n (count (:projects state))]
    (update state :selected-idx
            (fn [idx]
              (cond
                (zero? n) 0
                (< idx 0) 0
                (>= idx n) (dec n)
                :else idx)))))

(defn upsert-project [state project]
  (let [projects (:projects state)
        idx (first (keep-indexed (fn [i p]
                                   (when (= (:id p) (:id project)) i))
                                 projects))]
    (if idx
      (assoc-in state [:projects idx] (merge (nth projects idx) project))
      (update state :projects conj project))))

(defn append-message [state message]
  (update state :messages conj message))
