(ns teamleader-tui.update
  (:require [teamleader-tui.model :as model]))

(defn handle-event [state event]
  (case (:type event)
    :init (-> state
              (assoc :projects (:projects event))
              model/clamp-selected-index)

    :select-next (model/clamp-selected-index (update state :selected-idx inc))
    :select-prev (model/clamp-selected-index (update state :selected-idx dec))

    :show-list (assoc state :view :list)
    :show-detail (assoc state :view :detail)

    :quit (assoc state :quit? true)

    :project-updated (-> state
                         (model/upsert-project (:payload event))
                         (assoc :loading? false))

    :set-loading (assoc state :loading? (:value event))
    :set-error (assoc state :error (:error event))
    :append-message (model/append-message state (:message event))

    state))
