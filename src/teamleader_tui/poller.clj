(ns teamleader-tui.poller
  (:require [clojure.core.async :as async]
            [teamleader-tui.agent :as agent]))

(defn start-project-poller!
  "Starts a polling loop per project. Emits events onto `events-ch`."
  [teamleader-agent projects events-ch interval-ms]
  (doseq [project projects]
    (async/go-loop []
      (let [result (agent/fetch-status teamleader-agent (:id project))]
        (async/>! events-ch {:type :project-updated
                             :project-id (:project-id result)
                             :payload result}))
      (async/<! (async/timeout interval-ms))
      (recur))))

(defn refresh-all! [teamleader-agent projects events-ch]
  (doseq [project projects]
    (async/go
      (let [result (agent/fetch-status teamleader-agent (:id project))]
        (async/>! events-ch {:type :project-updated
                             :project-id (:project-id result)
                             :payload result}))))
  :ok)
