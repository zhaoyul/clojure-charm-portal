(ns teamleader-tui.agent)

(defprotocol TeamleaderAgent
  (list-projects [this])
  (fetch-status [this project-id])
  (ask [this project-id prompt]))

(defn- seed-project [p]
  (merge {:status :unknown
          :progress 0
          :summary "No updates yet"
          :risk nil
          :next-step "Waiting for first poll"
          :last-updated nil
          :latest-question nil
          :latest-response nil}
         p))

(defrecord MockAgent [projects]
  TeamleaderAgent
  (list-projects [_]
    (mapv seed-project (vals @projects)))
  (fetch-status [_ project-id]
    (let [step (+ 12 (rand-int 18))]
      (swap! projects
             update project-id
             (fn [p]
               (let [p (seed-project p)
                     progress (min 100 (+ (or (:progress p) 0) step))
                     status (cond
                              (>= progress 100) :done
                              (>= progress 80) :review
                              (>= progress 45) :running
                              :else :planning)
                     summary (case status
                               :done "Work completed and ready to ship"
                               :review "Awaiting review and final verification"
                               :running "Implementation is in progress"
                               :planning "Planning and coordination in progress"
                               "No updates yet")]
                 (assoc p
                        :status status
                        :progress progress
                        :summary summary
                        :risk (when (= status :review) "Needs confirmation from reviewers")
                        :next-step (case status
                                     :done "Close task and notify stakeholders"
                                     :review "Review feedback and finalize"
                                     :running "Continue implementation"
                                     :planning "Clarify scope and dependencies"
                                     "Wait for first update")
                        :last-updated (java.util.Date.)))))
      (seed-project (get @projects project-id))))
  (ask [_ project-id prompt]
    (let [project (seed-project (get @projects project-id))
          reply (cond
                  (re-find #"(?i)progress" prompt)
                  (format "%s is %d%% complete and currently %s."
                          (:name project)
                          (:progress project)
                          (name (:status project)))

                  (re-find #"(?i)block" prompt)
                  (if-let [risk (:risk project)]
                    (str "Current blocker: " risk)
                    "No blocker reported right now.")

                  (re-find #"(?i)next" prompt)
                  (str "Next step: " (:next-step project))

                  :else
                  (format "Status for %s: %s (%d%%)."
                          (:name project)
                          (name (:status project))
                          (:progress project)))]
      {:project-id project-id
       :prompt prompt
       :reply reply
       :timestamp (java.util.Date.)})))

(defn mock-agent [projects]
  (->MockAgent (atom (into {} (map (juxt :id seed-project) projects)))))
