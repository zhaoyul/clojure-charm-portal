(ns teamleader-tui.agent)

(defprotocol TeamleaderAgent
  (list-projects [this])
  (fetch-status [this project-id])
  (ask [this project-id prompt]))

(defn- seed-project [p]
  (merge {:status :unknown
          :progress 0
          :summary "暂无更新"
          :risk nil
          :next-step "等待首次轮询"
          :last-updated nil
          :latest-question nil
          :latest-response nil}
         p))

(defn- status-text [status]
  (case status
    :done "完成"
    :review "评审中"
    :running "进行中"
    :planning "规划中"
    :blocked "阻塞"
    :error "错误"
    :unknown "未知"
    (name status)))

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
                               :done "工作已完成，可交付"
                               :review "等待评审与最终确认"
                               :running "实现进行中"
                               :planning "规划与协调进行中"
                               "暂无更新")]
                 (assoc p
                        :status status
                        :progress progress
                        :summary summary
                        :risk (when (= status :review) "需要评审确认")
                        :next-step (case status
                                     :done "关闭任务并通知相关方"
                                     :review "查看反馈并完成收尾"
                                     :running "继续实施"
                                     :planning "明确范围和依赖"
                                     "等待首次更新")
                        :last-updated (java.util.Date.)))))
      (seed-project (get @projects project-id))))
  (ask [_ project-id prompt]
    (let [project (seed-project (get @projects project-id))
          reply (cond
                  (re-find #"(?i)progress" prompt)
                  (format "%s 已完成 %d%%，当前状态为 %s。"
                          (:name project)
                          (:progress project)
                          (status-text (:status project)))

                  (re-find #"(?i)block" prompt)
                  (if-let [risk (:risk project)]
                    (str "当前阻塞：" risk)
                    "目前没有报告阻塞。")

                  (re-find #"(?i)next" prompt)
                  (str "下一步：" (:next-step project))

                  :else
                  (format "%s 的状态：%s（%d%%）。"
                          (:name project)
                          (status-text (:status project))
                          (:progress project)))]
      {:project-id project-id
       :prompt prompt
       :reply reply
       :timestamp (java.util.Date.)})))

(defn mock-agent [projects]
  (->MockAgent (atom (into {} (map (juxt :id seed-project) projects)))))
