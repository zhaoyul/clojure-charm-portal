(ns teamleader-tui.cloud
  (:require [charm.program :as program]
            [teamleader-tui.agent :as agent]))

(defn- request-id []
  (str (java.util.UUID/randomUUID)))

(defn submit-question-cmd
  "创建一对命令：先模拟云端调度器提交请求，再延迟返回远端大模型回答。
  第一个事件记录提交的请求，第二个事件在正常事件循环中返回答案。"
  [teamleader-agent {:keys [project-id project-name]} prompt kind]
  (let [submitted-at (java.util.Date.)
        request-id (request-id)
        delay-ms (+ 900 (rand-int 1400))
        request {:id request-id
                 :project-id project-id
                 :project-name project-name
                 :prompt prompt
                 :kind kind
                 :status :queued
                 :submitted-at submitted-at
                 :delay-ms delay-ms}
        response-fn (fn []
                      (let [answer (if project-id
                                     (agent/ask teamleader-agent project-id prompt)
                                     {:project-id nil
                                      :prompt prompt
                                      :reply (str "云端调度器已收到：" prompt)
                                      :timestamp (java.util.Date.)})]
                        {:type :scheduler-response-received
                         :request-id request-id
                         :project-id project-id
                         :project-name project-name
                         :kind kind
                         :prompt prompt
                         :reply (:reply answer)
                         :timestamp (java.util.Date.)
                         :source :cloud-scheduler
                         :delay-ms delay-ms}))]
    (program/batch
     (program/cmd (fn []
                    {:type :scheduler-request-submitted
                     :request request}))
     (program/cmd (fn []
                    (Thread/sleep delay-ms)
                    (response-fn))))))
