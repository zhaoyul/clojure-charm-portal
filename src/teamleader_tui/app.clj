(ns teamleader-tui.app
  (:require
   [charm.ansi.width :as w]
   [charm.components.help :as help]
   [charm.components.list :as item-list]
   [charm.message :as msg]
   [charm.program :as program]
   [charm.style.border :as border]
   [charm.style.core :as style]
   [clojure.string :as str]
   [teamleader-tui.agent :as agent]
   [teamleader-tui.cloud :as cloud]
   [teamleader-tui.storage :as storage]))

(def default-projects
  [{:id "proj-a" :name "项目A"}
   {:id "proj-b" :name "项目B"}
   {:id "proj-c" :name "项目C"}])

(def poll-interval-ms 5000)
(def detail-scroll-step 4)
(def pages [:dashboard :ask :jobs :answers])

(def title-style
  (style/style :fg style/cyan :bold true))

(def subtitle-style
  (style/style :fg 240))

(def label-style
  (style/style :fg 248))

(def value-style
  (style/style :fg style/white))

(def accent-style
  (style/style :fg style/green :bold true))

(def warning-style
  (style/style :fg style/yellow :bold true))

(def help-bindings
  (help/from-pairs
   "tab" "切换页面"
   "esc" "返回仪表盘"
   "Enter/t" "询问状态"
   "p" "询问进度"
   "b" "询问阻塞"
   "n" "询问下一步"
   "r" "刷新所选项目"
   "a" "刷新全部项目"
   "pgup/pgdown" "滚动详情"
   "ctrl+u/d" "滚动详情"
   "?" "切换帮助"
   "q" "退出"))

(defn- page-label [page]
  (case page
    :dashboard "仪表盘"
    :ask "云端提问"
    :jobs "云端任务"
    :answers "远端回答"
    (name page)))

(defn- base-project [p]
  (merge {:status :unknown
          :progress 0
          :summary "暂无更新"
          :risk nil
          :next-step "等待首次更新"
          :last-updated nil
          :latest-question nil
          :latest-response nil}
         p))

(defn- ordered-projects [state]
  (mapv #(get-in state [:projects %]) (:order state)))

(defn- status-label [status]
  (case (or status :unknown)
    :done "完成"
    :blocked "阻塞"
    :error "错误"
    :running "进行中"
    :review "评审中"
    :planning "规划中"
    :unknown "未知"
    (name (or status :unknown))))

(defn- status-icon [status]
  (case status
    :done "✓"
    :blocked "!"
    :error "✗"
    :running "…"
    :review "↻"
    :planning "⋯"
    :unknown "?"
    "•"))

(defn- truncate [s n]
  (let [s (str s)]
    (if (<= (count s) n)
      s
      (str (subs s 0 (max 0 (dec n))) "…"))))

(defn- project->item [project]
  {:title (format "%s %-18s %3d%% %s"
                  (status-icon (:status project))
                  (truncate (:name project) 18)
                  (or (:progress project) 0)
                  (truncate (or (:summary project) "") 28))
   :data (:id project)})

(declare wide-layout?)

(defn- list-height [term-width term-height]
  (if (wide-layout? term-width)
    (max 7 (- term-height 12))
    (max 7 (quot (max 0 (- term-height 14)) 2))))

(defn- left-width [term-width]
  (max 36 (min 60 (quot term-width 2))))

(defn- details-width [term-width]
  (max 28 (- term-width (left-width term-width) 4)))

(defn- list-width [term-width]
  (if (wide-layout? term-width)
    (left-width term-width)
    (max 24 (- term-width 4))))

(defn- wide-layout? [term-width]
  (>= term-width 100))

(defn- help-width [term-width]
  (max 40 (min 90 (- term-width 6))))

(defn- detail-width [term-width]
  (if (wide-layout? term-width)
    (details-width term-width)
    (max 32 (- term-width 4))))

(defn- detail-height [term-width term-height]
  (if (wide-layout? term-width)
    (list-height term-width term-height)
    (max 8 (- term-height (list-height term-width term-height) 14))))

(defn- wrap-text [text width]
  (let [width (max 1 width)]
    (mapcat (fn [paragraph]
              (if (str/blank? paragraph)
                [""]
                (loop [words (str/split paragraph #"\s+")
                       line ""
                       acc []]
                  (if (empty? words)
                    (cond-> acc (not (str/blank? line)) (conj line))
                    (let [word (first words)
                          candidate (if (str/blank? line) word (str line " " word))]
                      (if (or (str/blank? line)
                              (<= (count candidate) width))
                        (recur (rest words) candidate acc)
                        (recur words "" (cond-> acc (not (str/blank? line)) (conj line)))))))))
            (str/split (str text) #"\n"))))

(defn- make-project-list [state]
  (item-list/item-list (mapv project->item (ordered-projects state))
                       :height (list-height (:term-width state) (:term-height state))
                       :width (list-width (:term-width state))
                       :title "项目"
                       :cursor (:selected-idx state)
                       :cursor-prefix "> "
                       :item-prefix "  "))

(defn- selected-project-id [state]
  (nth (:order state) (:selected-idx state) nil))

(defn- selected-project [state]
  (some-> (selected-project-id state) (:projects state)))

(defn- append-event [state event]
  (update state :events (fn [xs] (->> (conj (vec xs) event) (take-last 30) vec))))

(defn- append-request [state request]
  (update state :requests (fn [xs] (->> (conj (vec xs) request) (take-last 40) vec))))

(defn- append-answer [state answer]
  (update state :answers (fn [xs] (->> (conj (vec xs) answer) (take-last 40) vec))))

(defn- format-timestamp [d]
  (when d
    (.format (java.text.SimpleDateFormat. "yyyy-MM-dd HH:mm:ss") d)))

(defn- init-state [projects]
  (let [projects (mapv base-project projects)
        order (mapv :id projects)
        project-map (into {} (map (juxt :id identity) projects))]
    {:projects project-map
     :order order
     :selected-idx 0
     :project-list nil
     :term-width 120
     :term-height 32
     :show-full-help? false
     :detail-scroll 0
     :page :dashboard
     :ask-text ""
     :requests []
     :answers []
     :events []
     :poll-interval-ms poll-interval-ms
     :help (help/help help-bindings :width (help-width 120))}))

(defn- rebuild-list [state]
  (assoc state :project-list (make-project-list state)))

(defn- project-refresh-cmd [teamleader-agent project-id delay-ms]
  (program/cmd
   (fn []
     (when (pos? delay-ms)
       (Thread/sleep delay-ms))
     {:type :project-updated
      :project-id project-id
      :payload (agent/fetch-status teamleader-agent project-id)})))

(defn- project-ask-cmd [teamleader-agent project-id prompt kind]
  (program/cmd
   (fn []
     {:type :project-asked
      :project-id project-id
      :kind kind
      :prompt prompt
      :payload (agent/ask teamleader-agent project-id prompt)})))

(defn- refresh-all-cmd [teamleader-agent state]
  (apply program/batch
         (map #(project-refresh-cmd teamleader-agent % 0) (:order state))))

(defn- refresh-selected-cmd [teamleader-agent state]
  (when-let [project-id (selected-project-id state)]
    (project-refresh-cmd teamleader-agent project-id 0)))

(defn- detail-content-lines [state]
  (if-let [project (selected-project state)]
    (let [events (->> (:events state)
                      (filter #(= (:project-id %) (:id project)))
                      (take-last 5))]
      [(style/render title-style (:name project))
       (style/render subtitle-style (:id project))
       ""
       (str (style/render label-style "状态：")
            (style/render value-style (status-label (:status project))))
       (str (style/render label-style "进度：")
            (style/render value-style (str (or (:progress project) 0) "%")))
       (str (style/render label-style "摘要：")
            (style/render value-style (or (:summary project) "")))
       (str (style/render label-style "风险：")
            (style/render value-style (or (:risk project) "无")))
       (str (style/render label-style "下一步：")
            (style/render value-style (or (:next-step project) "")))
       (str (style/render label-style "更新时间：")
            (style/render value-style (or (format-timestamp (:last-updated project)) "未更新")))
       ""
       (style/render title-style "最近回复")
       (if (seq events)
         (str/join "\n"
                   (map (fn [e]
                          (let [kind (name (:kind e))
                                resp (or (get-in e [:payload :reply])
                                         (get-in e [:payload :summary])
                                         "")]
                            (str "- [" kind "] " (truncate resp 76))))
                        events))
         (style/render subtitle-style "暂无最近交互"))])
    [(style/render title-style "未选择项目")] ))

(defn- scroll-lines [lines offset height]
  (let [lines (vec lines)
        total (count lines)
        offset (max 0 (min offset (max 0 (- total height))))
        visible (subvec lines offset (min total (+ offset height)))
        top? (zero? offset)
        bottom? (< (+ offset height) total)]
    {:lines visible
     :offset offset
     :total total
     :top? top?
     :bottom? bottom?}))

(defn- render-detail-panel [state width height]
  (let [body-width (max 24 (- width 4))
        rendered (mapcat #(wrap-text % body-width) (detail-content-lines state))
        {:keys [lines offset total top? bottom?]} (scroll-lines rendered (:detail-scroll state) height)
        header (format "详情%s"
                       (cond
                         (and top? bottom?) ""
                         top? (format "  ↓ 还有 %d 行" (max 0 (- total height)))
                         bottom? (format "  ↑ 已上 %d 行" offset)
                         :else (format "  ↑%d ↓%d" offset (max 0 (- total (+ offset height))))))
        content-lines (concat [(style/render subtitle-style header)
                               ""]
                              lines
                              (when bottom? [(style/render subtitle-style "▼ 还有更多")]))
        panel-style (style/style :border border/rounded
                                 :border-fg 240
                                 :padding [0 1]
                                 :width width)]
    (style/render panel-style (str/join "\n" content-lines))))

(defn- two-columns [left right left-width height]
  (let [left-lines (str/split-lines left)
        right-lines (str/split-lines right)
        row (fn [i]
              (str (w/pad-right (nth left-lines i "") left-width)
                   "  "
                   (nth right-lines i "")))]
    (str/join "\n" (map row (range height)))))

(defn- summary-line [state]
  (let [projects (ordered-projects state)
        counts (reduce (fn [m p]
                         (update m (keyword (status-label (:status p))) (fnil inc 0)))
                       {:running 0 :blocked 0 :done 0 :error 0 :review 0 :planning 0 :unknown 0}
                       projects)
        selected (selected-project state)]
    (style/render subtitle-style
                  (format "%s | %d 个项目 | 进行中 %d | 阻塞 %d | 完成 %d | 错误 %d%s"
                          (page-label (:page state))
                          (count projects)
                          (get counts :running 0)
                          (get counts :blocked 0)
                          (get counts :done 0)
                          (get counts :error 0)
                          (if selected
                            (str " | 当前选中 " (:name selected))
                            "")))))

(defn- page-tabs [state]
  (str/join
   "  "
   (map (fn [page]
          (if (= page (:page state))
            (style/render title-style (str "[" (page-label page) "]"))
            (style/render subtitle-style (page-label page))))
        pages)))

(defn- help-hint-line [state]
  (case (:page state)
    :dashboard "j/k 或方向键 移动 • Enter/t 询问状态 • p 进度 • b 阻塞 • n 下一步 • r 刷新所选 • a 刷新全部 • Tab 切页 • ? 帮助 • q 退出"
    :ask "输入问题后按 Enter 提交 • Ctrl+U 清空输入 • Esc 返回仪表盘 • Tab 切页 • ? 帮助 • q 退出"
    :jobs "查看云端请求队列 • Tab 切页 • Esc 返回仪表盘 • ? 帮助 • q 退出"
    :answers "查看远端回答 • Tab 切页 • Esc 返回仪表盘 • ? 帮助 • q 退出"
    "Tab 切页 • Esc 返回仪表盘 • ? 帮助 • q 退出"))

(defn- footer-bar [state]
  (let [projects (ordered-projects state)
        selected (selected-project state)
        left (style/render subtitle-style (str "页面：" (page-label (:page state))))
        center (page-tabs state)
        right (style/render subtitle-style
                            (format "%d 个项目 | 当前选中：%s"
                                    (count projects)
                                    (or (:name selected) "无")))
        width (max 60 (:term-width state))
        left-w (min 18 (max 10 (w/string-width left)))
        right-w (min 22 (max 12 (w/string-width right)))
        center-w (max 10 (- width left-w right-w 4))
        left (w/pad-right (w/truncate left left-w) left-w)
        center (w/pad-right (w/truncate center center-w) center-w)
        right (w/pad-right (w/truncate right right-w) right-w)]
    (str left "  " center "  " right)))

(defn- dashboard-view [state]
  (if (wide-layout? (:term-width state))
    (let [left (item-list/list-view (:project-list state))
          right (render-detail-panel state (details-width (:term-width state))
                                      (detail-height (:term-width state) (:term-height state)))
          left-w (left-width (:term-width state))
          content-h (max 10 (- (:term-height state) 10))]
      (two-columns left right left-w content-h))
    (let [left (item-list/list-view (:project-list state))
          right (render-detail-panel state (detail-width (:term-width state))
                                      (detail-height (:term-width state) (:term-height state)))]
      (str left
           "\n\n"
           right))))

(defn- request-status-label [status]
  (case status
    :queued "排队中"
    :done "已完成"
    :error "出错"
    :running "进行中"
    (name status)))

(defn- request->line [r]
  (let [status (request-status-label (:status r))
        project (or (:project-name r) (some-> (:project-id r) str))
        prompt (truncate (:prompt r) 60)
        reply (truncate (or (:reply r) "等待远端回答") 68)]
    (str (format "[%s] %s" status (or project "全局"))
         "\n  问题：" prompt
         "\n  回答：" reply
         (when-let [ts (or (:completed-at r) (:submitted-at r))]
           (str "\n  时间：" (format-timestamp ts))))))

(defn- answer->line [a]
  (let [project (or (:project-name a) (some-> (:project-id a) str))]
    (str (format "%s  %s" (or project "全局") (or (format-timestamp (:timestamp a)) ""))
         "\n  问题：" (truncate (:prompt a) 70)
         "\n  回答：" (truncate (:reply a) 90))))

(defn- request-feed [state]
  (let [requests (take 8 (reverse (:requests state)))]
    (if (seq requests)
      (str/join "\n\n" (map request->line requests))
      (style/render subtitle-style "暂无云端任务"))))

(defn- answer-feed [state]
  (let [answers (take 8 (reverse (:answers state)))]
    (if (seq answers)
      (str/join "\n\n" (map answer->line answers))
      (style/render subtitle-style "暂无远端回答"))))

(defn- page-panel [title body width]
  (let [panel-style (style/style :border border/rounded
                                 :border-fg 240
                                 :padding [0 1]
                                 :width width)]
    (style/render panel-style
                  (str (style/render title-style title)
                       "\n\n"
                       body))))

(defn- ask-view [state]
  (let [width (max 48 (- (:term-width state) 4))
        prompt (or (:ask-text state) "")
        selected (selected-project state)
        selected-name (or (:name selected) "未选择项目")
        instructions (str (style/render label-style "输入问题并按 Enter 提交到云端调度器。")
                          "\n"
                          (style/render subtitle-style
                                        (str "目标：" selected-name " | Esc 返回仪表盘 | Tab 切换页面 | Ctrl+U 清空输入")))
        input-line (str (style/render accent-style "> ")
                        (if (str/blank? prompt)
                          (style/render subtitle-style "请输入你要问云端调度器的问题……")
                          prompt))
        recent (->> (:requests state)
                    reverse
                    (take 4)
                    (map request->line)
                    (str/join "\n\n"))
        recent-body (if (str/blank? recent)
                      (style/render subtitle-style "暂无已提交请求")
                      recent)]
    (str (page-panel "向云端调度器提问"
                     (str instructions
                          "\n\n"
                          (style/render label-style "问题：")
                          "\n"
                          input-line)
                     width)
         "\n\n"
         (page-panel "最近提交" recent-body width))))

(defn- jobs-view [state]
  (let [width (max 48 (- (:term-width state) 4))]
    (str (page-panel "云端任务"
                     (str (style/render label-style
                                        (format "%d 个请求已排队或完成" (count (:requests state))))
                          "\n\n"
                          (request-feed state))
                     width)
         "\n\n"
         (page-panel "页面说明"
                     (str (style/render subtitle-style
                                        "每个请求都会发送到调度器，随后以远端回答的形式返回。")
                          "\n"
                          (style/render subtitle-style
                                        "这里模拟了一个由大模型服务支持的云端调度器。"))
                     width))))

(defn- answers-view [state]
  (let [width (max 48 (- (:term-width state) 4))]
    (str (page-panel "远端回答"
                     (str (style/render label-style
                                        (format "%d 条回答来自远端模型" (count (:answers state))))
                          "\n\n"
                          (answer-feed state))
                     width)
         "\n\n"
         (page-panel "远端行为"
                     (str (style/render subtitle-style
                                        "云端调度器接收问题，异步等待后，再返回远端代理的回答。")
                          "\n"
                          (style/render subtitle-style
                                        "在真实部署中，这里会调用你的后端服务，而不是本地模拟器。"))
                     width))))

(defn- main-body [state]
  (case (:page state)
    :dashboard (dashboard-view state)
    :ask (ask-view state)
    :jobs (jobs-view state)
    :answers (answers-view state)
    (dashboard-view state)))

(defn- split-view-lines [s]
  (str/split-lines (str s)))

(defn- footer-lines [state]
  (let [help-view (if (:show-full-help? state)
                    (str "\n" (style/render title-style "键盘快捷键") "\n"
                         (help/full-help-view (:help state)))
                    (help/short-help-view (:help state)))]
    (vec (concat [(footer-bar state)
                  (style/render subtitle-style (help-hint-line state))]
                 (split-view-lines help-view)))))

(defn- render-screen [state]
  (let [height (max 1 (:term-height state))
        summary-line (first (split-view-lines (summary-line state)))
        body-lines (split-view-lines (main-body state))
        footer-lines (footer-lines state)
        footer-height (count footer-lines)
        footer-start (max 2 (- height footer-height))
        body-limit (max 0 (- footer-start 2))
        body-chunk (take body-limit body-lines)
        base (vec (repeat height ""))
        base (assoc base 0 summary-line)
        base (assoc base 1 "")
        base (reduce-kv (fn [v idx line]
                          (let [pos (+ 2 idx)]
                            (if (< pos height)
                              (assoc v pos line)
                              v)))
                        base
                        (vec body-chunk))
        base (reduce-kv (fn [v idx line]
                          (let [pos (+ footer-start idx)]
                            (if (< pos height)
                              (assoc v pos line)
                              v)))
                        base
                        (vec footer-lines))]
    (str/join "\n" base)))

(defn view [state]
  (render-screen state))

(defn- on-project-updated [teamleader-agent state {:keys [project-id payload]}]
  (let [project (merge (get-in state [:projects project-id] {:id project-id}) payload)
        state (-> state
                  (assoc-in [:projects project-id] project)
                  (append-event {:type :status
                                 :project-id project-id
                                 :kind :refresh
                                 :payload project})
                  rebuild-list)]
    [state (project-refresh-cmd teamleader-agent project-id (:poll-interval-ms state))]))

(defn- on-project-asked [state {:keys [project-id kind prompt payload]}]
  (let [project (-> (get-in state [:projects project-id] {:id project-id})
                    (assoc :latest-question prompt)
                    (assoc :latest-response (:reply payload))
                    (assoc :last-updated (:timestamp payload)))]
    [(-> state
         (assoc-in [:projects project-id] project)
         (append-event {:type :reply
                        :project-id project-id
                        :kind kind
                        :prompt prompt
                        :payload payload})
         rebuild-list)
     nil]))

(defn- on-scheduler-request-submitted [state {:keys [request]}]
  [(-> state
       (append-request request)
       (append-event {:type :scheduler-request
                      :project-id (:project-id request)
                      :kind (:kind request)
                      :prompt (:prompt request)
                      :payload request})
       (assoc :page :answers)
       (assoc :ask-text "")
       (assoc :detail-scroll 0))
   nil])

(defn- on-scheduler-response-received [state {:keys [request-id project-id prompt reply timestamp source delay-ms]}]
  (let [answer {:id request-id
                :project-id project-id
                :project-name (some-> (get-in state [:projects project-id]) :name)
                :prompt prompt
                :reply reply
                :timestamp timestamp
                :source source
                :delay-ms delay-ms}
        state (-> state
                  (update :requests (fn [rs]
                                      (mapv (fn [r]
                                              (if (= (:id r) request-id)
                                                (-> r
                                                    (assoc :status :done)
                                                    (assoc :reply reply)
                                                    (assoc :completed-at timestamp))
                                                r))
                                            rs)))
                  (append-answer answer)
                  (append-event {:type :scheduler-response
                                 :project-id project-id
                                 :kind :remote-answer
                                 :prompt prompt
                                 :payload answer}))]
    [(if project-id
       (let [project (-> (get-in state [:projects project-id] {:id project-id})
                         (assoc :latest-question prompt)
                         (assoc :latest-response reply)
                         (assoc :last-updated timestamp))]
         (assoc-in state [:projects project-id] project))
       state)
     nil]))

(defn- on-list-message [state msg]
  (let [[new-list cmd] (item-list/list-update (:project-list state) msg)
        new-selected (item-list/selected-index new-list)]
    [(-> state
         (assoc :project-list new-list)
         (assoc :selected-idx new-selected)
         (cond-> (not= new-selected (:selected-idx state))
           (assoc :detail-scroll 0)))
     cmd]))

(defn- next-page [page]
  (let [idx (.indexOf ^java.util.List pages page)]
    (nth pages (mod (inc (max 0 idx)) (count pages)))))

(defn- prev-page [page]
  (let [idx (.indexOf ^java.util.List pages page)]
    (nth pages (mod (dec (max 0 idx)) (count pages)))))

(defn- ask-input-ch [msg]
  (when (and (msg/key-press? msg)
           (string? (:key msg))
           (= 1 (count (:key msg)))
           (not (:ctrl msg))
           (not (:alt msg)))
    (:key msg)))

(defn- ask-submit [teamleader-agent state]
  (let [prompt (str/trim (:ask-text state))]
    (if (str/blank? prompt)
      [state nil]
      (let [project (selected-project state)
            context {:project-id (:id project)
                     :project-name (:name project)}]
        [(-> state
             (assoc :ask-text "")
             (assoc :detail-scroll 0))
         (cloud/submit-question-cmd teamleader-agent context prompt :freeform)]))))

(defn- clear-ask [state]
  (assoc state :ask-text ""))

(defn- update-ask-buffer [state f]
  (update state :ask-text (fn [s] (f (or s "")))))

(defn- detail-scroll [state delta]
  (let [width (detail-width (:term-width state))
        height (detail-height (:term-width state) (:term-height state))
        rendered-count (count (mapcat #(wrap-text % (max 24 (- width 4))) (detail-content-lines state)))
        max-offset (max 0 (- rendered-count height))]
    (update state :detail-scroll (fn [offset]
                                   (-> (+ (or offset 0) delta)
                                       (max 0)
                                       (min max-offset))))))

(defn- switch-page [state page]
  (-> state
      (assoc :page page)
      (assoc :detail-scroll 0)))

(defn- update-fn [teamleader-agent state msg]
  (cond
    (or (msg/key-match? msg "q")
        (msg/key-match? msg "ctrl+c"))
    [state program/quit-cmd]

    (msg/window-size? msg)
    [(-> state
         (assoc :term-width (:width msg)
                :term-height (:height msg)
                :help (help/help help-bindings
                                 :width (help-width (:width msg))))
         rebuild-list)
     nil]

    (= :project-updated (:type msg))
    (on-project-updated teamleader-agent state msg)

    (= :project-asked (:type msg))
    (on-project-asked state msg)

    (= :scheduler-request-submitted (:type msg))
    (on-scheduler-request-submitted state msg)

    (= :scheduler-response-received (:type msg))
    (on-scheduler-response-received state msg)

    (msg/key-match? msg "?")
    [(update state :show-full-help? not) nil]

    (msg/key-match? msg "tab")
    [(switch-page state (next-page (:page state))) nil]

    (msg/key-match? msg "esc")
    [(switch-page state :dashboard) nil]

    (and (= :ask (:page state))
         (or (msg/key-match? msg :enter)
             (msg/key-match? msg "t")))
    (ask-submit teamleader-agent state)

    (and (= :ask (:page state))
         (or (msg/key-match? msg :backspace)
             (msg/key-match? msg "backspace")
             (msg/key-match? msg "ctrl+h")
             (msg/key-match? msg :delete)
             (msg/key-match? msg "delete")))
    [(update-ask-buffer state #(if (seq %) (subs % 0 (max 0 (dec (count %)))) %)) nil]

    (and (= :ask (:page state))
         (msg/key-match? msg "ctrl+u"))
    [(clear-ask state) nil]

    (and (= :ask (:page state))
         (ask-input-ch msg))
    [(update-ask-buffer state #(str % (ask-input-ch msg))) nil]

    (or (msg/key-match? msg :pgup)
        (msg/key-match? msg "pgup")
        (msg/key-match? msg "ctrl+u"))
    [(detail-scroll state (- detail-scroll-step)) nil]

    (or (msg/key-match? msg :pgdown)
        (msg/key-match? msg "pgdown")
        (msg/key-match? msg "ctrl+d"))
    [(detail-scroll state detail-scroll-step) nil]

    (and (= :dashboard (:page state))
         (or (msg/key-match? msg :up)
             (msg/key-match? msg :down)
             (msg/key-match? msg :left)
             (msg/key-match? msg :right)
             (msg/key-match? msg "j")
             (msg/key-match? msg "k")))
    (on-list-message state msg)

    (and (= :dashboard (:page state))
         (or (msg/key-match? msg :enter)
             (msg/key-match? msg "t")))
    [(assoc state :last-action :status)
     (when-let [project (selected-project state)]
       (project-ask-cmd teamleader-agent (:id project)
                        (format "请给我 %s 的当前状态，并包含阻塞项和下一步。"
                                (:name project))
                        :status))]

    (and (= :dashboard (:page state))
         (msg/key-match? msg "p"))
    [(assoc state :last-action :progress)
     (when-let [project (selected-project state)]
       (project-ask-cmd teamleader-agent (:id project)
                        (format "请用一小段话说明 %s 的当前进度。"
                                (:name project))
                        :progress))]

    (and (= :dashboard (:page state))
         (msg/key-match? msg "b"))
    [(assoc state :last-action :blockers)
     (when-let [project (selected-project state)]
       (project-ask-cmd teamleader-agent (:id project)
                        (format "%s 现在被什么阻塞？" (:name project))
                        :blockers))]

    (and (= :dashboard (:page state))
         (msg/key-match? msg "n"))
    [(assoc state :last-action :next-step)
     (when-let [project (selected-project state)]
       (project-ask-cmd teamleader-agent (:id project)
                        (format "%s 的下一步是什么？" (:name project))
                        :next-step))]

    (and (= :dashboard (:page state))
         (msg/key-match? msg "r"))
    [(assoc state :last-action :refresh-selected)
     (refresh-selected-cmd teamleader-agent state)]

    (and (= :dashboard (:page state))
         (msg/key-match? msg "a"))
    [(assoc state :last-action :refresh-all)
     (refresh-all-cmd teamleader-agent state)]

    :else
    [state nil]))

(defn -main [& _args]
  (let [projects (or (seq (storage/load-projects "resources/projects.edn")) default-projects)
        teamleader-agent (agent/mock-agent projects)]
    (program/run {:init (fn []
                          (let [state (rebuild-list (init-state projects))]
                            [state (refresh-all-cmd teamleader-agent state)]))
                  :update (fn [state msg]
                            (update-fn teamleader-agent state msg))
                  :view view
                  :alt-screen true
                  :hide-cursor true
                  :fps 30})))
