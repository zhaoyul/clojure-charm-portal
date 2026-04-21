(ns teamleader-tui.view
  (:require [clojure.string :as str]
            [teamleader-tui.model :as model]))

(defn- status-line [{:keys [name status progress summary last-updated]} selected?]
  (str (if selected? ">" " ")
       " "
       (format "%-18s" name)
       "  "
       (format "%-10s" (case (or status :unknown)
                           :done "完成"
                           :blocked "阻塞"
                           :error "错误"
                           :running "进行中"
                           :review "评审中"
                           :planning "规划中"
                           :unknown "未知"
                           (clojure.core/name (or status :unknown))))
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
      [(str "团队监控器 - " (count projects) " 个项目")
       ""
       "j/k 或方向键：移动   Enter：详情   r：刷新当前   a：刷新全部   q：退出"
       ""]
      (map-indexed (fn [idx p]
                     (status-line p (= idx selected)))
                   projects)
      [""]
      (when-let [err (:error state)]
        [(str "错误：" err)])))))

(defn render-detail [state]
  (if-let [p (model/selected-project state)]
    (str/join
     "\n"
     [(str "项目：" (:name p))
      (str "ID：" (:id p))
      (str "状态：" (case (:status p)
                  :done "完成"
                  :blocked "阻塞"
                  :error "错误"
                  :running "进行中"
                  :review "评审中"
                  :planning "规划中"
                  :unknown "未知"
                  (clojure.core/name (:status p))))
      (str "进度：" (or (:progress p) 0) "%")
      (str "摘要：" (or (:summary p) ""))
      (str "风险：" (or (:risk p) "无"))
      (str "下一步：" (or (:next-step p) ""))
      ""
      "p：进度   t：状态   b：阻塞   n：下一步   esc：返回"
      ""])
    "未选择项目"))

(defn render [state]
  (case (:view state)
    :detail (render-detail state)
    (render-list state)))
