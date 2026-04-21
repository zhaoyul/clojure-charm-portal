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
   [teamleader-tui.storage :as storage]))

(def default-projects
  [{:id "proj-a" :name "Project A"}
   {:id "proj-b" :name "Project B"}
   {:id "proj-c" :name "Project C"}])

(def poll-interval-ms 5000)

(def title-style
  (style/style :fg style/cyan :bold true))

(def subtitle-style
  (style/style :fg 240))

(def label-style
  (style/style :fg 248))

(def value-style
  (style/style :fg style/white))

(def help-bindings
  (help/from-pairs
   "j/k" "move"
   "Enter/t" "ask status"
   "p" "ask progress"
   "b" "ask blockers"
   "n" "ask next step"
   "r" "refresh selected"
   "a" "refresh all"
   "?" "toggle help"
   "q" "quit"))

(defn- base-project [p]
  (merge {:status :unknown
          :progress 0
          :summary "No updates yet"
          :risk nil
          :next-step "Waiting for first update"
          :last-updated nil
          :latest-question nil
          :latest-response nil}
         p))

(defn- ordered-projects [state]
  (mapv #(get-in state [:projects %]) (:order state)))

(defn- status-label [status]
  (name (or status :unknown)))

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

(defn- list-height [term-height]
  (max 6 (- term-height 10)))

(defn- left-width [term-width]
  (max 36 (min 60 (quot term-width 2))))

(defn- details-width [term-width]
  (max 28 (- term-width (left-width term-width) 4)))

(defn- wide-layout? [term-width]
  (>= term-width 100))

(defn- help-width [term-width]
  (max 40 (min 90 (- term-width 6))))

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

(defn- make-list [state]
  (item-list/item-list (mapv project->item (ordered-projects state))
                       :height (list-height (:term-height state))
                       :width (left-width (:term-width state))
                       :cursor (:selected-idx state)
                       :cursor-prefix "> "
                       :item-prefix "  "))

(defn- selected-project-id [state]
  (nth (:order state) (:selected-idx state) nil))

(defn- selected-project [state]
  (some-> (selected-project-id state) (:projects state)))

(defn- append-event [state event]
  (update state :events (fn [xs] (->> (conj (vec xs) event) (take-last 12) vec))))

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
     :events []
     :poll-interval-ms poll-interval-ms
     :help (help/help help-bindings :width (help-width 120))}))

(defn- rebuild-list [state]
  (assoc state :project-list (make-list state)))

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

(defn- detail-lines [state]
  (if-let [project (selected-project state)]
    (let [events (->> (:events state)
                      (filter #(= (:project-id %) (:id project)))
                      (take-last 4))]
      [(style/render title-style (:name project))
       (style/render subtitle-style (:id project))
       ""
       (str (style/render label-style "Status: ")
            (style/render value-style (status-label (:status project))))
       (str (style/render label-style "Progress: ")
            (style/render value-style (str (or (:progress project) 0) "%")))
       (str (style/render label-style "Summary: ")
            (style/render value-style (or (:summary project) "")))
       (str (style/render label-style "Risk: ")
            (style/render value-style (or (:risk project) "none")))
       (str (style/render label-style "Next step: ")
            (style/render value-style (or (:next-step project) "")))
       (str (style/render label-style "Updated: ")
            (style/render value-style (or (format-timestamp (:last-updated project)) "never")))
       ""
       (style/render title-style "Recent agent replies")
       (if (seq events)
         (str/join "\n"
                   (map (fn [e]
                          (let [kind (name (:kind e))
                                resp (or (get-in e [:payload :reply])
                                         (get-in e [:payload :summary])
                                         "")]
                            (str "- [" kind "] " (truncate resp 70))))
                        events))
         (style/render subtitle-style "No recent interaction yet"))])
    [(style/render title-style "No project selected")] ))

(defn- detail-panel [state]
  (let [width (details-width (:term-width state))
        content (str/join "\n" (detail-lines state))
        panel-style (style/style :border border/rounded
                                 :border-fg 240
                                 :padding [0 1]
                                 :width width)]
    (style/render panel-style content)))

(defn- stacked-detail-panel [state]
  (let [width (max 40 (- (:term-width state) 4))
        content (str/join "\n" (mapcat #(wrap-text % (max 24 (- width 4))) (detail-lines state)))
        panel-style (style/style :border border/rounded
                                 :border-fg 240
                                 :padding [0 1]
                                 :width width)]
    (style/render panel-style content)))

(defn- two-columns [left right left-width height]
  (let [left-lines (str/split-lines left)
        right-lines (str/split-lines right)
        row (fn [i]
              (str (w/pad-right (nth left-lines i "") left-width)
                   "  "
                   (nth right-lines i "")))]
    (str/join "\n" (map row (range height)))))

(defn- header [state]
  (let [projects (ordered-projects state)
        counts (reduce (fn [m p]
                         (update m (keyword (status-label (:status p))) (fnil inc 0)))
                       {:running 0 :blocked 0 :done 0 :error 0 :review 0 :planning 0 :unknown 0}
                       projects)
        selected (selected-project state)]
    (str (style/render title-style "Teamleader Monitor")
         "\n"
         (style/render subtitle-style
                       (format "%d projects | running %d | blocked %d | done %d | errors %d%s"
                               (count projects)
                               (get counts :running 0)
                               (get counts :blocked 0)
                               (get counts :done 0)
                               (get counts :error 0)
                               (if selected
                                 (str " | selected " (:name selected))
                                 "")))
         "\n\n")))

(defn- stacked-view [state]
  (let [list-view (item-list/list-view (:project-list state))
        detail-view (stacked-detail-panel state)]
    (str list-view
         "\n\n"
         detail-view)))

(defn- wide-view [state]
  (let [left (item-list/list-view (:project-list state))
        right (detail-panel state)
        left-w (left-width (:term-width state))
        content-h (max 10 (- (:term-height state) 10))]
    (two-columns left right left-w content-h)))

(defn view [state]
  (let [layout (if (wide-layout? (:term-width state))
                 (wide-view state)
                 (stacked-view state))
        help-view (if (:show-full-help? state)
                    (str "\n" (style/render title-style "Keyboard shortcuts") "\n"
                         (help/full-help-view (:help state)))
                    (help/short-help-view (:help state)))]
    (str (header state)
         layout
         "\n\n"
         help-view)))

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

(defn- on-list-message [state msg]
  (let [[new-list cmd] (item-list/list-update (:project-list state) msg)]
    [(-> state
         (assoc :project-list new-list)
         (assoc :selected-idx (item-list/selected-index new-list)))
     cmd]))

(defn- update-fn [teamleader-agent state msg]
  (cond
    (or (msg/key-match? msg "q")
        (msg/key-match? msg "ctrl+c"))
    [state program/quit-cmd]

    (msg/window-size? msg)
    [(let [state (-> state
                     (assoc :term-width (:width msg)
                            :term-height (:height msg)
                            :help (help/help help-bindings
                                             :width (help-width (:width msg))))
                     rebuild-list)]
       state)
     nil]

    (= :project-updated (:type msg))
    (on-project-updated teamleader-agent state msg)

    (= :project-asked (:type msg))
    (on-project-asked state msg)

    (msg/key-match? msg "?")
    [(update state :show-full-help? not) nil]

    (or (msg/key-match? msg :up)
        (msg/key-match? msg :down)
        (msg/key-match? msg :left)
        (msg/key-match? msg :right)
        (msg/key-match? msg "j")
        (msg/key-match? msg "k"))
    (on-list-message state msg)

    (or (msg/key-match? msg :enter)
        (msg/key-match? msg "t"))
    [(assoc state :last-action :status)
     (when-let [project (selected-project state)]
       (project-ask-cmd teamleader-agent (:id project)
                        (format "Give me the current status of %s. Include blockers and next step."
                                (:name project))
                        :status))]

    (msg/key-match? msg "p")
    [(assoc state :last-action :progress)
     (when-let [project (selected-project state)]
       (project-ask-cmd teamleader-agent (:id project)
                        (format "Give me the current progress of %s in one short paragraph."
                                (:name project))
                        :progress))]

    (msg/key-match? msg "b")
    [(assoc state :last-action :blockers)
     (when-let [project (selected-project state)]
       (project-ask-cmd teamleader-agent (:id project)
                        (format "What is blocking %s right now?" (:name project))
                        :blockers))]

    (msg/key-match? msg "n")
    [(assoc state :last-action :next-step)
     (when-let [project (selected-project state)]
       (project-ask-cmd teamleader-agent (:id project)
                        (format "What is the next step for %s?" (:name project))
                        :next-step))]

    (msg/key-match? msg "r")
    [(assoc state :last-action :refresh-selected)
     (refresh-selected-cmd teamleader-agent state)]

    (msg/key-match? msg "a")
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
