(ns codecloud.agents.presence
  "Where agents work, from what they read, announce, pin, and change. An
  agent is a hub session, or a subagent one announces. Paths are absolute,
  and times are milliseconds passed in."
  (:require [clojure.string :as string]))

(def empty-presence {:agents {} :pins [] :pins-made 0})

(def read-lifetime
  "Four minutes."
  (* 4 60 1000))

(def change-lifetime
  "Fifteen minutes."
  (* 15 60 1000))

(def unknown-agent-id
  "Takes changes to files no agent touched lately."
  "an-agent")

(def shown-after-leaving
  "How long an agent that left still shows."
  10000)

(def working-window
  "How long an agent counts as at work after it last did something."
  60000)

(def ^:private hues
  "In order of arrival, clear of the reds for cycles and errors."
  [235 150 290 45 190 330 100 265])

(defn file-name
  "With either kind of slash."
  [path]
  (last (string/split (str path) #"[/\\]")))

(defn initials
  "Two letters."
  [agent-name]
  (let [words (remove string/blank? (string/split (str agent-name) #"[\s\-_:()/]+"))]
    (cond
      (>= (count words) 2) (string/upper-case (str (first (first words)) (first (second words))))
      (seq words) (let [word (first words)]
                    (str (string/upper-case (subs word 0 1)) (subs word 1 (min 2 (count word)))))
      :else "?")))

(defn- with-agent
  "Adds a new agent with the next hue."
  [presence {:keys [id parent] :as agent-entry} now]
  (let [known (select-keys agent-entry [:id :name :client :parent])]
    (if (get-in presence [:agents id])
      (update-in presence [:agents id] merge known {:last-at now})
      (cond-> (assoc-in presence [:agents id]
                        (merge {:hue (nth hues (mod (count (:agents presence)) (count hues)))
                                :initials (if (= unknown-agent-id id) "?" (initials (:name agent-entry)))
                                :since now
                                :last-at now
                                :place nil
                                :doing nil
                                :intent nil
                                :reads []
                                :changes []
                                :touches {}
                                :subagents-created 0}
                               known))
        (and parent (get-in presence [:agents parent])) (update-in [:agents parent :subagents-created] (fnil inc 0))))))

(defn- active [presence id now]
  (assoc-in presence [:agents id :active-at] now))

(defn arrived
  "Listed before it reads anything, so it can be followed from the start."
  [presence agent-entry now]
  (-> (with-agent presence agent-entry now)
      (update-in [:agents (:id agent-entry)] dissoc :left-at)))

(defn departed
  "Shows as disconnected for a moment."
  [presence agent-id now]
  (if (get-in presence [:agents agent-id])
    (assoc-in presence [:agents agent-id :left-at] now)
    presence))

(defn succeeded
  "The same agent under a new session, with its marks, subagents, and pins."
  [presence old-id new-id]
  (if (get-in presence [:agents old-id])
    (let [renamed (fn [id] (if (= old-id id) new-id id))]
      (-> presence
          (update :agents (fn [agents]
                            (into {}
                                  (map (fn [[id entry]]
                                         [(renamed id) (cond-> entry
                                                         (= old-id id) (-> (assoc :id new-id) (dissoc :left-at))
                                                         (= old-id (:parent entry)) (assoc :parent new-id))]))
                                  (dissoc agents new-id))))
          (update-in [:agents new-id] merge (select-keys (get-in presence [:agents new-id]) [:name :client]))
          (update :pins (fn [pins] (mapv #(update % :agent-id renamed) pins)))))
    presence))

(defn- kept
  "The latest within `lifetime`, up to a number."
  [entries now lifetime]
  (let [most-kept 24]
    (into [] (take-last most-kept (filter #(< (- now (:at %)) lifetime) entries)))))

(defn read-by
  "One-based. A file read whole has no lines."
  [presence agent-entry {:keys [path start end line doing]} now]
  (let [id (:id agent-entry)
        with-doing (-> (with-agent presence agent-entry now)
                       (assoc-in [:agents id :doing] doing))]
    (if-not path
      (active with-doing id now)
      (-> (active with-doing id now)
          (update-in [:agents id :reads] #(kept (conj % {:path path :start start :end end :at now}) now read-lifetime))
          (assoc-in [:agents id :place] (cond-> {:path path :line (or line start 1)}
                                          ;; A file read whole names no line.
                                          (nil? (or line start)) (assoc :whole? true)))
          (assoc-in [:agents id :touches path] now)))))

(defn announced
  "The line is optional."
  [presence agent-entry {:keys [path line intent]} now]
  (let [id (:id agent-entry)]
    (cond-> (-> (with-agent presence agent-entry now)
                (active id now)
                (update-in [:agents id] assoc :intent intent :doing intent))
      path (-> (assoc-in [:agents id :place] {:path path :line (or line 1)})
               (assoc-in [:agents id :touches path] now)))))

(defn on-tour
  "The agent gives the tour at `path`, or answers on it. It `listens?` when
  it waits for what the person does there."
  [presence agent-entry {:keys [path doing listens?]} now]
  (let [id (:id agent-entry)]
    (-> (with-agent presence agent-entry now)
        (active id now)
        (update-in [:agents id] assoc :tour path :doing doing :listens? (boolean listens?)))))

(defn pinned
  "The oldest pins go past a limit."
  [presence agent-entry {:keys [path line note]} now]
  (let [most-pins 30
        number (inc (:pins-made presence))]
    (-> (with-agent presence agent-entry now)
        (active (:id agent-entry) now)
        (assoc :pins-made number)
        (update :pins #(vec (take-last most-pins (conj % {:id (str "pin-" number)
                                                          :agent-id (:id agent-entry)
                                                          :path path
                                                          :line line
                                                          :note note
                                                          :at now})))))))

(defn unpinned [presence pin-id]
  (update presence :pins (fn [pins] (filterv #(not= pin-id (:id %)) pins))))

(defn credited
  "The agent that touched the file last within ten minutes, or nil."
  [presence path now]
  (let [credit-window (* 10 60 1000)]
    (some->> (:agents presence)
             (keep (fn [[id {:keys [touches]}]]
                     (when-let [touched-at (get touches path)]
                       (when (< (- now touched-at) credit-window) [id touched-at]))))
             seq
             (apply max-key second)
             first)))

(defn changed
  "Credited as a guess. Unknown lines cover the whole file."
  [presence {:keys [path start end added removed]} now]
  (let [credit (credited presence path now)
        agent-entry (if credit
                (select-keys (get-in presence [:agents credit]) [:id :name :client :parent])
                {:id unknown-agent-id :name "An agent"})
        id (:id agent-entry)]
    (-> (with-agent presence agent-entry now)
        (active id now)
        (update-in [:agents id :changes] #(kept (conj % {:path path :start start :end end :added added :removed removed
                                                         :at now :credited? (some? credit)})
                                                now change-lifetime))
        (update-in [:agents id] assoc
                   :place {:path path :line (or start 1)}
                   :doing (str "changing " (file-name path))))))

(defn- recently-left? [{:keys [left-at]} now]
  (boolean (and left-at (< (- now left-at) shown-after-leaving))))

(defn expired
  "Without old reads and changes, and agents that left with nothing to show."
  [presence present-sessions now]
  (let [pinned-agents (into #{} (map :agent-id) (:pins presence))]
    (update presence :agents
            (fn [agents]
              (into {}
                    (keep (fn [[id agent-entry]]
                            (let [trimmed (-> agent-entry
                                              (update :reads kept now read-lifetime)
                                              (update :changes kept now change-lifetime))
                                  family-head (get agents (or (:parent agent-entry) id))]
                              (when (or (contains? present-sessions (or (:parent agent-entry) id))
                                        (recently-left? family-head now)
                                        (seq (:reads trimmed))
                                        (seq (:changes trimmed))
                                        (contains? pinned-agents id))
                                [id trimmed]))))
                    agents)))))

(defn- connection
  ":connected, :reconnecting, :disconnected for a moment, then :departed. A
  subagent goes by its agent."
  [agents statuses now agent-entry]
  (let [head (if (:parent agent-entry) (get agents (:parent agent-entry) agent-entry) agent-entry)]
    (or (get-in statuses [(:id head) :status])
        (if (recently-left? head now) :disconnected :departed))))

(defn summary
  "Agents and pins, latest active first. `statuses` is {session-id {:status
  :calls}}, and adds :connection, :present?, :calls, and subagent counts."
  [presence now statuses]
  (let [agents (:agents presence)
        at-work (frequencies (keep (fn [{:keys [parent active-at]}]
                                     (when (and parent active-at (< (- now active-at) working-window)) parent))
                                   (vals agents)))]
    {:agents (->> (vals agents)
                  (sort-by (juxt (comp - :last-at) :id))
                  (mapv (fn [agent-entry]
                          (let [stands (connection agents statuses now agent-entry)]
                            (cond-> (-> agent-entry
                                        (dissoc :touches)
                                        (update :reads kept now read-lifetime)
                                        (update :changes kept now change-lifetime))
                              statuses (assoc :connection stands
                                              :present? (contains? #{:connected :reconnecting} stands)
                                              :calls (get-in statuses [(or (:parent agent-entry) (:id agent-entry)) :calls] 0))
                              (nil? (:parent agent-entry)) (assoc :subagents-active (get at-work (:id agent-entry) 0)
                                                            :subagents-created (:subagents-created agent-entry 0)))))))
     :pins (:pins presence)}))

(defn line-change
  "{:start :end :added :removed} in one-based new lines, or nil."
  [old-lines new-lines]
  (when (not= old-lines new-lines)
    (let [old-lines (vec old-lines)
          new-lines (vec new-lines)
          old-count (count old-lines)
          new-count (count new-lines)
          shared-start (count (take-while true? (map = old-lines new-lines)))
          room (- (min old-count new-count) shared-start)
          shared-end (count (take-while true? (take room (map = (rseq old-lines) (rseq new-lines)))))
          added (- new-count shared-start shared-end)
          removed (- old-count shared-start shared-end)]
      {:start (inc shared-start)
       :end (max (inc shared-start) (+ shared-start added))
       :added added
       :removed removed})))
