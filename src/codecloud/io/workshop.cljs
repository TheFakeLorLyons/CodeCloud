(ns codecloud.io.workshop
  "A program kept open to build a script again whenever a file it reads is
  saved. It builds once when it starts and again for each line it is sent,
  and answers each build with a line of JSON. One that ends after a build is
  started again for the next."
  (:require [clojure.string :as string]
            [codecloud.io.files :as files]
            [codecloud.model.makers :as makers]
            ["child_process" :as child-process]))

(def ^:private answer-mark "codecloud: ")

(defn open
  "`command` is [program & arguments], run in `directory` to build
  `script`, a path in there. `on-build` is called as each build begins, and
  `on-answer` takes {:read :problem :path :line :missing?} after it. Nothing
  runs before the first `build!`."
  [{:keys [command directory script on-build on-answer]}]
  {:command command
   :directory directory
   :script script
   :on-build on-build
   :on-answer on-answer
   :state (atom {:child nil :build nil :last-build nil :saves #{} :closed? false})})

(declare build!)

(defn- let-go!
  "The program ends when its input does, or else is made to."
  [{:keys [state]}]
  (when-let [^js child (:child @state)]
    (let [patience-milliseconds 3000
          timer (js/setTimeout #(.kill child "SIGKILL") patience-milliseconds)]
      (.once child "close" #(js/clearTimeout timer))
      (.end (.-stdin child))
      (swap! state assoc :child nil))))

(defn- rest-later!
  "A program that hasn't been asked for a while gives its memory back."
  [{:keys [state] :as workshop}]
  (let [idle-milliseconds (* 10 60 1000)]
    (js/clearTimeout (:idle-timer @state))
    (swap! state assoc :idle-timer (js/setTimeout #(let-go! workshop) idle-milliseconds))))

(defn- look-at-saves!
  "Builds again for one that the last build lacks. A build under way may
  still have read it, as its answer will tell. Only new code can stop one,
  since the script may write its other files while it builds."
  [{:keys [state script directory] :as workshop}]
  (let [{:keys [build last-build saves]} @state
        saved-at #(files/saved-at (files/absolute-path directory %))
        news (filterv #(makers/news? script last-build % saved-at) saves)]
    (if build
      (when (some #(makers/code? script %) news) (build! workshop))
      (do (swap! state assoc :saves #{})
          (when (seq news) (build! workshop))))))

(defn- answered! [{:keys [state on-answer] :as workshop} answer]
  (swap! state #(-> % (assoc :build nil) (update :last-build makers/after-build answer)))
  (when-not (:closed? @state)
    (rest-later! workshop)
    (on-answer answer)
    (look-at-saves! workshop)))

(defn- answer-in
  "nil for a line that isn't one."
  [line]
  (when (string/starts-with? line answer-mark)
    (try
      (update-keys (js->clj (js/JSON.parse (subs line (count answer-mark)))) keyword)
      (catch :default _ nil))))

(defn- hear!
  "`lines` keeps what came last, for a program that ends without an answer."
  [workshop ^js child ^js stream lines]
  (let [unfinished (atom "")
        lines-kept 12
        take-line! (fn [line]
                     (if-let [answer (answer-in line)]
                       (when (identical? child (:child @(:state workshop)))
                         (answered! workshop answer))
                       (when-not (string/blank? line)
                         (swap! lines #(vec (take-last lines-kept (conj % line)))))))]
    (.setEncoding stream "utf8")
    (.on stream "data"
         (fn [text]
           (let [parts (string/split (str @unfinished text) #"\r?\n" -1)]
             (reset! unfinished (peek parts))
             (run! take-line! (pop parts)))))
    ;; The last line may have no end of its own.
    (.on stream "end" #(take-line! @unfinished))))

(defn- start! [{:keys [state directory] [program & arguments] :command :as workshop}]
  (let [^js child (.spawn child-process program (into-array arguments) #js {:cwd directory :windowsHide true})
        lines (atom [])
        ended! (fn [answer]
                 (when (identical? child (:child @state))
                   (swap! state assoc :child nil)
                   (when (:build @state) (answered! workshop answer))))]
    (swap! state assoc :child child)
    (hear! workshop child (.-stdout child) lines)
    (hear! workshop child (.-stderr child) lines)
    (.on (.-stdin child) "error" (fn [_error] nil))
    (.on child "error" (fn [^js error]
                         (ended! (if (= "ENOENT" (.-code error))
                                   {:problem (str program " was not found.") :missing? true}
                                   {:problem (.-message error)}))))
    (.on child "close" (fn [exit-code]
                         (ended! (if (= 0 exit-code)
                                   {}
                                   {:problem (or (peek @lines) (str program " ended with status " exit-code "."))}))))))

(defn build!
  "Leaves a build under way alone, unless it seems stuck."
  [{:keys [state on-build] :as workshop}]
  (let [{:keys [^js child build closed?]} @state
        now (js/Date.now)
        stuck-milliseconds 30000]
    (cond
      closed? nil
      (and build (< (- now (:started build)) stuck-milliseconds)) nil
      :else (do (js/clearTimeout (:idle-timer @state))
                (swap! state assoc :build {:started now})
                (when (and build child)
                  (swap! state assoc :child nil)
                  (.kill child "SIGKILL"))
                (on-build)
                (if (:child @state)
                  (.write (.-stdin child) "\n")
                  (start! workshop))))))

(defn saved!
  "To be told of every file in the directory that is saved."
  [{:keys [state] :as workshop} path]
  (let [settle-milliseconds 60]
    (js/clearTimeout (:settle-timer @state))
    (swap! state #(-> %
                      (update :saves conj path)
                      (assoc :settle-timer (js/setTimeout (fn [] (look-at-saves! workshop)) settle-milliseconds))))))

(defn close! [{:keys [state] :as workshop}]
  (run! js/clearTimeout ((juxt :idle-timer :settle-timer) @state))
  (swap! state assoc :closed? true)
  (let-go! workshop))
