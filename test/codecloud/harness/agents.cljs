(ns codecloud.harness.agents
  "Stand-ins for the hub's agents and for a model of one's own."
  (:require [clojure.string :as string]
            [codecloud.harness.common :as common]))

(def present-agents (atom []))

(def ^:private reporting-level (atom :full))

(def ^:private wavescope-bands (atom :fine))

(def ^:private listen-on-tours? (atom false))

(defn agents-message []
  {:type :host/agents
   :serving? (not= "off" (common/query-parameter "agents"))
   :url "http://127.0.0.1:41234/mcp"
   :agents @present-agents
   :reporting @reporting-level
   :wavescope-bands @wavescope-bands
   :listen-on-tours? @listen-on-tours?
   :problem nil})

(def acted-presence (atom {:agents [] :pins []}))

(defn demo-presence
  "Claude Code reads core.clj and pins it, and opencode has changed util.clj."
  [now]
  (let [seconds 1000]
    {:agents [{:id "session-1" :name "Claude Code" :client "claude-code" :initials "CC" :hue 235
               :since (- now (* 600 seconds)) :last-at (- now (* 5 seconds)) :present? true
               :place {:path "src/orchard/core.clj" :line 5} :doing "reading core.clj around line 5" :intent nil
               :reads [{:path "src/orchard/core.clj" :start 1 :end 12 :at (- now (* 5 seconds))}]
               :changes []}
              {:id "session-2" :name "opencode" :client "opencode" :initials "Op" :hue 150
               :since (- now (* 900 seconds)) :last-at (- now (* 20 seconds)) :present? true
               :place {:path "src/orchard/util.clj" :line 4} :doing "changing util.clj" :intent "tidying clamp"
               :reads [{:path "src/orchard/util.clj" :start 1 :end 26 :at (- now (* 90 seconds))}]
               :changes [{:path "src/orchard/util.clj" :start 4 :end 5 :added 2 :removed 1 :at (- now (* 20 seconds))
                          :credited? true}]}]
     :pins [{:id "pin-1" :agent-id "session-1" :path "src/orchard/core.clj" :line 9 :note "grow repeats plant"
             :at (- now (* 8 seconds))}]}))

(defn presence-message []
  (assoc @acted-presence :type :host/presence))

;; A stand-in for a model, which works a while and then says something.
;; Asked for something endless, it works until it is stopped.

(def acted-model (atom {:model nil :running? false :said nil}))

(defn model-message []
  (assoc @acted-model :type :host/assistant))

(defmethod common/answer! :view/assistant-ask [_bundle {:keys [text]} deliver!]
  (let [work-milliseconds 1500]
    (swap! acted-model assoc :running? true :said "Let me look at the cloud first.")
    (deliver! (model-message))
    (js/setTimeout (fn []
                     (when (and (:running? @acted-model) (not (string/includes? text "endless")))
                       (swap! acted-model assoc :running? false :said "**orchard.core** grows trees in `plant`.")
                       (deliver! (model-message))))
                   work-milliseconds)))

(defmethod common/answer! :view/assistant-stop [_bundle _message deliver!]
  (swap! acted-model assoc :running? false :said "Stopped.")
  (deliver! (model-message)))

(defmethod common/answer! :view/assistant-model [_bundle _message deliver!]
  (common/show-toast! "CodeCloud: Choose a Model for Tours opens here; the harness picks its stand-in.")
  (swap! acted-model assoc :model "stand-in")
  (common/later! deliver! 300 (model-message)))

(defmethod common/answer! :view/dismiss-pin [_bundle {:keys [pin-id]} deliver!]
  (swap! acted-presence update :pins (fn [pins] (filterv #(not= pin-id (:id %)) pins)))
  (common/later! deliver! 60 (presence-message)))

(defmethod common/answer! :view/connect-agent [_bundle {:keys [prompt]} deliver!]
  (common/show-toast! "CodeCloud: Connect an Agent opens here; the harness connects a pretend Claude Code.")
  (if prompt
    (common/later! deliver! 200 {:type :host/start-agent :prompt prompt})
    (do (swap! present-agents conj {:name (if (seq @present-agents) (str "Claude Code " (inc (count @present-agents))) "Claude Code")
                                    :since (js/Date.now)})
        (common/later! deliver! 400 (agents-message)))))

(defmethod common/answer! :view/connect-running [_bundle {:keys [agent tab]} deliver!]
  (common/later! deliver! 200 {:type :host/hub-command :agent agent :tab tab :text "/reload-plugins" :at (js/Date.now)}))

(defmethod common/answer! :view/agents-reporting [_bundle {:keys [level]} deliver!]
  (reset! reporting-level level)
  (common/later! deliver! 200 (agents-message)))

(defmethod common/answer! :view/listen-on-tours [_bundle {:keys [listen?]} deliver!]
  (reset! listen-on-tours? listen?)
  (common/later! deliver! 200 (agents-message)))

(defmethod common/answer! :view/agents-wavescope-bands [_bundle {:keys [bands]} deliver!]
  (reset! wavescope-bands bands)
  (common/later! deliver! 200 (agents-message)))
