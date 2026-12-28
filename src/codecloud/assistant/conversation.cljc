(ns codecloud.assistant.conversation
  "One conversation with the assistant: the turns for the model, and the
  entries the pane shows. An entry's :version counts its changes, for
  redrawing."
  (:require [clojure.string :as string]))

(def most-rounds
  "Rounds of tool calls before the assistant stops and lets the person decide."
  24)

(def most-result-characters
  "Longer tool results are cut, and say so."
  20000)

(def reply-token-cap
  "For APIs that ask for a cap."
  4096)

(def empty-conversation {:turns [] :entries [] :next-id 1})

(defn system-prompt
  "`pins?` when the hub lets agents pin notes."
  [hub-instructions cloud-name pins?]
  (string/join
   "\n\n"
   (remove string/blank?
           [(str "You are the assistant built into CodeCloud, the VS Code extension that shows the codebase "
                 (when (seq cloud-name) (str "called " cloud-name " "))
                 "as a cloud of pages, one for each namespace or file. The person asks about this codebase from "
                 "the cloud, and you answer from what the tools find, looking before answering.")
            hub-instructions
            (str "When the question says this or here, start from viewer_focus, which says what the person is "
                 "looking at. Name places as path:line, counting lines from 1, which the person can click to fly "
                 "there" (when pins? ", and use point_out for a place the person should see") ". You read and "
                 "explain; you cannot change files, so say what to change and where. Answer briefly and concretely, "
                 "in Markdown.")])))

(defn tool-definitions
  "[{:name :title :description :schema}]."
  [hub-tools]
  (mapv (fn [tool]
          {:name (get tool "name")
           :title (get tool "title")
           :description (get tool "description")
           :schema (or (get tool "inputSchema") {"type" "object" "properties" {}})})
        hub-tools))

(defn tool-target
  "What the call is about, for the pane, or nil."
  [input]
  (let [target (some #(let [value (get input %)] (when (and (string? value) (seq value)) value))
                     ["file" "page" "name" "from" "folder" "directory" "intent"])
        line (get input "line")
        center (get input "center")]
    (when target
      (str target
           (when (seq (get input "to")) (str " to " (get input "to")))
           (cond
             (number? line) (str ":" line)
             (number? center) (str ":" (inc center)))))))

(defn clipped-result [text]
  (if (> (count text) most-result-characters)
    (str (subs text 0 most-result-characters) "\n\n[The result went on; ask for less to see the rest.]")
    text))

;; Entries

(defn- with-entry [{:keys [next-id] :as conversation} entry]
  [(-> conversation
       (update :entries conj (assoc entry :id next-id :version 1))
       (assoc :next-id (inc next-id)))
   next-id])

(defn- revise-entry [conversation id change]
  (update conversation :entries
          (fn [entries]
            (mapv #(if (= id (:id %)) (-> % change (update :version inc)) %) entries))))

(defn asked [conversation text]
  (-> conversation
      (update :turns conj {:role :user :text text})
      (with-entry {:kind :question :text text})
      first))

(defn reply-begun
  "[conversation id]."
  [conversation]
  (with-entry conversation {:kind :answer :text "" :streaming? true}))

(defn reply-streamed [conversation id text]
  (revise-entry conversation id #(assoc % :text text)))

(defn replied
  "`reply` is {:text :tool-calls}. The entry goes when it said nothing."
  [conversation id {:keys [text tool-calls]}]
  (let [ended (if (string/blank? text)
                (update conversation :entries (fn [entries] (filterv #(not= id (:id %)) entries)))
                (revise-entry conversation id #(assoc % :text text :streaming? false)))]
    (cond-> ended
      (or (seq text) (seq tool-calls)) (update :turns conj {:role :assistant :text text :tool-calls (vec tool-calls)}))))

(defn tool-begun
  "[conversation id]."
  [conversation {tool-name :name :keys [input]} title]
  (with-entry conversation {:kind :tool :name tool-name :title (or title tool-name) :target (tool-target input) :status :running}))

(defn tool-ended [conversation id {:keys [text error?]}]
  (revise-entry conversation id #(assoc % :status (if error? :failed :done) :result text)))

(defn tools-answered
  "`results` are {:id :name :text :error?}, in the order of the calls."
  [conversation results]
  (update conversation :turns conj {:role :tool :results (vec results)}))

(defn noted [conversation text]
  (first (with-entry conversation {:kind :notice :text text})))

(defn shown
  "For the pane, with tool results cut short."
  [{:keys [entries]}]
  (let [most-shown-characters 4000]
    (mapv (fn [{:keys [result] :as entry}]
            (if (and (string? result) (> (count result) most-shown-characters))
              (assoc entry :result (str (subs result 0 most-shown-characters) "\n…"))
              entry))
          entries)))
