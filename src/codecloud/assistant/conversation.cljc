(ns codecloud.assistant.conversation
  "One conversation with a :model: the :turns it is sent, and what was :said
  last, for the Tours pane."
  (:require [clojure.string :as string]))

(def most-rounds
  "Rounds of tool calls before the model stops and lets the person decide."
  24)

(def most-result-characters
  "Longer tool results are cut, and say so."
  20000)

(def reply-token-cap
  "For APIs that ask for a cap."
  4096)

(def empty-conversation {:turns [] :said nil})

(defn system-prompt
  "`pins?` when the hub lets agents pin notes."
  [hub-instructions cloud-name pins?]
  (string/join
   "\n\n"
   (remove string/blank?
           [(str "You give tours in CodeCloud, the VS Code extension that shows the codebase "
                 (when (seq cloud-name) (str "called " cloud-name " "))
                 "as a cloud of pages, one for each namespace or file. The person asks for tours of this codebase, "
                 "and you write them from what the tools find, looking before answering.")
            hub-instructions
            (str "When the question says this or here, start from viewer_focus, which says what the person is "
                 "looking at. Name places as path:line, counting lines from 1"
                 (when pins? ", and use point_out for a place the person should see") ". You read and "
                 "explain; you cannot change files, so propose a change on a tour's card. "
                 "Answer briefly and concretely, in Markdown.")
            (str "On a tour, what the person picks or types on a card comes to you as their next message, so never wait for "
                 "it. Answer what they type on the card, with tour_answer, and end your turn with a word or two. CodeCloud "
                 "makes the change they pick, so often there is nothing left for you to do. Write a tour a few "
                 "slides at a time, since your replies are cut off when they get long.")])))

(defn tool-definitions
  "[{:name :description :schema}]."
  [hub-tools]
  (mapv (fn [tool]
          {:name (get tool "name")
           :description (get tool "description")
           :schema (or (get tool "inputSchema") {"type" "object" "properties" {}})})
        hub-tools))

(defn clipped-result [text]
  (if (> (count text) most-result-characters)
    (str (subs text 0 most-result-characters) "\n\n[The result went on; ask for less to see the rest.]")
    text))

(defn for-model
  "The conversation to go on in with that model. One that another model
  began starts anew: a provider can refuse replies that aren't its own."
  [{model-before :model :as conversation} model]
  (assoc (if (contains? #{nil model} model-before) conversation empty-conversation) :model model))

(defn asked [conversation text]
  (-> conversation
      (update :turns conj {:role :user :text text})
      (assoc :said nil)))

(defn replied
  "`reply` is {:text :tool-calls}, with its :reasoning when the provider
  wants that back."
  [conversation {:keys [text tool-calls] :as reply}]
  (cond-> conversation
    (not (string/blank? text)) (assoc :said text)
    (or (seq text) (seq tool-calls)) (update :turns conj (merge {:role :assistant :text text :tool-calls (vec tool-calls)}
                                                               (select-keys reply [:reasoning])))))

(defn tools-answered
  "`results` are {:id :name :text :error?}, in the order of the calls."
  [conversation results]
  (update conversation :turns conj {:role :tool :results (vec results)}))

(defn noted
  "What CodeCloud has to say of it, such as a key that is refused."
  [conversation text]
  (assoc conversation :said text))
