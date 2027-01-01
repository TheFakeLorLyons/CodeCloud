(ns codecloud.harness.editing
  "Stands in for VS Code's documents: edits, formatting, new files, and
  what its languages would say."
  (:require [clojure.string :as string]
            [codecloud.harness.codebase :as codebase]
            [codecloud.harness.common :as common]
            [codecloud.harness.intents :as intents]
            [codecloud.harness.tours :as tours]
            [codecloud.model.new-file :as new-file]
            [codecloud.model.source :as source]
            [codecloud.model.tour :as tour]
            [codecloud.presentation.clojure-format :as clojure-format]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.forms-state :as forms-state]))

(defonce asked-intents (atom []))

(defmethod common/answer! :view/ask [bundle {:keys [id intent arguments]} deliver!]
  (swap! asked-intents conj intent)
  (let [paths (map :path (apply concat (vals (:sources bundle))))]
    (common/later! deliver! 30 {:type :host/answer :id id
                                :value (intents/answer (partial codebase/bundle-text bundle) paths intent arguments)})))

(defn- bracket-problems [text]
  (for [{[line column] :start :keys [closed? kind]} (forms-state/read-forms (editing-state/text-lines text))
        :when (and (not closed?) (not= :atom kind))]
    {:line line :column column :end-line line :end-column (inc column) :severity :error
     :message "This bracket is never closed." :source "harness" :code "unclosed-bracket"}))

(defonce ^:private reported-problems (atom {}))

(defn- report-problems! [deliver! path text]
  (let [problems (when (string/ends-with? path ".clj") (vec (bracket-problems text)))]
    (swap! reported-problems #(if (seq problems) (assoc % path problems) (dissoc % path)))
    (common/later! deliver! 260 {:type :host/diagnostics :files @reported-problems})))

(defmethod common/answer! :view/edit [bundle {:keys [path revision text replaced] [line column end-line end-column] :range} deliver!]
  (let [before (or (get @codebase/edited-texts path) (codebase/bundle-text bundle path)
                   (some #(when (= path (:path %)) (:text %)) (mapcat :files (vals @codebase/made-files)))
                   "")
        start (source/offset-of before [line column])
        updated (source/spliced before [[start (source/offset-of before [end-line end-column]) text]])]
    (swap! codebase/edited-texts assoc path updated)
    (when @tours/given-tour
      (swap! tours/given-tour tour/with-typing before {:file path :start start :from replaced :to text}))
    (common/later! deliver! 30 {:type :host/edited :path path :revision revision :content-key (str "edited:" revision) :dirty? true})
    (when @tours/given-tour
      ;; As they are by then, since one may be picked meanwhile.
      (js/setTimeout #(deliver! (tours/answers-message)) 60))
    (report-problems! deliver! path updated)))

(defmethod common/answer! :view/format [_bundle {:keys [path language revision epoch text start-line end-line]} deliver!]
  (let [lines (editing-state/text-lines text)
        [first-line last-line] (if start-line [start-line end-line] [0 (dec (count lines))])]
    (common/later! deliver! 40 {:type :host/formatted :path path :revision revision :epoch epoch
                                :text (if (= :clojure language)
                                        (string/join "\n" (clojure-format/reindent lines first-line first-line last-line))
                                        text)})))

(defn- made-node [path namespace-name text]
  (let [lines (editing-state/text-lines text)
        line-count (count lines)]
    {:definitions [] :parse-error? false :name namespace-name :cycle-id nil :external-requires [] :hotspots []
     :requires [] :id namespace-name :kind :namespace :namespace namespace-name :required-by []
     :files [(merge {:path path :dialect (last (string/split path #"\.")) :content-key (str "made:" path) :parse-error nil}
                    (source/line-measures lines))]
     :doc nil :flag-counts {}
     :metrics {:definitions 0 :dependents 0 :functions 0 :lines line-count :references 0 :complection 0
               :external-dependencies 0 :flags 0 :dependencies 0}
     :importance 0.1}))

(defmethod common/answer! :view/new-file [bundle {:keys [directory]} deliver!]
  (let [prefix (if (string/blank? directory) "" (str directory "/"))
        typed (or (some-> js/window .-codecloudNewFileName) (js/prompt "The new file's path" prefix))
        problem (when typed (new-file/name-problem typed))]
    (cond
      (nil? typed) nil
      problem (common/show-toast! problem)
      :else
      (let [path (string/trim typed)
            snapshot (codebase/working-snapshot bundle)
            [text line column] (new-file/starting-text snapshot path)
            namespace-name (new-file/namespace-name snapshot path)]
        (if (string/blank? text)
          (common/show-toast! (str "The extension would open " path " in an editor."))
          (do (swap! codebase/made-files assoc namespace-name {:node (made-node path namespace-name text)
                                                               :files [{:path path :text text}]})
              (common/later! deliver! 30 {:type :host/created :path path :line line :column column})
              (codebase/snapshot-later! deliver! 400 (codebase/working-snapshot bundle))))))))

(defmethod common/answer! :view/save [_bundle {:keys [path]} deliver!]
  (common/show-toast! (str "The extension would save " path "."))
  (common/later! deliver! 60 {:type :host/dirty :path path :dirty? false}))
