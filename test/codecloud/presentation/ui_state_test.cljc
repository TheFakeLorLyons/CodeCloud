(ns codecloud.presentation.ui-state-test
  (:require [clojure.string]
            [clojure.test :refer [deftest is testing]]
            [codecloud.presentation.arranging :as arranging]
            [codecloud.presentation.display-settings :as display-settings]
            [codecloud.presentation.edit-session :as edit-session]
            [codecloud.presentation.editing-state :as editing-state]
            [codecloud.presentation.layer-coloring :as layer-coloring]
            [codecloud.presentation.search :as search]
            [codecloud.presentation.shown :as shown]
            [codecloud.presentation.ui-state :as ui-state]))

(defn- snapshot-with-id [snapshot-id]
  {:id snapshot-id
   :namespaces {"app.core" {:name "app.core" :language :clojure :importance 1.0 :files [{:path "src/app/core.clj"}]}
                "app.db" {:name "app.db" :language :clojure :importance 0.4 :files [{:path "src/app/db.clj"}]}}
   :edges []})

(def ^:private commits
  [{:sha "c3" :subject "newest"} {:sha "c2" :subject "middle"} {:sha "c1" :subject "oldest"}])

(defn- run-events [events]
  (ui-state/handle-all ui-state/initial-state events))

(defn- sent-types [effects]
  (keep (fn [[effect-kind message]] (when (= :send effect-kind) (:type message))) effects))

(deftest snapshots-show-when-requested
  (let [{:keys [state effects]} (run-events [[:ready]
                                             [:host {:type :host/snapshot :snapshot (snapshot-with-id :working-tree)}]])]
    (is (= [:view/ready] (sent-types effects)))
    (is (= :working-tree (get-in state [:snapshot :id])))
    (is (some #{[:snapshot-shown :working-tree]} effects)))
  (testing "a working-tree update while viewing history does not pull the view away"
    (let [{:keys [state]} (run-events [[:host {:type :host/history :commits commits :available? true}]
                                       [:host {:type :host/snapshot :snapshot (snapshot-with-id :working-tree)}]
                                       [:select-snapshot "c2"]
                                       [:host {:type :host/snapshot :snapshot (snapshot-with-id "c2")}]
                                       [:host {:type :host/snapshot :snapshot (assoc (snapshot-with-id :working-tree) :label "newer")}]])]
      (is (= "c2" (get-in state [:snapshot :id])))
      (is (= "newer" (get-in state [:working-snapshot :label]))))))

(deftest snapshot-differences
  (let [working (assoc (snapshot-with-id :working-tree) :time 100)
        loaded (:state (run-events [[:host {:type :host/snapshot :snapshot working}]]))
        grown (assoc-in working [:namespaces "app.db" :importance] 0.6)
        difference {:base-time 100 :changed {"app.db" (get-in grown [:namespaces "app.db"])} :removed [] :parts {:time 200}}]
    (testing "a difference from the snapshot held shows the snapshot it makes"
      (let [{:keys [state effects]} (ui-state/handle loaded [:host (assoc difference :type :host/snapshot-patch)])]
        (is (= (assoc grown :time 200) (:working-snapshot state)))
        (is (= 0.6 (get-in state [:snapshot :namespaces "app.db" :importance])))
        (is (some #{[:snapshot-shown :working-tree]} effects))
        (is (empty? (sent-types effects)))))
    (testing "a difference from another snapshot asks the host for the snapshot whole"
      (let [{:keys [state effects]} (ui-state/handle loaded [:host (assoc difference :type :host/snapshot-patch :base-time 50)])]
        (is (= working (:working-snapshot state)))
        (is (= [:view/select-snapshot] (sent-types effects)))
        (is (= :working-tree (get-in (first (keep (fn [[effect-kind message]] (when (= :send effect-kind) message)) effects))
                                     [:snapshot-id])))))))

(deftest history-stepping-and-playback
  (let [loaded (:state (run-events [[:host {:type :host/history :commits commits :available? true}]
                                    [:host {:type :host/snapshot :snapshot (snapshot-with-id :working-tree)}]]))]
    (testing "stepping back from the working tree goes to the newest commit"
      (let [{:keys [state effects]} (ui-state/handle loaded [:step-history -1])]
        (is (= "c3" (:requested-snapshot-id state)))
        (is (= [:view/select-snapshot] (sent-types effects)))))
    (testing "stepping forward from the newest commit returns to the working tree at once"
      (let [at-newest (:state (ui-state/handle-all loaded [[:select-snapshot "c3"]
                                                           [:host {:type :host/snapshot :snapshot (snapshot-with-id "c3")}]]))
            {:keys [state effects]} (ui-state/handle at-newest [:step-history 1])]
        (is (= :working-tree (get-in state [:snapshot :id])))
        (is (empty? (sent-types effects)))))
    (testing "playback starts at the oldest commit and ends on the working tree"
      (let [{started :state} (ui-state/handle loaded [:toggle-playback])
            _ (is (= "c1" (:requested-snapshot-id started)))
            _ (is (true? (:playing? started)))
            waiting (ui-state/handle started [:playback-tick])
            _ (is (= "c1" (get-in waiting [:state :requested-snapshot-id])) "ticks wait for the requested snapshot")
            final-state (:state (ui-state/handle-all started
                                                     [[:host {:type :host/snapshot :snapshot (snapshot-with-id "c1")}]
                                                      [:playback-tick]
                                                      [:host {:type :host/snapshot :snapshot (snapshot-with-id "c2")}]
                                                      [:playback-tick]
                                                      [:host {:type :host/snapshot :snapshot (snapshot-with-id "c3")}]
                                                      [:playback-tick]]))]
        (is (= :working-tree (get-in final-state [:snapshot :id])))
        (is (false? (:playing? final-state)))))))

(deftest lifting-and-sources
  (let [loaded (:state (run-events [[:host {:type :host/snapshot :snapshot (snapshot-with-id :working-tree)}]]))
        {clicked :state click-effects :effects} (ui-state/handle loaded [:click-namespace "app.db"])
        db-key (shown/source-key (:snapshot loaded) "app.db")]
    (is (= "app.db" (:focused-id clicked)))
    (is (some #{[:lift "app.db"]} click-effects))
    (is (= [:view/request-sources] (sent-types click-effects)))
    (testing "a second request for the same source is not sent"
      (is (empty? (sent-types (:effects (ui-state/handle clicked [:need-sources ["app.db"]])))))
      (let [files [{:path "src/app/db.clj" :text "(ns app.db)"}]
            {with-source :state arrival-effects :effects}
            (ui-state/handle clicked [:host {:type :host/sources
                                             :entries [{:source-key db-key :namespace-id "app.db" :files files}]}])]
        (is (= files (shown/source-of with-source "app.db")))
        (is (some #{[:source-arrived db-key]} arrival-effects))
        (is (empty? (sent-types (:effects (ui-state/handle with-source [:need-sources ["app.db"]])))))))
    (testing "requests come in batches of what is still missing"
      (let [{:keys [effects]} (ui-state/handle loaded [:need-sources ["app.core" "app.db" "app.missing"]])
            [[_ message]] effects]
        (is (= ["app.core" "app.db"] (map :namespace-id (:namespaces message))))))
    (testing "drawing takes a new key once the committed text to compare with changes, though the text stays"
      (let [node {:files [{:path "src/app/db.clj"}]}
            changed-since (fn [blob] (assoc-in node [:files 0 :base-key] blob))]
        (is (= db-key (shown/drawn-source-key db-key node)) "an unchanged page keeps its source's key")
        (is (distinct? db-key
                       (shown/drawn-source-key db-key (changed-since "1a2b"))
                       (shown/drawn-source-key db-key (changed-since "3c4d"))))))
    (testing "clicking again sets the page down; escape does too"
      (is (nil? (:focused-id (:state (ui-state/handle clicked [:click-namespace "app.db"])))))
      (is (some #{[:set-down "app.db"]} (:effects (ui-state/handle clicked [:escape])))))
    (testing "a click that lands after its page left the cloud lifts nothing"
      (let [hidden (:state (ui-state/handle loaded [:hide-page "app.db"]))
            {:keys [state effects]} (ui-state/handle hidden [:click-namespace "app.db"])]
        (is (nil? (:focused-id state)))
        (is (empty? effects))))))

(deftest filters-and-views
  (let [loaded (:state (run-events [[:host {:type :host/snapshot :snapshot (snapshot-with-id :working-tree)}]
                                    [:host {:type :host/views :views {"core" {:include ["/src/app/core.clj"] :ignore []}}}]
                                    [:click-namespace "app.db"]]))
        {hidden :state hide-effects :effects} (ui-state/handle loaded [:hide-page "app.db"])]
    (is (= #{"app.core"} (shown/visible-ids hidden)))
    (is (nil? (:focused-id hidden)) "a lifted page that the filter hides is set down")
    (is (= [:view/save-preference] (sent-types hide-effects)))
    (is (= #{"app.core"} (shown/visible-ids (:state (ui-state/handle loaded [:toggle-view "core"])))))
    (is (= #{"app.core" "app.db"} (shown/visible-ids (:state (ui-state/handle hidden [:clear-filter])))))
    (testing "the current filter saves as a named view"
      (let [{:keys [effects]} (ui-state/handle hidden [:save-view "  without db "])
            [[_ message]] effects]
        (is (= {:type :view/save-view :name "without db" :selection {:include [] :ignore ["/src/app/db.clj"]}}
               message))))
    (is (empty? (:effects (ui-state/handle hidden [:save-view "   "]))))
    (testing "arriving from the editor at a hidden namespace shows it again"
      (let [{:keys [state effects]} (ui-state/handle hidden [:host {:type :host/arrive :path "src/app/db.clj" :line 2}])]
        (is (contains? (shown/visible-ids state) "app.db"))
        (is (some #(= :arrive (first %)) effects)))))
  (let [{:keys [state effects]} (run-events [[:toggle-display-mode]])]
    (is (= :names (:display-mode state)))
    (is (= [:view/save-preference] (sent-types effects))))
  (is (= :names (:display-mode (:state (run-events [[:host {:type :host/init :display-mode :names}]]))))))

(deftest arriving-from-the-editor
  (testing "an arrival before the snapshot waits for it"
    (let [{:keys [state effects]} (run-events [[:host {:type :host/arrive :path "src/app/db.clj" :line 12 :text-scale 0.6}]
                                               [:host {:type :host/snapshot :snapshot (snapshot-with-id :working-tree)}]])]
      (is (nil? (:arrival state)))
      (is (some #{[:arrive {:path "src/app/db.clj" :line 12 :text-scale 0.6 :namespace-id "app.db"}]} effects))))
  (testing "an arrival while viewing history returns to the working tree"
    (let [{:keys [state effects]} (run-events [[:host {:type :host/history :commits commits :available? true}]
                                               [:host {:type :host/snapshot :snapshot (snapshot-with-id :working-tree)}]
                                               [:select-snapshot "c1"]
                                               [:host {:type :host/snapshot :snapshot (snapshot-with-id "c1")}]
                                               [:host {:type :host/arrive :path "src/app/core.clj" :line 3}]])]
      (is (= :working-tree (get-in state [:snapshot :id])))
      (is (some #(= :arrive (first %)) effects)))))

(deftest searching
  (let [loaded (:state (run-events [[:host {:type :host/snapshot :snapshot (snapshot-with-id :working-tree)}]]))
        {:keys [state effects]} (ui-state/handle-all loaded [[:open-search] [:search-query "db"] [:search-submit]])]
    (is (= "app.db" (:focused-id state)))
    (is (some #{[:lift "app.db"]} effects))
    (is (false? (get-in state [:search :open?]))))
  (testing "the arrow keys choose among the results, most important first, and wrap around"
    (let [loaded (:state (run-events [[:host {:type :host/snapshot :snapshot (snapshot-with-id :working-tree)}]]))
          searched (:state (ui-state/handle-all loaded [[:open-search] [:search-query "app"]]))]
      (is (= ["app.core" "app.db"] (search/search-results searched)))
      (is (= "app.db" (:focused-id (:state (ui-state/handle-all searched [[:search-move 1] [:search-submit]])))))
      (is (= "app.db" (:focused-id (:state (ui-state/handle-all searched [[:search-move -1] [:search-submit]])))))
      (is (= "app.core" (:focused-id (:state (ui-state/handle-all searched [[:search-move 1] [:search-move 1]
                                                                             [:search-submit]])))))
      (is (= 0 (get-in (:state (ui-state/handle-all searched [[:search-move 1] [:search-query "ap"]]))
                       [:search :selected]))
          "a new query starts at the top again")
      (is (= "app.db" (:focused-id (:state (ui-state/handle searched [:search-pick "app.db"]))))))))

(deftest editing-in-the-cloud
  (let [db-path "src/app/db.clj"
        loaded (:state (run-events [[:host {:type :host/snapshot :snapshot (snapshot-with-id :working-tree)}]
                                    [:host {:type :host/sources
                                            :entries [{:namespace-id "app.db" :source-key ["app.db" [nil]]
                                                       :files [{:path db-path :text "(ns app.db)\n(def x 1)\n"}]}]}]]))
        editing (:state (ui-state/handle loaded [:begin-editing {:namespace-id "app.db" :path db-path :position [1 8]
                                                                 :columns 1 :rows 2}]))]
    (testing "a click puts the caret into the file's text"
      (is (= {:namespace-id "app.db" :path db-path :columns 1 :rows 2} (:editing editing)))
      (is (= [1 8] (get-in editing [:buffers db-path :caret]))))
    (let [{:keys [state effects]} (ui-state/handle editing [:edit :type "0"])]
      (testing "typing sends each change to the host and marks the file unsaved"
        (is (= ["(ns app.db)" "(def x 10)"] (get-in state [:buffers db-path :lines])))
        (is (= [[:send {:type :view/edit :path db-path :range [1 8 1 8] :text "0" :replaced "" :revision 1 :epoch 0}]]
               effects))
        (is (contains? (:dirty-paths state) db-path)))
      (testing "moving the caret changes nothing in the file"
        (is (empty? (:effects (ui-state/handle state [:edit :move :left false])))))
      (testing "saving asks the host to save the file"
        (is (= [:view/save] (sent-types (:effects (ui-state/handle state [:save-file]))))))
      (testing "a buffer stays until the working tree catches up with its last edit"
        (let [acknowledged (:state (ui-state/handle-all state [[:host {:type :host/edited :path db-path :revision 1
                                                                      :content-key "k1" :dirty? true}]
                                                               [:end-editing]]))
              caught-up (assoc-in (snapshot-with-id :working-tree) [:namespaces "app.db" :files 0 :content-key] "k1")]
          (is (contains? (:buffers acknowledged) db-path))
          (is (empty? (:buffers (:state (ui-state/handle acknowledged [:host {:type :host/snapshot :snapshot caught-up}])))))))
      (testing "a change from elsewhere replaces the buffer's text, and later edits build on it"
        (let [rebased (:state (ui-state/handle state [:host {:type :host/document :path db-path :text "(ns app.db)\n"
                                                             :content-key "k2" :epoch 1 :dirty? true}]))]
          (is (= ["(ns app.db)"] (get-in rebased [:buffers db-path :lines])))
          (is (= 1 (:epoch (second (first (:effects (ui-state/handle rebased [:edit :type "x"])))))))))
      (testing "a change from elsewhere while no buffer is open still counts, so editing again builds on it"
        (let [caught-up (assoc-in (snapshot-with-id :working-tree) [:namespaces "app.db" :files 0 :content-key] "k1")
              settled (:state (ui-state/handle-all state [[:host {:type :host/edited :path db-path :revision 1
                                                                  :content-key "k1" :dirty? true}]
                                                          [:end-editing]
                                                          [:host {:type :host/snapshot :snapshot caught-up}]
                                                          [:host {:type :host/sources
                                                                  :entries [{:namespace-id "app.db" :source-key ["app.db" ["k1"]]
                                                                             :files [{:path db-path :text "(ns app.db)\n(def x 10)\n"}]}]}]
                                                          [:host {:type :host/document :path db-path :text "(ns app.db)\n(def x 2)\n"
                                                                  :content-key "k3" :epoch 4 :dirty? false}]]))
              resumed (ui-state/handle-all settled [[:begin-editing {:namespace-id "app.db" :path db-path :position [1 8]
                                                                    :columns 1 :rows 2}]
                                                    [:edit :type "5"]])]
          (is (empty? (:buffers settled)))
          (is (= [4] (map :epoch (filter #(= :view/edit (:type %)) (map second (:effects resumed))))))))
      (testing "saving elsewhere clears the unsaved mark"
        (is (empty? (:dirty-paths (:state (ui-state/handle state [:host {:type :host/dirty :path db-path :dirty? false}]))))))
      (testing "clicking another page stops editing"
        (is (nil? (:editing (:state (ui-state/handle state [:click-namespace "app.core"]))))))
      (testing "hiding the page stops editing"
        (is (nil? (:editing (:state (ui-state/handle state [:hide-page "app.db"])))))))
    (testing "escape and a click on the sky stop editing"
      (is (nil? (:editing (:state (ui-state/handle editing [:escape])))))
      (is (nil? (:editing (:state (ui-state/handle editing [:click-empty]))))))
    (testing "an untouched buffer leaves with its session"
      (is (empty? (:buffers (:state (ui-state/handle editing [:end-editing])))))))
  (testing "history is read-only"
    (let [historical (:state (run-events [[:select-snapshot "c1"] [:host {:type :host/snapshot :snapshot (snapshot-with-id "c1")}]]))
          {:keys [state]} (ui-state/handle historical [:begin-editing {:namespace-id "app.db" :path "src/app/db.clj"
                                                                       :position [0 0]}])]
      (is (nil? (:editing state)))
      (is (seq (:notices state)))))
  (testing "a file in a language without an adapter is read-only"
    (let [snapshot {:id :working-tree
                    :namespaces {"native/A.java" {:name "native/A.java" :kind :module :language :java
                                                  :files [{:path "native/A.java" :language :java}]}}
                    :edges []}
          loaded (:state (run-events [[:host {:type :host/snapshot :snapshot snapshot}]]))
          {:keys [state]} (ui-state/handle loaded [:begin-editing {:namespace-id "native/A.java" :path "native/A.java"
                                                                   :position [0 0]}])]
      (is (nil? (:editing state)))
      (is (seq (:notices state)))
      (is (not (edit-session/editable? loaded (get-in snapshot [:namespaces "native/A.java"]) "native/A.java"))))))

(defn- editing-db
  "The state editing src/app/db.clj, holding `text`, with the caret at
  `position`."
  [text position]
  (let [loaded (:state (run-events [[:host {:type :host/snapshot :snapshot (snapshot-with-id :working-tree)}]
                                    [:host {:type :host/sources
                                            :entries [{:namespace-id "app.db" :source-key ["app.db" [nil]]
                                                       :files [{:path "src/app/db.clj" :text text}]}]}]]))]
    (:state (ui-state/handle loaded [:begin-editing {:namespace-id "app.db" :path "src/app/db.clj" :position position
                                                     :columns 1 :rows 2}]))))

(defn- sent [effects]
  (keep (fn [[effect-kind message]] (when (= :send effect-kind) message)) effects))

(deftest brackets-pair-as-they-are-typed
  (let [{:keys [state effects]} (ui-state/handle (editing-db "(ns app.db)\n(def x )" [1 7]) [:edit :type "("])]
    (is (= ["(ns app.db)" "(def x ())"] (get-in state [:buffers "src/app/db.clj" :lines])))
    (is (= [1 8] (get-in state [:buffers "src/app/db.clj" :caret])))
    (is (= [{:type :view/edit :path "src/app/db.clj" :range [1 7 1 7] :text "()" :replaced "" :revision 1 :epoch 0}]
           (sent effects))))
  (testing "with VS Code's auto-closing of brackets turned off, a bracket comes alone"
    (is (= ["(ns app.db)" "(def x ()"]
           (get-in (:state (ui-state/handle (assoc-in (editing-db "(ns app.db)\n(def x )" [1 7]) [:settings :pairs-brackets?] false)
                                            [:edit :type "("]))
                   [:buffers "src/app/db.clj" :lines])))))

(deftest escape-takes-away-results-and-notices-first
  (let [editing (-> (editing-db "(ns app.db)\n(def x 1)" [1 9])
                    (assoc-in [:inline-results ["src/app/db.clj" 1]] {:status :error :text "Unable to resolve symbol"})
                    (assoc :notices ["The form at the caret is not closed."]))
        once (:state (ui-state/handle editing [:end-editing]))]
    (is (empty? (:inline-results once)))
    (is (empty? (:notices once)))
    (is (some? (:editing once)) "the first escape leaves the caret where it is")
    (is (nil? (:editing (:state (ui-state/handle once [:end-editing])))) "the next one stops editing"))
  (testing "away from editing, escape takes them away before setting pages down"
    (let [loaded (-> (:state (run-events [[:host {:type :host/snapshot :snapshot (snapshot-with-id :working-tree)}]
                                          [:click-namespace "app.db"]]))
                     (assoc :notices ["Saved."]))
          {:keys [state effects]} (ui-state/handle loaded [:escape])]
      (is (empty? (:notices state)))
      (is (= "app.db" (:focused-id state)))
      (is (empty? effects)))))

(deftest tab-formats-clojure-through-the-host
  (let [text "(defn f [x]\n(let [a 1\nb 2]\n(+ a b)))\n(def y 1)"
        editing (editing-db text [2 0])
        {:keys [effects]} (ui-state/handle editing [:tab])
        formatted "(defn f [x]\n  (let [a 1\n        b 2]\n    (+ a b)))\n(def y 1)"]
    (is (= [{:type :view/format :path "src/app/db.clj" :language :clojure :revision 0 :epoch 0 :text text
             :start-line 0 :end-line 3}]
           (sent effects)))
    (testing "the formatted text arrives as one change, sent on as an edit, which undo takes back"
      (let [{:keys [state effects]} (ui-state/handle editing [:host {:type :host/formatted :path "src/app/db.clj"
                                                                     :revision 0 :epoch 0 :text formatted}])]
        (is (= formatted (clojure.string/join "\n" (get-in state [:buffers "src/app/db.clj" :lines]))))
        (is (= [2 8] (get-in state [:buffers "src/app/db.clj" :caret])))
        (is (= [:view/edit] (map :type (sent effects))))
        (is (= text (clojure.string/join "\n" (get-in (:state (ui-state/handle state [:edit :undo]))
                                                     [:buffers "src/app/db.clj" :lines]))))))
    (testing "text formatted from an older revision is passed over"
      (let [typed (:state (ui-state/handle editing [:edit :type " "]))]
        (is (= (:buffers typed)
               (:buffers (:state (ui-state/handle typed [:host {:type :host/formatted :path "src/app/db.clj"
                                                                 :revision 0 :epoch 0 :text formatted}])))))))
    (testing "with a selection, or in another language, Tab indents"
      (let [selected (:state (ui-state/handle editing [:edit :select [2 0] [3 0]]))]
        (is (not-any? #(= :view/format (:type %)) (sent (:effects (ui-state/handle selected [:tab])))))
        (is (= "  b 2]" (get-in (:state (ui-state/handle selected [:tab])) [:buffers "src/app/db.clj" :lines 2])))))
    (testing "Shift+Alt+F formats the whole file"
      (is (= [{:type :view/format :path "src/app/db.clj" :language :clojure :revision 0 :epoch 0 :text text}]
             (sent (:effects (ui-state/handle editing [:format-code :file]))))))))

(deftest new-files-open-for-editing
  (let [loaded (:state (run-events [[:host {:type :host/snapshot :snapshot (snapshot-with-id :working-tree)}]]))]
    (is (= [{:type :view/new-file :directory "src/app"}] (sent (:effects (ui-state/handle loaded [:new-file "src/app"])))))
    (testing "without a folder named, the folder at hand: the edited file's, else the lifted page's, else the root"
      (is (= "src/app" (:directory (first (sent (:effects (ui-state/handle (editing-db "(ns app.db)" [0 0]) [:new-file nil])))))))
      (is (= "src/app" (:directory (first (sent (:effects (ui-state/handle (:state (ui-state/handle loaded [:click-namespace "app.core"]))
                                                                           [:new-file nil]))))))))
      (is (= "" (:directory (first (sent (:effects (ui-state/handle loaded [:new-file nil])))))))
    (let [created (:state (ui-state/handle loaded [:host {:type :host/created :path "src/app/extra.clj" :line 2 :column 0}]))
          with-page (assoc-in (snapshot-with-id :working-tree) [:namespaces "app.extra"]
                              {:name "app.extra" :importance 0.2 :files [{:path "src/app/extra.clj"}]})
          {shown :state shown-effects :effects} (ui-state/handle created [:host {:type :host/snapshot :snapshot with-page}])]
      (is (= "src/app/extra.clj" (get-in created [:pending-edit :path])) "it waits for the file's page")
      (is (= [:view/request-sources] (sent-types shown-effects)) "once the page shows, its text is asked for")
      (let [{:keys [state effects]} (ui-state/handle shown [:host {:type :host/sources
                                                                   :entries [{:namespace-id "app.extra"
                                                                              :source-key (shown/source-key with-page "app.extra")
                                                                              :files [{:path "src/app/extra.clj" :text "(ns app.extra)\n\n\n"}]}]}])]
        (is (some #{[:lift "app.extra"]} effects) "once its text is here, the page comes closer, as a click brings it")
        (is (= "app.extra" (:focused-id state)))
        (is (= "src/app/extra.clj" (get-in state [:editing :path])) "and editing begins")
        (is (= [2 0] (get-in state [:buffers "src/app/extra.clj" :caret])))
        (is (nil? (:pending-edit state)))))
    (testing "a file whose page never shows is let go"
      (let [waited (reduce (fn [state _] (:state (ui-state/handle state [:host {:type :host/snapshot :snapshot (snapshot-with-id :working-tree)}])))
                           (:state (ui-state/handle loaded [:host {:type :host/created :path "notes.txt" :line 0 :column 0}]))
                           (range 6))]
        (is (nil? (:pending-edit waited)))))))

(deftest problems-come-from-the-host
  (let [problems {"src/app/db.clj" [{:line 1 :column 5 :end-line 1 :end-column 6 :severity :warning
                                      :message "unused binding x" :source "clj-kondo" :code "unused-binding"}]}]
    (is (= problems (:diagnostics (:state (run-events [[:host {:type :host/diagnostics :files problems}]])))))))

(deftest lifting-folders
  (let [loaded (:state (run-events [[:host {:type :host/snapshot :snapshot (snapshot-with-id :working-tree)}]]))
        {lifted :state lift-effects :effects} (ui-state/handle loaded [:click-folder "src/app"])]
    (is (= "src/app" (:lifted-folder lifted)))
    (is (some #{[:lift-folder "src/app"]} lift-effects))
    (is (some #{[:set-down-folder "src/app"]} (:effects (ui-state/handle lifted [:click-folder "src/app"]))))
    (testing "a page lifts out of a lifted folder and sets down first"
      (let [with-page (:state (ui-state/handle lifted [:click-namespace "app.db"]))]
        (is (= ["app.db" "src/app"] ((juxt :focused-id :lifted-folder) with-page)))
        (let [once (:state (ui-state/handle with-page [:escape]))]
          (is (= [nil "src/app"] ((juxt :focused-id :lifted-folder) once)))
          (is (= [nil nil] ((juxt :focused-id :lifted-folder) (:state (ui-state/handle once [:escape]))))))))
    (testing "hiding a lifted folder sets it down"
      (let [{:keys [state effects]} (ui-state/handle lifted [:hide-folder "src/app"])]
        (is (nil? (:lifted-folder state)))
        (is (some #{[:set-down-folder "src/app"]} effects))))
    (testing "flying somewhere sets everything down"
      (is (some #{[:set-down-folder "src/app"]} (:effects (ui-state/handle lifted [:double-click-namespace "app.core"])))))))

(deftest arranging-coloring-and-spacing
  (let [loaded (:state (run-events [[:host {:type :host/snapshot :snapshot (snapshot-with-id :working-tree)}]]))]
    (testing "a shown snapshot colors its pages with the default layers"
      (is (= #{:folder :dependents} (:active-layers loaded)))
      (is (= #{"app.core" "app.db"} (set (keys (:page-colors loaded)))))
      (is (layer-coloring/colored-by-default? loaded)))
    (testing "changing the arrangement remembers it, puts moved pages back, and refits"
      (let [moved (:state (ui-state/handle loaded [:move-page "app.db" [1 2 3]]))
            {:keys [state effects]} (ui-state/handle moved [:set-arrangement :lines])]
        (is (= {"app.db" [1 2 3]} (:moved-pages moved)))
        (is (= :lines (:arrangement state)))
        (is (= {} (:moved-pages state)))
        (is (= [:view/save-preference] (sent-types effects)))
        (is (some #{[:refit]} effects))
        (is (empty? (:effects (ui-state/handle state [:set-arrangement :lines]))))))
    (testing "an unknown arrangement falls back to folders"
      (is (= :folders (:arrangement (:state (ui-state/handle (assoc loaded :arrangement :lines)
                                                             [:set-arrangement :sideways]))))))
    (testing "color layers turn on and off, and the choice is remembered"
      (let [{:keys [state effects]} (ui-state/handle loaded [:toggle-color-layer :folder])]
        (is (= #{:dependents} (:active-layers state)))
        (is (= [[:send {:type :view/save-preference :key :color-layers :value [:dependents]}]] effects))
        (is (not (layer-coloring/colored-by-default? state)))
        (is (= #{:dependents :length} (:active-layers (:state (ui-state/handle state [:toggle-color-layer :length])))))))
    (testing "folder clouds take their folders' colors unless the viewer turns that off"
      (is (true? (:tint-clouds? loaded)))
      (let [{:keys [state effects]} (ui-state/handle loaded [:toggle-cloud-tint])]
        (is (false? (:tint-clouds? state)))
        (is (= [[:send {:type :view/save-preference :key :tint-clouds? :value false}]] effects)))
      (is (false? (:tint-clouds? (:state (ui-state/handle loaded [:host {:type :host/init :tint-clouds? false}])))))
      (is (true? (:tint-clouds? (:state (ui-state/handle loaded [:host {:type :host/init}]))))))
    (testing "with every layer off, every page is gray"
      (let [state (:state (ui-state/handle loaded [:set-color-layers []]))]
        (is (= #{} (:active-layers state)))
        (is (every? nil? (vals (:page-colors state))))))
    (testing "layers the cloud does not offer are left out, and nil returns to the defaults"
      (let [chosen (:state (ui-state/handle loaded [:set-color-layers [:length :rainbow]]))]
        (is (= #{:length} (:active-layers chosen)))
        (is (= #{:folder :dependents} (:active-layers (:state (ui-state/handle chosen [:set-color-layers nil])))))))
    (testing "the cloud file's layers join the built-in ones"
      (let [state (:state (ui-state/handle loaded [:host {:type :host/views :views {}
                                                         :color-layers [{:key :cloud/tests :label "Tests"
                                                                         :patterns ["db.clj"] :colors ["pink"]}]}]))
            only-tests (:state (ui-state/handle state [:set-color-layers [:cloud/tests]]))]
        (is (= :cloud/tests (:key (peek (:layer-registry state)))))
        (is (some? (get-in only-tests [:page-colors "app.db"])))
        (is (nil? (get-in only-tests [:page-colors "app.core"])))))
    (testing "the totals open and close, and the choice is remembered"
      (let [{:keys [state effects]} (ui-state/handle loaded [:toggle-totals])]
        (is (true? (:totals-open? state)))
        (is (= [:view/save-preference] (sent-types effects)))
        (is (false? (:totals-open? (:state (ui-state/handle state [:toggle-totals])))))))
    (testing "spacing stays within its limits and steps by a ratio"
      (let [{:keys [least most]} arranging/spread-limits]
        (is (= most (:spread (:state (ui-state/handle loaded [:set-spread 99])))))
        (is (= least (:spread (:state (ui-state/handle loaded [:preview-spread 0])))))
        (is (< 1.2 (:spread (:state (ui-state/handle loaded [:step-spread 1]))) 1.3))))
    (testing "pages go back one at a time or all together"
      (let [moved (:state (ui-state/handle-all loaded [[:move-page "app.db" [1 0 0]] [:move-page "app.core" [0 1 0]]]))]
        (is (= ["app.core"] (keys (:moved-pages (:state (ui-state/handle moved [:put-back "app.db"]))))))
        (is (= {} (:moved-pages (:state (ui-state/handle moved [:reset-page-positions])))))))
    (testing "remembered preferences arrive with init"
      (let [initialized (:state (ui-state/handle loaded [:host {:type :host/init :arrangement :complection
                                                                :color-layers [:importance] :spread 1.6
                                                                :totals-open? true}]))]
        (is (= [:complection #{:importance} 1.6 true]
               ((juxt :arrangement :active-layers :spread :totals-open?) initialized)))))))

(def ^:private linked-snapshot
  {:id :working-tree
   :weights {:functions 1.0 :references 1.0 :lines 1.0}
   :namespaces {"app.core" {:id "app.core" :name "app.core" :importance 1.0 :files [{:path "src/app/core.clj"}]
                            :requires ["app.db"] :required-by []
                            :metrics {:functions 4 :references 0 :lines 90}}
                "app.db" {:id "app.db" :name "app.db" :importance 0.5 :files [{:path "src/app/db.clj"}]
                          :requires [] :required-by ["app.core"]
                          :metrics {:functions 1 :references 2 :lines 20}}
                "tools.build" {:id "tools.build" :name "tools.build" :importance 0.2 :files [{:path "tools/build.clj"}]
                               :requires [] :required-by [] :metrics {:functions 1 :references 0 :lines 5}}}
   :edges [{:from "app.core" :to "app.db" :kind :load :reference-count 1}]
   :cycles []})

(deftest header-pages-follow-the-header-mode
  (let [snapshot {:id :working-tree
                  :namespaces {"src/board.cpp" {:name "src/board.cpp" :importance 1.0
                                                :files [{:path "src/board.cpp" :file-role :source}]}
                               "src/board.hpp" {:name "src/board.hpp" :importance 0.5
                                                :files [{:path "src/board.hpp" :file-role :header
                                                         :companion "src/board.cpp"}]}}
                  :edges []}
        loaded (:state (run-events [[:host {:type :host/snapshot :snapshot snapshot}]]))
        saved-preferences (fn [effects]
                            (keep (fn [[_ message]]
                                    (when (= :view/save-preference (:type message)) (select-keys message [:key :value])))
                                  effects))]
    (is (= :beside (:header-mode loaded)))
    (is (= #{"src/board.cpp" "src/board.hpp"} (shown/visible-ids loaded)))
    (testing "hidden headers leave the cloud, and the choice is remembered"
      (let [{:keys [state effects]} (ui-state/handle loaded [:set-header-mode :hidden])]
        (is (= #{"src/board.cpp"} (shown/visible-ids state)))
        (is (some #{[:refit]} effects))
        (is (= [{:key :header-mode :value :hidden}] (saved-preferences effects)))
        (is (= #{"src/board.cpp" "src/board.hpp"}
               (shown/visible-ids (:state (ui-state/handle state [:set-header-mode :alone])))))))
    (testing "a remembered mode arrives with the host's first message"
      (is (= #{"src/board.cpp"}
             (shown/visible-ids (:state (run-events [[:host {:type :host/init :header-mode :hidden}]
                                                        [:host {:type :host/snapshot :snapshot snapshot}]]))))))
    (testing "choosing the mode in force changes nothing"
      (is (empty? (:effects (ui-state/handle loaded [:set-header-mode :beside])))))))

(deftest names-jump-to-their-definitions
  (let [snapshot {:id :working-tree
                  :namespaces {"main.cpp" {:name "main.cpp" :importance 1.0 :files [{:path "main.cpp"}] :definitions []}
                               "board.cpp" {:name "board.cpp" :importance 0.5 :files [{:path "board.cpp"}]
                                            :definitions [{:name "Board::read" :line 7} {:name "Board::read" :line 12}
                                                          {:name "Board::open" :line 20}]}}
                  :edges [{:from "main.cpp" :to "board.cpp" :kind :implicit :uses {"Board::read" 2 "Board::open" 1}}]}
        loaded (:state (run-events [[:host {:type :host/snapshot :snapshot snapshot}]]))
        jump (fn [written] (ui-state/handle loaded [:jump-to-name {:namespace-id "main.cpp" :name written :x 5 :y 6}]))]
    (testing "a name with one definition flies to its line"
      (is (some #{[:fly-to-line {:namespace-id "board.cpp" :path "board.cpp" :name "Board::open" :line 20}]}
                (:effects (jump "open")))))
    (testing "a name with several opens a menu of them at the pointer"
      (let [{:keys [state]} (jump "read")]
        (is (= {:kind :definitions :name "read" :x 5 :y 6} (select-keys (:menu state) [:kind :name :x :y])))
        (is (= [7 12] (mapv :line (get-in state [:menu :choices]))))))
    (testing "a name defined on no shown page says so"
      (is (= ["No page shown defines missing."] (:notices (:state (jump "missing"))))))))

(deftest hidden-pages-leave-weights-and-colors
  (let [loaded (:state (run-events [[:host {:type :host/snapshot :snapshot linked-snapshot}]]))
        {:keys [state effects]} (ui-state/handle loaded [:toggle-page "app.core"])]
    (is (= #{"app.db" "tools.build"} (shown/visible-ids state)))
    (is (= [:view/save-preference] (sent-types effects)))
    (is (not-any? #{[:refit]} effects) "a single page leaves the camera where it is")
    (testing "the shown pages are measured among themselves"
      (is (= 0 (get-in state [:visible-snapshot :namespaces "app.db" :metrics :references])))
      (is (= 1 (get-in state [:visible-snapshot :namespaces "app.db" :hidden-required-by])))
      (is (= 1.0 (double (get-in state [:visible-snapshot :namespaces "app.db" :importance])))))
    (testing "colors follow the shown pages"
      (is (= #{"app.db" "tools.build"} (set (keys (:page-colors state)))))
      (let [without-tools (:state (ui-state/handle loaded [:toggle-folder "tools"]))]
        (is (not= (get-in loaded [:layer-contexts :folder :colors ["src" "app"]])
                  (get-in without-tools [:layer-contexts :folder :colors ["src" "app"]]))
            "folder hues spread again over the folders still shown")))
    (testing "the page comes back"
      (is (= #{"app.core" "app.db" "tools.build"}
             (shown/visible-ids (:state (ui-state/handle state [:toggle-page "app.core"]))))))
    (testing "a folder and its pages turn off together"
      (is (= #{"tools.build"} (shown/visible-ids (:state (ui-state/handle loaded [:toggle-folder "src/app"]))))))))

(deftest colors-can-be-chosen
  (let [loaded (:state (run-events [[:host {:type :host/snapshot :snapshot linked-snapshot}]]))
        chooser {:target [:folder "src/app"] :label "src/app" :x 10 :y 20}
        teal {:day [0.64 0.12 185] :night [0.80 0.12 188]}
        opened (:state (ui-state/handle loaded [:open-color-chooser chooser]))
        {:keys [state effects]} (ui-state/handle opened [:choose-color [:folder "src/app"] teal])]
    (is (= chooser (:color-chooser opened)))
    (is (= teal (get-in state [:color-overrides :folder "src/app"])))
    (is (= [[:send {:type :view/save-preference :key :color-overrides :value {:folder {"src/app" teal}}}]] effects))
    (is (not= (get-in loaded [:page-colors "app.db"]) (get-in state [:page-colors "app.db"])))
    (testing "previews change colors without remembering them"
      (is (empty? (:effects (ui-state/handle opened [:preview-color [:folder "src/app"] teal])))))
    (testing "the default comes back"
      (let [reset (:state (ui-state/handle state [:reset-color [:folder "src/app"]]))]
        (is (= {} (:color-overrides reset)))
        (is (= (get-in loaded [:page-colors "app.db"]) (get-in reset [:page-colors "app.db"])))))
    (testing "escape and a click on the sky close the chooser first"
      (is (nil? (:color-chooser (:state (ui-state/handle opened [:escape])))))
      (is (nil? (:color-chooser (:state (ui-state/handle opened [:click-empty]))))))
    (testing "chosen colors arrive with init"
      (is (= teal (get-in (:state (ui-state/handle loaded [:host {:type :host/init :color-overrides {:folder {"src/app" teal}}}]))
                          [:color-overrides :folder "src/app"]))))))

(defn- sent-messages [effects]
  (keep (fn [[effect-kind message]] (when (= :send effect-kind) (dissoc message :protocol/version))) effects))

(defn- editing-file
  "The state editing `text` as the file of app.db, the caret at `position`."
  [text position]
  (let [loaded (:state (run-events [[:host {:type :host/snapshot :snapshot (snapshot-with-id :working-tree)}]
                                    [:host {:type :host/sources :snapshot-id :working-tree
                                            :entries [{:namespace-id "app.db" :source-key ["app.db" [nil]]
                                                       :files [{:path "src/app/db.clj" :text text}]}]}]]))]
    (:state (ui-state/handle loaded [:begin-editing {:namespace-id "app.db" :path "src/app/db.clj" :position position
                                                     :columns 1 :rows 4}]))))

(deftest clicks-on-the-page-being-edited
  (let [editing (editing-file "(ns app.db)\n(def x 1)" [1 3])
        lifted (:state (ui-state/handle editing [:click-namespace "app.db"]))]
    (testing "a click off the code of a page being edited lifts it, the caret staying"
      (is (= "app.db" (:focused-id lifted)))
      (is (= "src/app/db.clj" (get-in lifted [:editing :path]))))
    (testing "another such click leaves it lifted and the caret in place"
      (let [{:keys [state effects]} (ui-state/handle lifted [:click-namespace "app.db"])]
        (is (= "app.db" (:focused-id state)))
        (is (= [1 3] (get-in state [:buffers "src/app/db.clj" :caret])))
        (is (empty? effects))))
    (testing "a click on another page still stops editing"
      (is (nil? (:editing (:state (ui-state/handle lifted [:click-namespace "app.core"]))))))))

(deftest the-inspector-minimizes
  (let [{:keys [state effects]} (ui-state/handle ui-state/initial-state [:toggle-inspector])]
    (is (true? (:inspector-minimized? state)))
    (is (= [{:type :view/save-preference :key :inspector-minimized? :value true}] (sent-messages effects)))
    (is (false? (:inspector-minimized? (:state (ui-state/handle state [:toggle-inspector]))))))
  (testing "the choice comes back with the host's first message"
    (is (true? (:inspector-minimized? (:state (ui-state/handle ui-state/initial-state
                                                                 [:host {:type :host/init :inspector-minimized? true}])))))
    (is (false? (:inspector-minimized? (:state (ui-state/handle ui-state/initial-state [:host {:type :host/init}])))))))

(deftest environments-are-chosen-and-remembered
  (let [greenhouse {:id "Greenhouse" :name "Greenhouse" :backdrop :room :light :day :folders :discs :space {:layout :room}}
        loaded (:state (ui-state/handle ui-state/initial-state [:host {:type :host/init :sky-mode :night :spaces [greenhouse]}]))]
    (testing "a first look is the simple environment"
      (is (= :simple (:sky-mode ui-state/initial-state)))
      (is (= :simple (:sky-mode (:state (ui-state/handle ui-state/initial-state [:host {:type :host/init}]))))))
    (testing "the host's first message brings the chosen environment and the described spaces"
      (is (= [:night [greenhouse]] [(:sky-mode loaded) (:spaces loaded)]))
      (is (= :simple (:sky-mode (:state (ui-state/handle loaded [:host {:type :host/init :sky-mode "Cellar"}]))))))
    (testing "choosing one from the menu remembers it"
      (let [{:keys [state effects]} (ui-state/handle loaded [:choose-sky-mode "Greenhouse"])]
        (is (= "Greenhouse" (:sky-mode state)))
        (is (= :room (:backdrop (display-settings/shown-environment state))))
        (is (= [{:type :view/save-preference :key :sky-mode :value "Greenhouse"}] (sent-messages effects)))))
    (testing "an id no environment goes by chooses the default"
      (is (= :simple (:sky-mode (:state (ui-state/handle loaded [:choose-sky-mode :sunrise]))))))
    (testing "the sky button cycles on through the described spaces"
      (is (= [:clock :backrooms :night-library "Greenhouse" :simple]
             (map :sky-mode (rest (reductions (fn [state _] (:state (ui-state/handle state [:cycle-sky-mode])))
                                              loaded
                                              (range 5)))))))))

(deftest agents-come-from-the-host
  (is (= [{:type :view/connect-agent}] (sent-messages (:effects (ui-state/handle ui-state/initial-state [:connect-agent]))))
      "Connect an agent asks the host to connect one")
  (let [agents [{:name "Claude Code" :since 1000} {:name "opencode" :since 2000}]
        {:keys [state effects]} (ui-state/handle ui-state/initial-state
                                                 [:host {:type :host/agents :serving? true :url "http://127.0.0.1:41234/mcp"
                                                         :agents agents :problem nil :protocol/version 1}])]
    (is (= {:serving? true :url "http://127.0.0.1:41234/mcp" :agents agents :problem nil} (:agents state))
        "the host's word on the hub replaces the last")
    (is (empty? effects))
    (is (= {:serving? false :url nil :agents [] :problem "listen EADDRINUSE"}
           (:agents (:state (ui-state/handle state [:host {:type :host/agents :serving? false :url nil
                                                           :agents [] :problem "listen EADDRINUSE"}]))))
        "a hub that could not start says why"))
  (let [{:keys [state effects]} (ui-state/handle (:state (ui-state/handle ui-state/initial-state
                                                                          [:host {:type :host/agents :serving? true :agents []
                                                                                  :reporting :full}]))
                                                 [:agents-reporting :brief])]
    (is (= :brief (get-in state [:agents :reporting])) "the pane shows the level chosen at once")
    (is (= [{:type :view/agents-reporting :level :brief}] (sent-messages effects)) "and the host keeps it as a setting"))
  (let [told (:state (ui-state/handle ui-state/initial-state
                                      [:host {:type :host/agents :serving? true :agents [] :reporting :full
                                              :wavescope-bands :fine}]))
        {:keys [state effects]} (ui-state/handle told [:agents-wavescope-bands :all])]
    (is (= :fine (get-in told [:agents :wavescope-bands])) "the host says which of wavescope's bands agents get")
    (is (= :all (get-in state [:agents :wavescope-bands])) "the pane shows the choice at once")
    (is (= [{:type :view/agents-wavescope-bands :bands :all}] (sent-messages effects))
        "and the host keeps it as a setting")))

(deftest the-bars-along-the-edges-hide-when-asked
  (let [{:keys [state effects]} (ui-state/handle ui-state/initial-state [:toggle-auto-hide-bars])]
    (is (false? (:auto-hide-bars? ui-state/initial-state)))
    (is (true? (:auto-hide-bars? state)))
    (is (= [{:type :view/save-preference :key :auto-hide-bars? :value true}] (sent-messages effects))
        "the choice is remembered for every cloud")
    (is (false? (:auto-hide-bars? (:state (ui-state/handle state [:toggle-auto-hide-bars]))))))
  (is (true? (:auto-hide-bars? (:state (ui-state/handle ui-state/initial-state
                                                        [:host {:type :host/init :settings {} :auto-hide-bars? true}]))))
      "the host's remembered choice holds when a cloud opens"))

(defn- presence-message
  "A :host/presence message with Claude Code at `place` and its pins."
  [place pins]
  {:type :host/presence
   :agents [{:id "session-1" :name "Claude Code" :initials "CC" :hue 235 :present? true :place place
             :doing "reading" :reads [] :changes []}]
   :pins pins})

(deftest agents-show-where-they-work
  (let [shown (:state (run-events [[:host {:type :host/snapshot :snapshot (snapshot-with-id :working-tree)}]
                                   [:host (presence-message {:path "src/app/core.clj" :line 3}
                                                            [{:id "pin-1" :agent-id "session-1" :path "src/app/db.clj" :line 2
                                                              :note "look" :at 1000}])]]))]
    (is (= ["session-1"] (map :id (get-in shown [:presence :agents]))))
    (testing "the agents button opens the Coworkers pane in the dock, beside the panes open there"
      (let [opened (:state (ui-state/handle (assoc shown :views-open? true) [:toggle-coworkers]))
            assisted (:state (ui-state/handle opened [:toggle-assistant]))]
        (is (true? (get-in opened [:presence :pane-open?])))
        (is (true? (:views-open? opened)))
        (is (true? (get-in assisted [:presence :pane-open?])) "the assistant opens beside it")
        (is (true? (get-in assisted [:assistant :open?])))
        (is (true? (get-in (:state (ui-state/handle opened [:toggle-views-panel])) [:presence :pane-open?])))
        (is (false? (get-in (:state (ui-state/handle (assoc opened :views-open? false) [:escape])) [:presence :pane-open?]))
            "Escape closes it")))
    (testing "panes minimize to their headers and the dock keeps its layout"
      (let [{minimized :state minimize-effects :effects} (ui-state/handle shown [:toggle-pane-minimized :coworkers])
            reopened (:state (ui-state/handle (:state (ui-state/handle minimized [:toggle-coworkers])) [:toggle-coworkers]))
            widened (:state (ui-state/handle shown [:resize-dock 5000]))
            shared (:state (ui-state/handle shown [:resize-panes {:coworkers 240 :assistant 480}]))]
        (is (= #{:coworkers} (get-in minimized [:dock :minimized])))
        (is (= [{:type :view/save-preference :key :dock :value (:dock minimized)}] (sent-messages minimize-effects))
            "the layout is remembered")
        (is (= #{} (get-in reopened [:dock :minimized])) "opening a pane again shows it whole")
        (is (= 900 (get-in widened [:dock :width])) "the dock stays narrower than its widest")
        (is (= {:coworkers 240 :assistant 480} (get-in shared [:dock :weights])))
        (is (= {:width 360 :weights {:assistant 2} :minimized #{:views}}
               (:dock (:state (ui-state/handle ui-state/initial-state [:host {:type :host/init :dock {:width "wide" :weights {:assistant 2 :views -1} :minimized [:views "x"]}}]))))
            "a remembered layout is read back, its unreadable parts left at their defaults")))
    (testing "Follow flies to the agent and keeps up with it"
      (let [{followed :state follow-effects :effects} (ui-state/handle shown [:follow-agent "session-1"])
            {moved-effects :effects} (ui-state/handle followed [:host (presence-message {:path "src/app/db.clj" :line 7} [])])]
        (is (= "session-1" (get-in followed [:presence :following])))
        (is (some #{[:fly-to-line {:namespace-id "app.core" :path "src/app/core.clj" :line 3 :framing :following}]} follow-effects))
        (is (some #{[:fly-to-line {:namespace-id "app.db" :path "src/app/db.clj" :line 7 :framing :following}]} moved-effects))
        (is (nil? (get-in (:state (ui-state/handle followed [:stop-following])) [:presence :following])))
        (is (nil? (get-in (:state (ui-state/handle followed [:escape])) [:presence :following])) "Escape stops following")))
    (testing "F follows the agent connected last, and F again stops"
      (let [{followed :state follow-effects :effects} (ui-state/handle shown [:toggle-following])]
        (is (= "session-1" (get-in followed [:presence :following])))
        (is (some #{[:fly-to-line {:namespace-id "app.core" :path "src/app/core.clj" :line 3 :framing :following}]} follow-effects))
        (is (nil? (get-in (:state (ui-state/handle followed [:toggle-following])) [:presence :following])))))
    (testing "a pin takes the camera to its line, and dismissing it tells the host"
      (is (some #{[:fly-to-line {:namespace-id "app.db" :path "src/app/db.clj" :line 2}]}
                (:effects (ui-state/handle shown [:show-pin "pin-1"]))))
      (let [{:keys [state effects]} (ui-state/handle shown [:dismiss-pin "pin-1"])]
        (is (empty? (get-in state [:presence :pins])))
        (is (= [{:type :view/dismiss-pin :pin-id "pin-1"}] (sent-messages effects)))))
    (testing "a change to a file open in the cloud raises a notice, once while it shows"
      (let [editing (assoc-in shown [:buffers "src/app/db.clj"] {:path "src/app/db.clj" :lines ["(ns app.db)"]})
            changed (fn [& times]
                      (assoc-in (presence-message {:path "src/app/db.clj" :line 1} []) [:agents 0 :changes]
                                (vec (for [at times] {:path "src/app/db.clj" :start 1 :end 1 :added 1 :removed 1 :at at}))))
            noticed (:state (ui-state/handle-all editing [[:host (changed 2000)] [:host (changed 2000 3000)]]))]
        (is (= ["Claude Code changed src/app/db.clj, which is open here."] (:notices noticed)))))
    (testing "a place no page holds goes nowhere"
      (is (empty? (:effects (ui-state/handle shown [:show-place {:path "notes.txt" :line 1}])))))))

(deftest the-cloud-follows-an-agent-from-the-moment-it-connects
  (let [loaded (:state (run-events [[:host {:type :host/snapshot :snapshot (snapshot-with-id :working-tree)}]]))
        fresh {:id "session-7" :name "Claude Code" :initials "CC" :hue 235 :present? true :since 5000 :place nil
               :doing nil :reads [] :changes []}
        connected {:type :host/presence :agents [fresh] :pins []}]
    (testing "with no agent connected, following waits for the next, and says so after a while"
      (let [{waiting :state waiting-effects :effects} (ui-state/handle loaded [:follow-an-agent])
            number (get-in waiting [:presence :awaiting :number])]
        (is (= [:later {:milliseconds 20000 :event [:awaiting-overdue number]}] (first waiting-effects)))
        (is (true? (get-in (:state (ui-state/handle waiting [:awaiting-overdue number])) [:presence :awaiting :overdue?])))
        (is (= waiting (:state (ui-state/handle waiting [:awaiting-overdue (dec number)]))) "an earlier wait's check changes nothing")
        (let [{arrived :state arrival-effects :effects} (ui-state/handle waiting [:host connected])]
          (is (= ["session-7" nil] ((juxt :following :awaiting) (:presence arrived))) "the agent is followed as soon as it connects")
          (is (empty? (filter (comp #{:fly-to-line} first) arrival-effects)) "with nothing read yet, the camera stays")
          (is (some #{[:fly-to-line {:namespace-id "app.db" :path "src/app/db.clj" :line 2 :framing :following}]}
                    (:effects (ui-state/handle arrived [:host (assoc-in connected [:agents 0 :place] {:path "src/app/db.clj" :line 2})])))
              "and its first read takes the camera there"))
        (is (nil? (get-in (:state (ui-state/handle waiting [:escape])) [:presence :awaiting])) "Escape stops waiting")))
    (testing "an agent started in a terminal is followed once it connects"
      (let [{launched :state launch-effects :effects} (ui-state/handle loaded [:host {:type :host/agent-launched :agent "Claude Code"
                                                                                       :terminal "pwsh" :at 4000}])]
        (is (= "Claude Code" (get-in launched [:presence :awaiting :agent])))
        (is (= :later (ffirst launch-effects)))
        (is (= "session-7" (get-in (:state (ui-state/handle launched [:host connected])) [:presence :following])))))
    (testing "the palette's Follow an Agent follows the agent connected last"
      (let [present (:state (ui-state/handle loaded [:host connected]))]
        (is (= "session-7" (get-in (:state (ui-state/handle present [:host {:type :host/follow-an-agent}])) [:presence :following])))))))

(deftest simple-shows-a-chosen-color
  (let [{chosen :state effects :effects} (ui-state/handle (assoc ui-state/initial-state :sky-mode :night)
                                                          [:choose-simple-color "#ABC"])]
    (is (= [:simple "#aabbcc"] [(:sky-mode chosen) (:simple-color chosen)]))
    (is (= [[:simple-color "#aabbcc"] [:sky-mode :simple]] (map (comp (juxt :key :value) second) effects)))
    (is (= :day (:light (display-settings/shown-environment chosen))) "a light color gives pages their day look")
    (is (nil? (:simple-color (:state (ui-state/handle chosen [:choose-simple-color nil])))))
    (is (empty? (:effects (ui-state/handle ui-state/initial-state [:preview-simple-color "#223344"])))
        "a color previewed while picking is not kept yet")
    (is (= "#223344" (:simple-color (:state (run-events [[:host {:type :host/init :simple-color "#223344"}]])))))))

(deftest the-arrange-pane-resets-to-default
  (let [loaded (:state (run-events [[:host {:type :host/snapshot :snapshot (snapshot-with-id :working-tree)}]]))
        arranged (:state (ui-state/handle-all loaded [[:set-arrangement :lines]
                                                      [:set-spread 2.0]
                                                      [:toggle-color-layer :folder]
                                                      [:move-page "app.db" [1 2 3]]]))
        {reset :state effects :effects} (ui-state/handle arranged [:reset-arrangement])
        remembered (keep (fn [[effect-kind message]] (when (= :send effect-kind) [(:key message) (:value message)])) effects)]
    (is (not (arranging/arranged-by-default? arranged)))
    (is (arranging/arranged-by-default? reset))
    (is (= [:folders 1.0 {}] [(:arrangement reset) (:spread reset) (:moved-pages reset)]))
    (is (= #{[:arrangement :folders] [:color-layers nil] [:spread 1.0]} (set remembered)))
    (is (= 1 (count (filter #{[:refit]} effects))) "the cloud refits once")))

(deftest held-names-preview-their-definitions
  (let [snapshot {:id :working-tree
                  :namespaces {"orchard.core" {:name "orchard.core" :importance 1.0 :language :clojure
                                               :files [{:path "src/orchard/core.clj"}]
                                               :aliases {"util" "orchard.util"} :refers {} :refer-all [] :definitions []}
                               "orchard.util" {:name "orchard.util" :importance 0.5 :language :clojure
                                               :files [{:path "src/orchard/util.clj"}]
                                               :aliases {} :refers {} :refer-all []
                                               :definitions [{:name "normalize" :line 7 :end-line 9}]}}
                  :edges []}
        loaded (:state (run-events [[:host {:type :host/snapshot :snapshot snapshot}]]))
        hold (fn [state written] (ui-state/handle state [:preview-name {:namespace-id "orchard.core" :name written :x 40 :y 50}]))
        {:keys [state effects]} (hold loaded "util/normalize")]
    (testing "a name the cloud defines opens a preview of the definition a Ctrl-click would reach"
      (is (= {:name "util/normalize" :namespace-id "orchard.core" :x 40 :y 50 :zoom 1 :hold :pointer :others 0
              :choice {:namespace-id "orchard.util" :path "src/orchard/util.clj" :name "normalize" :line 7 :end-line 9}}
             (dissoc (get-in state [:preview :stack 0]) :id)))
      (is (= [:view/request-sources] (sent-types effects)) "asking for the text of the page that defines it"))
    (testing "a name defined on no page shown closes it"
      (is (empty? (get-in (:state (hold state "str/join")) [:preview :stack]))))
    (testing "letting go of the key closes it"
      (is (empty? (get-in (:state (ui-state/handle state [:end-preview])) [:preview :stack]))))
    (testing "a Ctrl-click closes it as the camera flies"
      (is (empty? (get-in (:state (ui-state/handle state [:jump-to-name {:namespace-id "orchard.core" :name "util/normalize"
                                                                         :x 40 :y 50}]))
                          [:preview :stack]))))
    (testing "turned off, no preview opens, and the switch is remembered"
      (let [{off :state toggle-effects :effects} (ui-state/handle loaded [:toggle-definition-preview])]
        (is (false? (get-in off [:settings :definition-preview?])))
        (is (= [:view/save-preference] (sent-types toggle-effects)))
        (is (empty? (get-in (:state (hold off "util/normalize")) [:preview :stack])))
        (is (true? (get-in (:state (ui-state/handle off [:toggle-definition-preview])) [:settings :definition-preview?])))))))

(def ^:private trail-snapshot
  {:id :working-tree
   :namespaces {"orchard.core" {:name "orchard.core" :importance 1.0 :language :clojure
                                :files [{:path "src/orchard/core.clj"}]
                                :aliases {"util" "orchard.util"} :refers {} :refer-all []
                                :definitions [{:name "plant" :line 6 :end-line 8}]}
                "orchard.util" {:name "orchard.util" :importance 0.5 :language :clojure
                                :files [{:path "src/orchard/util.clj"}]
                                :aliases {} :refers {} :refer-all []
                                :definitions [{:name "normalize" :line 7 :end-line 9}]}
                "main.cpp" {:name "main.cpp" :importance 0.3 :files [{:path "main.cpp"}] :definitions []}
                "board.cpp" {:name "board.cpp" :importance 0.3 :files [{:path "board.cpp"}]
                             :definitions [{:name "Board::read" :line 7} {:name "Board::read" :line 12}]}}
   :edges []})

(def ^:private normalize-place
  {:namespace-id "orchard.util" :path "src/orchard/util.clj" :name "normalize" :line 7 :end-line 9})

(deftest jumps-walk-back-and-forward-in-the-cloud
  (let [loaded (:state (run-events [[:host {:type :host/snapshot :snapshot trail-snapshot}]]))
        view {:local [1.5 -2] :distance 30}
        left {:namespace-id "orchard.core" :path "src/orchard/core.clj" :line 7 :view view :name "plant"}
        jumped (:state (ui-state/handle loaded [:jump-to-name {:namespace-id "orchard.core" :name "util/normalize" :x 40 :y 50
                                                               :from {:path "src/orchard/core.clj" :line 7 :view view}}]))
        {back :state back-effects :effects} (ui-state/handle jumped [:go-back])]
    (testing "a jump keeps the place it left, named for the definition holding it, and where it went"
      (is (= [{:from left :to normalize-place}] (get-in jumped [:jump-trail :jumps]))))
    (testing "a step back flies to the place the jump left"
      (is (some #{[:return-to left]} back-effects))
      (is (= 0 (get-in back [:jump-trail :at]))))
    (testing "a step forward takes the jump again"
      (is (some #{[:return-to normalize-place]} (:effects (ui-state/handle back [:go-forward])))))
    (testing "with no jump behind or ahead, a step does nothing"
      (is (= {:state loaded :effects []} (ui-state/handle loaded [:go-back])))
      (is (= {:state jumped :effects []} (ui-state/handle jumped [:go-forward]))))
    (testing "a definition chosen from the menu a jump offered joins the trail"
      (let [offered (:state (ui-state/handle loaded [:jump-to-name {:namespace-id "main.cpp" :name "read" :x 40 :y 50
                                                                    :from {:path "main.cpp" :line 4}}]))
            chosen (:state (ui-state/handle offered [:jump-to-choice {:namespace-id "board.cpp" :path "board.cpp"
                                                                      :name "Board::read" :line 12}]))]
        (is (= :definitions (get-in offered [:menu :kind])))
        (is (= [[{:namespace-id "main.cpp" :path "main.cpp" :line 4 :name nil} 12]]
               (map (juxt :from (comp :line :to)) (get-in chosen [:jump-trail :jumps]))))))
    (testing "a step back to a page the filter hides shows it again"
      (let [hidden (:state (ui-state/handle jumped [:toggle-page "orchard.core"]))
            {revealed :state revealed-effects :effects} (ui-state/handle hidden [:go-back])]
        (is (not (contains? (shown/visible-ids hidden) "orchard.core")))
        (is (contains? (shown/visible-ids revealed) "orchard.core"))
        (is (some #{[:return-to left]} revealed-effects))))
    (testing "a step to a page gone from the cloud says so"
      (let [gone (assoc-in jumped [:jump-trail :jumps 0 :from] (assoc left :namespace-id "orchard.gone" :path "src/orchard/gone.clj"))
            {stepped :state stepped-effects :effects} (ui-state/handle gone [:go-back])]
        (is (= ["gone.clj is no longer in the cloud."] (:notices stepped)))
        (is (not-any? #(= :return-to (first %)) stepped-effects))
        (is (= 0 (get-in stepped [:jump-trail :at])))))))

(deftest views-pane-go-tos-join-the-trail
  (let [loaded (:state (run-events [[:host {:type :host/snapshot :snapshot trail-snapshot}]]))
        util-place {:namespace-id "orchard.util" :label "util.clj" :description "util.clj"}
        view {:target [1 2 3] :distance 40}
        {gone-effects :effects} (ui-state/handle loaded [:go-to-page "orchard.util"])
        joined (:state (ui-state/handle loaded [:departed {:from {:camera view} :to util-place}]))
        {back :state back-effects :effects} (ui-state/handle joined [:go-back])]
    (testing "a file the Views pane goes to notes the camera's view before it flies"
      (is (= [:note-departure util-place] (first gone-effects)))
      (is (some #{[:fly-to "orchard.util"]} gone-effects)))
    (testing "the view noted and the file join the trail"
      (is (= [{:from {:camera view :label "Earlier view" :description "the earlier view"} :to util-place}]
             (get-in joined [:jump-trail :jumps]))))
    (testing "a step back flies to the view the go-to left"
      (is (some #{[:fly-to-view view]} back-effects))
      (is (= 0 (get-in back [:jump-trail :at]))))
    (testing "a step forward flies to the file again, noting no new departure"
      (let [forward-effects (:effects (ui-state/handle back [:go-forward]))]
        (is (some #{[:fly-to "orchard.util"]} forward-effects))
        (is (not-any? #(= :note-departure (first %)) forward-effects))))
    (testing "a view left on a page is named for its file and returned to on that page"
      (let [on-page {:namespace-id "orchard.core" :view {:local [0 0] :distance 30}}
            from-page (:state (ui-state/handle loaded [:departed {:from on-page :to util-place}]))
            left (assoc on-page :label "core.clj" :description "core.clj")]
        (is (= left (get-in from-page [:jump-trail :jumps 0 :from])))
        (is (some #{[:return-to left]} (:effects (ui-state/handle from-page [:go-back]))))))
    (testing "a folder gone to joins the trail and frames again going forward"
      (let [folder-place (second (first (:effects (ui-state/handle loaded [:go-to-folder "src/orchard"]))))
            folder-joined (:state (ui-state/handle loaded [:departed {:from {:camera view} :to folder-place}]))
            stepped-back (:state (ui-state/handle folder-joined [:go-back]))]
        (is (= {:folder "src/orchard" :label "src/orchard" :description "the folder src/orchard"} folder-place))
        (is (some #{[:frame-directory "src/orchard"]} (:effects (ui-state/handle stepped-back [:go-forward]))))))))

(deftest featured-commands-run-in-a-folder
  (let [featured {:title "Start a REPL" :command "calva.jackIn" :args {:root ["${folder}"]}}
        {:keys [effects]} (ui-state/handle ui-state/initial-state [:run-folder-command featured "src/app"])]
    (is (= [{:type :view/run-command :title "Start a REPL in src/app" :command "calva.jackIn"
             :args {:root ["${folder}"]} :folder "src/app"}]
           (filter #(= :view/run-command (:type %)) (map second effects)))
        "the host fills in the folder's variables, and the title names the folder")))

(deftest previews-scroll-and-zoom
  (let [loaded (:state (run-events [[:host {:type :host/snapshot :snapshot trail-snapshot}]]))
        named {:namespace-id "orchard.core" :name "util/normalize" :x 40 :y 50}
        held (:state (ui-state/handle loaded [:preview-name named]))
        scrolled (:state (ui-state/handle held [:scroll-preview {:lines 4 :line-count 40 :most-rows 10}]))
        in-cell (:state (ui-state/handle loaded [:preview-name (assoc named :zoom 1.5)]))]
    (testing "the wheel over a preview grows it, then moves it through the file"
      (is (= {:top 6 :rows 7} (select-keys (get-in scrolled [:preview :stack 0]) [:top :rows]))))
    (testing "a preview takes the zoom of the grid cell its name is in, and the editor's size elsewhere"
      (is (== 1.5 (get-in in-cell [:preview :stack 0 :zoom])))
      (is (== 1 (get-in held [:preview :stack 0 :zoom]))))))

(def ^:private seed-file "(ns app.db)\n(def seed 2)\n(Seed seed)")
(def ^:private seed-file-lines ["(ns app.db)" "(def seed 2)" "(Seed seed)"])

(defn- edited-buffer [state]
  (get-in state [:buffers "src/app/db.clj"]))

(defn- selection-of
  "Where the selection of the file being edited begins and ends."
  [state]
  (let [{:keys [anchor caret]} (edited-buffer state)]
    [anchor caret]))

(defn- with-buffer
  "`state` with `change` and its arguments made to the buffer being
  edited."
  [state change & arguments]
  (apply update-in state [:buffers "src/app/db.clj"] change arguments))

(deftest finding-in-the-file-being-edited
  (let [editing (editing-file seed-file [1 7])
        {opened :state opening-effects :effects} (ui-state/handle editing [:open-find {:replace? false}])]
    (testing "the find opens seeded with the word at the caret, and selects that word"
      (is (true? (get-in opened [:find :open?])))
      (is (= "seed" (get-in opened [:find :query])))
      (is (= [[1 5] [1 9]] (selection-of opened)))
      (is (some #{[:focus-find :query]} opening-effects))
      (is (some #{[:reveal-line {:namespace-id "app.db" :path "src/app/db.clj" :line 2 :column 9}]} opening-effects)
          "the match is brought into view")
      (is (empty? (sent-messages opening-effects)) "selecting a match changes nothing in the file"))
    (testing "steps reach the next and previous matches, going round at either end"
      (is (= [[2 1] [2 5]] (selection-of (:state (ui-state/handle opened [:find-step :next])))))
      (is (= [[2 6] [2 10]] (selection-of (:state (ui-state/handle-all opened [[:find-step :next] [:find-step :next]])))))
      (is (= [[1 5] [1 9]] (selection-of (:state (ui-state/handle-all opened (repeat 3 [:find-step :next]))))))
      (is (= [[2 6] [2 10]] (selection-of (:state (ui-state/handle opened [:find-step :previous]))))))
    (testing "as the query grows letter by letter, the selection stays where it began"
      (is (= [[1 5] [1 7]] (selection-of (:state (ui-state/handle-all opened [[:set-find-query "s"] [:set-find-query "se"]])))))
      (is (= [[2 6] [2 10]] (selection-of (:state (ui-state/handle (with-buffer opened editing-state/place [2 3] false)
                                                                   [:set-find-query "seed"]))))
          "from the caret, the first match after it"))
    (testing "the switches change what matches"
      (let [cased (:state (ui-state/handle opened [:toggle-find-option :case?]))]
        (is (true? (get-in cased [:find :case?])))
        (is (= [[2 1] [2 5]] (selection-of (:state (ui-state/handle-all opened [[:toggle-find-option :case?] [:set-find-query "Seed"]])))))
        (is (= (:find opened) (:find (:state (ui-state/handle opened [:toggle-find-option :open?]))))
            "only the three switches flip")))
    (testing "a selection on one line seeds the find, and a word starting with a capital seeds as written"
      (is (= "(def" (get-in (:state (ui-state/handle (with-buffer editing editing-state/select-range [1 0] [1 4]) [:open-find {}]))
                            [:find :query])))
      (let [{:keys [state]} (ui-state/handle (with-buffer editing editing-state/place [2 3] false) [:open-find {}])]
        (is (= "Seed" (get-in state [:find :query])))
        (is (= [[2 1] [2 5]] (selection-of state)))))
    (testing "a selection over several lines leaves the query as it was"
      (is (= "seed" (get-in (:state (ui-state/handle (with-buffer (:state (ui-state/handle opened [:close-find]))
                                                                  editing-state/select-range [1 0] [2 3])
                                                     [:open-find {}]))
                            [:find :query]))))
    (testing "a find already open keeps its query while one of its matches is selected"
      (let [pattern (:state (ui-state/handle-all opened [[:toggle-find-option :regex?] [:set-find-query "s\\w+d"]]))]
        (is (= [[1 5] [1 9]] (selection-of pattern)))
        (is (= "s\\w+d" (get-in (:state (ui-state/handle pattern [:open-find {:replace? false}])) [:find :query])))))
    (testing "with regular expressions on, a seed matches only itself"
      (let [closed (-> (:state (ui-state/handle-all opened [[:toggle-find-option :regex?] [:close-find]]))
                       (with-buffer editing-state/select-range [1 0] [1 4]))]
        (is (= "\\(def" (get-in (:state (ui-state/handle closed [:open-find {}])) [:find :query])))))
    (testing "replace opens with its row, the keyboard going to the replace field once there is a query"
      (let [{:keys [state effects]} (ui-state/handle editing [:open-find {:replace? true}])]
        (is (true? (get-in state [:find :replace?])))
        (is (some #{[:focus-find :replacement]} effects)))
      (is (true? (get-in (:state (ui-state/handle-all editing [[:open-find {:replace? true}] [:open-find {:replace? false}]]))
                         [:find :replace?]))
          "Ctrl+F keeps the row of a find already open")
      (is (false? (get-in (:state (ui-state/handle-all editing [[:open-find {:replace? true}] [:close-find] [:open-find {:replace? false}]]))
                          [:find :replace?]))
          "and opens without it")
      (let [{:keys [state effects]} (ui-state/handle opened [:toggle-find-replace])]
        (is (true? (get-in state [:find :replace?])))
        (is (= [[:focus-find :replacement]] effects))))
    (testing "replace changes the current match and selects the next, sending one change to the host"
      (let [{:keys [state effects]} (ui-state/handle (assoc-in opened [:find :replacement] "bud") [:replace-match])]
        (is (= ["(ns app.db)" "(def bud 2)" "(Seed seed)"] (:lines (edited-buffer state))))
        (is (= [[2 1] [2 5]] (selection-of state)))
        (is (= [:view/edit] (map :type (sent-messages effects))))))
    (testing "replace with no match selected selects the next match first"
      (let [{:keys [state effects]} (ui-state/handle (-> opened
                                                         (assoc-in [:find :replacement] "bud")
                                                         (with-buffer editing-state/place [0 0] false))
                                                     [:replace-match])]
        (is (= seed-file-lines (:lines (edited-buffer state))))
        (is (= [[1 5] [1 9]] (selection-of state)))
        (is (empty? (sent-messages effects)))))
    (testing "replace all changes every match as one change, which one undo takes back"
      (let [{:keys [state effects]} (ui-state/handle (assoc-in opened [:find :replacement] "bud") [:replace-all])]
        (is (= ["(ns app.db)" "(def bud 2)" "(bud bud)"] (:lines (edited-buffer state))))
        (is (= [:view/edit] (map :type (sent-messages effects))))
        (is (empty? (:notices state)) "the count in the bar says it, so no notice stays on the screen")
        (is (= seed-file-lines (:lines (edited-buffer (:state (ui-state/handle state [:edit :undo]))))))))
    (testing "Escape closes the find and gives the keyboard back to the page, before it stops editing"
      (let [{:keys [state effects]} (ui-state/handle opened [:end-editing])]
        (is (false? (get-in state [:find :open?])))
        (is (= "src/app/db.clj" (get-in state [:editing :path])))
        (is (= [[:focus-editor]] effects)))
      (let [noticed (update opened :notices conj "Saved.")
            {:keys [state]} (ui-state/handle noticed [:escape])]
        (is (false? (get-in state [:find :open?])))
        (is (= ["Saved."] (:notices state)) "notices go with the next Escape")
        (is (some? (:editing state)))))
    (testing "the find closes when editing stops"
      (is (false? (get-in (:state (ui-state/handle opened [:click-empty])) [:find :open?])))
      (is (false? (get-in (:state (ui-state/handle opened [:click-namespace "app.core"])) [:find :open?])))))
  (testing "with no file edited, the find stays closed and says how to begin"
    (let [{:keys [state]} (ui-state/handle (:state (run-events [[:host {:type :host/snapshot :snapshot (snapshot-with-id :working-tree)}]]))
                                           [:open-find {:replace? false}])]
      (is (false? (get-in state [:find :open?])))
      (is (= "Click into a page's code to find in its file." (peek (:notices state)))))))

(deftest the-inspector-hides-entirely-when-asked
  (let [{:keys [state effects]} (ui-state/handle ui-state/initial-state [:toggle-inspector-hidden])]
    (is (false? (:inspector-hidden? ui-state/initial-state)))
    (is (true? (:inspector-hidden? state)))
    (is (= [{:type :view/save-preference :key :inspector-hidden? :value true}] (sent-messages effects))
        "the choice is remembered for every cloud")
    (is (empty? (:notices state)) "hiding it leaves nothing on the screen")
    (is (false? (:inspector-hidden? (:state (ui-state/handle state [:toggle-inspector-hidden]))))))
  (is (true? (:inspector-hidden? (:state (ui-state/handle ui-state/initial-state
                                                          [:host {:type :host/init :settings {} :inspector-hidden? true}]))))
      "the host's remembered choice holds when a cloud opens"))

(deftest no-two-features-handle-one-event-or-message
  (doseq [handler-maps [ui-state/feature-handlers ui-state/feature-message-handlers]
          :let [handled (mapcat keys handler-maps)]]
    (is (= (count handled) (count (set handled))))))
