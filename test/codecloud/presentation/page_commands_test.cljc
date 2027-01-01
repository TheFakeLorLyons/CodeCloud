(ns codecloud.presentation.page-commands-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.presentation.event-runs :as event-runs]
            [codecloud.presentation.page-commands :as page-commands]
            [codecloud.presentation.ui-state :as ui-state]))

(def ^:private clay
  {:title "Clay: show this file"
   :command "calva.runCustomREPLCommand"
   :args {"snippet" "(scicloj.clay.v2.api/make! {:source-path \"$file\"})"}
   :window "1971"})

(def ^:private snapshot
  {:id :working-tree
   :namespaces {"notes.intro" {:id "src/notes/intro.clj" :name "notes.intro" :importance 1.0
                               :files [{:path "src/notes/intro.clj" :line-count 40}]}}
   :edges []})

(defn- sent [effects message-type]
  (keep (fn [[effect-kind message]] (when (and (= :send effect-kind) (= message-type (:type message))) message)) effects))

(deftest command-lines-take-the-file-and-line
  (is (= "clojure -M -m notes \"/work/src/notes/intro.clj\" src/notes/intro.clj 12"
         (page-commands/command-line "clojure -M -m notes \"${file}\" ${relativeFile} ${line}"
                                     {:file "/work/src/notes/intro.clj" :relative-file "src/notes/intro.clj" :line 12}))))

(deftest a-page-runs-its-commands
  (let [loaded (:state (event-runs/handle-all ui-state/initial-state
                                              [[:host {:type :host/init :settings {:page-commands [clay]}}]
                                               [:host {:type :host/snapshot :snapshot snapshot}]]))]
    (testing "a command runs at the start of the page's file and shows its window"
      (let [{:keys [state effects]} (ui-state/handle loaded [:run-page-command clay "notes.intro"])]
        (is (= [{:title "Clay: show this file" :command "calva.runCustomREPLCommand"
                 :args {"snippet" "(scicloj.clay.v2.api/make! {:source-path \"$file\"})"}
                 :path "src/notes/intro.clj" :line 1 :column 1}]
               (map #(dissoc % :type :protocol/version) (sent effects :view/run-page-command))))
        (is (= ["http://localhost:1971"] (map :source (:windows state))))
        (testing "and run again, loads the window it showed afresh"
          (let [{again :state again-effects :effects} (ui-state/handle state [:run-page-command clay "notes.intro"])]
            (is (= 1 (count (:windows again))))
            (is (= 1 (count (sent again-effects :view/window-open))))))))
    (testing "while the page is being edited, a command runs at the caret"
      (let [editing (-> loaded
                        (assoc :editing {:namespace-id "notes.intro" :path "src/notes/intro.clj"})
                        (assoc-in [:buffers "src/notes/intro.clj" :caret] [6 4]))]
        (is (= [{:path "src/notes/intro.clj" :line 7 :column 5}]
               (map #(select-keys % [:path :line :column])
                    (sent (:effects (ui-state/handle editing [:pick-page-command "notes.intro"])) :view/pick-page-command))))))
    (testing "the host asks for a command for the page in hand"
      (let [asked (fn [state] (ui-state/handle state [:host {:type :host/pick-page-command}]))
            place-of (fn [{:keys [effects]}] (map :path (sent effects :view/pick-page-command)))]
        (is (= ["src/notes/intro.clj"] (place-of (asked (assoc loaded :focused-id "notes.intro"))))
            "the page brought closer")
        (is (= ["src/notes/intro.clj"] (place-of (asked (assoc loaded :hovered-id "notes.intro"))))
            "or the page under the pointer")
        (let [{:keys [state effects]} (asked loaded)]
          (is (empty? (sent effects :view/pick-page-command)))
          (is (= ["Click a page first, then run a command for it."] (:notices state))
              "and says what to do without one"))))
    (testing "the keys pressed in the cloud ask the same, with no host between"
      (let [pressed (fn [state] (ui-state/handle state [:pick-command-for-page-in-hand]))]
        (is (= ["src/notes/intro.clj"]
               (map :path (sent (:effects (pressed (assoc loaded :focused-id "notes.intro"))) :view/pick-page-command))))
        (is (= ["Click a page first, then run a command for it."] (:notices (:state (pressed loaded)))))))
    (testing "a page that is gone runs nothing"
      (is (empty? (:effects (ui-state/handle loaded [:run-page-command clay "notes.gone"]))))
      (is (empty? (:effects (ui-state/handle loaded [:pick-page-command "notes.gone"])))))))

(deftest the-cloud-files-commands-come-before-the-viewers
  (let [serve {:title "Serve this folder" :shell "python3 -m http.server 8000" :window "8000"}
        loaded (:state (event-runs/handle-all ui-state/initial-state
                                              [[:host {:type :host/init :settings {:page-commands [clay]}}]
                                               [:host {:type :host/views :commands [serve]}]
                                               [:host {:type :host/snapshot :snapshot snapshot}]]))
        {:keys [state effects]} (ui-state/handle loaded [:run-page-command serve "notes.intro"])]
    (is (= [serve clay] (page-commands/listed loaded)))
    (is (= [clay] (page-commands/listed (:state (ui-state/handle loaded [:host {:type :host/views :commands []}]))))
        "and go when the cloud file no longer names them")
    (is (= [{:title "Serve this folder" :shell "python3 -m http.server 8000" :path "src/notes/intro.clj" :line 1 :column 1}]
           (map #(dissoc % :type :protocol/version) (sent effects :view/run-page-command))))
    (is (= ["http://localhost:8000"] (map :source (:windows state))))
    (let [hidden (:state (ui-state/handle state [:toggle-window-shown "window-1"]))
          {shown :state again :effects} (ui-state/handle hidden [:run-page-command serve "notes.intro"])]
      (is (= [true nil] (map (comp :hidden? first :windows) [hidden shown])) "its window shows again when it was hidden")
      (is (= ["window-1"] (map :id (sent again :view/window-open))) "and loads the page again")
      (is (some #{[:fly-to-window "window-1"]} again)))))

(def ^:private featured
  [{:title "Calva: Load/Evaluate Current File and its Requires/Dependencies" :command "calva.loadFile" :places #{:clojure}}
   {:title "Quarto: Preview" :command "quarto.preview" :places #{:quarto}}
   {:title "Calva: Start a Project REPL and Connect (aka Jack-In)" :command "calva.jackIn" :places #{:sky}}])

(deftest featured-commands-run-where-they-belong
  (let [loaded (:state (event-runs/handle-all ui-state/initial-state
                                              [[:host {:type :host/init :settings {:featured-commands featured}}]
                                               [:host {:type :host/snapshot :snapshot snapshot}]]))
        load-command (first (page-commands/featured-for loaded :clojure))
        jack-in-command (first (page-commands/featured-for loaded :sky))]
    (testing "each place offers only its own"
      (is (= ["calva.loadFile"] (map :command (page-commands/featured-for loaded :clojure))))
      (is (= ["calva.jackIn"] (map :command (page-commands/featured-for loaded :sky))))
      (is (empty? (page-commands/featured-for loaded :python))))
    (testing "a page's command runs with its file at the start"
      (let [{:keys [state effects]} (ui-state/handle loaded [:run-page-command load-command "notes.intro"])]
        (is (= [{:title (:title load-command) :command "calva.loadFile" :path "src/notes/intro.clj" :line 1 :column 1}]
               (map #(dissoc % :type :protocol/version) (sent effects :view/run-page-command))))
        (is (nil? (:menu state)))))
    (testing "the sky's command runs for no file"
      (let [{:keys [effects]} (ui-state/handle loaded [:run-command jack-in-command nil])]
        (is (= [{:title (:title jack-in-command) :command "calva.jackIn"}]
               (map #(dissoc % :type :protocol/version) (sent effects :view/run-command))))))))
