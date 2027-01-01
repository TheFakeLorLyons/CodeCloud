(ns codecloud.presentation.slide-typing-test
  (:require [clojure.string :as string]
            [clojure.test :refer [deftest is testing]]
            [codecloud.agents.roster :as roster]
            [codecloud.presentation.choices :as choices]
            [codecloud.presentation.event-runs :as event-runs]
            [codecloud.presentation.file-texts :as file-texts]
            [codecloud.presentation.kept-parts :as kept-parts]
            [codecloud.presentation.shown :as shown]
            [codecloud.presentation.slide :as slide]
            [codecloud.presentation.slide-code :as slide-code]
            [codecloud.presentation.ui-state :as ui-state]))

(def ^:private path "src/app/save.clj")

(def ^:private save-lines
  (into ["(ns app.save)" "" "(defn write! [file]" "  (spit file 1))" ""]
        (concat (map #(str "(def limit-" % " " % ")") (range 6 41))
                ["" "(defn save! [file]" "  (write! file))"])))

(def ^:private snapshot
  {:id :working-tree
   :namespaces {"app.save" {:id "app.save" :name "app.save" :kind :namespace :namespace "app.save" :language :clojure
                            :files [{:path path :language :clojure :content-key "k" :line-count 43}]
                            :definitions [{:name "write!" :path path :line 3 :end-line 4 :kind :function}
                                          {:name "save!" :path path :line 42 :end-line 43 :kind :function}]}}})

(defn- run [state & events]
  (event-runs/handle-all state events))

(defn- after [state & events]
  (:state (apply run state events)))

(defn- sent
  "The messages the events send."
  [state & events]
  (into [] (comp (filter #(= :send (first %))) (map #(dissoc (second %) :protocol/version))) (:effects (apply run state events))))

(def ^:private cards
  [{:title "Reading" :code [{:file path :show '[write! save!]}]}
   {:title "Throwing" :code [{:file path :show '[write!]}]
    :change [{:file path :old "  (write! file))" :new "  (or (write! file)\n      (throw 1)))"}]}
   {:title "Outside" :change [{:file "notes/a.qmd" :old "Teh" :new "The"}]
    :options [:accept {:label "Loudly" :change [{:file "notes/a.qmd" :old "Teh" :new "THE"}]}]}])

(def ^:private overview
  (after ui-state/initial-state
         [:host {:type :host/snapshot :snapshot snapshot}]
         [:host {:type :host/sources :snapshot-id :working-tree
                 :entries [{:namespace-id "app.save" :source-key (file-texts/source-key snapshot "app.save")
                            :files [{:path path :text (string/join "\n" save-lines)}]}]}]
         [:host {:type :host/tour :path "a.tour.edn" :tour {:title "T" :cards cards}
                 :documents [{:path "notes/a.qmd" :text "Teh end." :content-key "q" :epoch 1 :dirty? false}]}]))

(def ^:private reading (after overview [:go-to-slide 1]))
(def ^:private throwing (after overview [:go-to-slide 2]))

(defn- click
  "At zero-based [line column] of the file, or of what the change proposes."
  [position & {:as options}]
  [:begin-on-slide (merge {:piece [0 0] :path path :position position :rows 20} options)])

(defn- numbers-shown [state]
  (map (some-fn :number :mark) (:rows (first (slide/pages state 1 (slide-code/pieces state (choices/card state)) 80 0.5)))))

(defn- lines-now [state]
  (get-in state [:buffers path :lines]))

(defn- caret [state]
  (:caret (shown/edited-buffer state)))

(def ^:private line-of-save 41)

(deftest a-slide-is-typed-in-like-a-page
  (is (= [3 4 nil 42 43] (numbers-shown reading)))
  (is (empty? (sent reading (click [3 2]))) "a click changes nothing")
  (is (= [{:type :view/edit :path path :range [3 2 3 2] :text ";" :replaced "" :revision 1 :epoch 0}]
         (sent reading (click [3 2]) [:edit :type ";"])))
  (is (= [["(defn " "save!"]]
         (let [{:keys [lines anchor] [_ to] :caret} (shown/edited-buffer (after reading (click [line-of-save 7] :select :word)))
               line (get lines line-of-save)]
           [[(subs line 0 (second anchor)) (subs line (second anchor) to)]])))
  (testing "until its slide is left"
    (let [left (after reading (click [3 2]) [:edit :type ";"] [:step-slide 1])]
      (is (nil? (:editing left)))
      (is (= "  ;(spit file 1))" (get (lines-now left) 3)) "with what was typed"))
    (is (nil? (lines-now (after reading (click [3 2]) [:step-slide -1])))))
  (testing "also when the cloud shows an earlier commit"
    (let [historical (after reading [:select-snapshot "c1"] [:host {:type :host/snapshot :snapshot (assoc snapshot :id "c1")}])]
      (is (= [3 2] (caret (after historical (click [3 2]) [:hide-page "app.save"])))))))

(deftest a-part-grows-as-it-is-typed-in
  (is (= [3 4 5 nil 43 44] (numbers-shown (after reading (click [3 16]) [:edit :break-line]))) "at its end")
  (is (= [3 4 5 nil 43 44] (numbers-shown (after reading (click [2 0]) [:edit :break-line]))) "or its start")
  (is (= [3 4 nil 42 43] (numbers-shown (after reading (click [2 0]) [:edit :break-line] [:edit :undo]))))
  (testing "and opens where the caret goes past a seam"
    (let [below (after reading (click [3 0]) [:edit :move :down false])]
      (is (= [4 0] (caret below)))
      (is (= (concat (range 3 11) [nil 42 43]) (numbers-shown below)))
      (is (= (numbers-shown below) (numbers-shown (after below [:edit :move :up false]))) "to stay so")))
  (testing "but not by selecting all"
    (let [selected (after reading (click [3 0]) [:edit :select-all])]
      (is (= [3 4 nil 42 43] (numbers-shown selected)))
      (is (= [[2 0] [3 16]] ((juxt :anchor :caret) (shown/edited-buffer selected)))))))

(deftest dragging-selects-within-a-part
  (let [within (fn [position] (kept-parts/within-part (after reading (click [3 2])) position))]
    (is (= [2 4] (within [2 4])) "anywhere in the one it began in")
    (is (= [2 0] (within [0 3])) "but not above it")
    (is (= [3 16] (within [line-of-save 5])) "or past a seam")))

(deftest a-seam-opens-on-a-click
  (let [opened (after reading [:open-seam [0 0] 42])]
    (is (= (concat (range 3 15) [nil] (range 32 44)) (numbers-shown opened)))
    (is (= (range 3 44) (numbers-shown (after opened [:open-seam [0 0] 32]))) "whole, once little is left")))

(deftest parts-stay-while-the-file-changes-elsewhere
  (let [document (fn [lines] [:host {:type :host/document :path path :text (string/join "\n" lines) :content-key "k2" :epoch 1 :dirty? true}])]
    (is (= [4 5 nil 43 44] (numbers-shown (after reading (click [3 0]) (document (into [";; New"] save-lines))))))))

(def ^:private proposed-line
  "The first of the change's new lines, in the text as it would be."
  42)

(def ^:private at-proposed
  (after throwing (click [proposed-line 6] :proposed? true)))

(deftest a-caret-in-what-is-proposed-changes-nothing
  (is (= [proposed-line 6] (caret at-proposed)))
  (is (= :open (choices/standing at-proposed (choices/card at-proposed))))
  (is (empty? (sent throwing (click [proposed-line 6] :proposed? true) [:edit :move :right true] [:edit :undo] [:save-file])))
  (is (nil? (lines-now at-proposed)))
  (is (nil? (get-in (after at-proposed [:end-editing]) [:tour :proposed]))))

(def ^:private typed-in-proposed
  (after at-proposed [:edit :type "x"]))

(deftest typing-in-what-is-proposed-makes-it-first
  (let [[picked edit :as messages] (sent at-proposed [:edit :type "x"])]
    (is (= [:view/pick :view/edit] (map :type messages)))
    (is (= {:titles ["Throwing"] :picked :modify} (select-keys picked [:titles :picked])))
    (is (= {:path path :revision 1 :epoch 0 :text (string/join "\n" (concat (butlast save-lines) ["  (or (write! file)" "      (throw 1)))"]))}
           (:typing picked)))
    (is (= {:range [proposed-line 6 proposed-line 6] :text "x" :revision 2 :epoch 0} (select-keys edit [:range :text :revision :epoch]))))
  (is (= ["  (or x(write! file)" "      (throw 1)))"] (subvec (lines-now typed-in-proposed) proposed-line)))
  (is (= [[proposed-line 7] {"Throwing" {:picked :modify}}] [(caret typed-in-proposed) (get-in typed-in-proposed [:tour :answers])]))
  (is (= "Changed" (choices/standing-words typed-in-proposed (choices/card typed-in-proposed))))
  (testing "and undoing all of it leaves the card open"
    (let [undone (after typed-in-proposed [:edit :undo] [:edit :undo])]
      (is (= save-lines (lines-now undone)))
      (is (= {} (get-in undone [:tour :answers]) (get-in undone [:tour :made])))
      (is (= line-of-save (dec (first (caret undone)))) "with the caret where the change was")))
  (testing "once the host has made it too, what was typed since stays"
    (let [taken (fn [revision] [:host {:type :host/edited :path path :revision revision :content-key "a" :dirty? true}])
          made-by-host [:host {:type :host/answers :path "a.tour.edn" :answers {"Throwing" {:picked :modify}}
                               :made (get-in (after typed-in-proposed [:edit :undo]) [:tour :made])}]
          answered (after typed-in-proposed (taken 1) made-by-host [:edit :type "y"])
          undone (after typed-in-proposed [:edit :undo] [:edit :undo] (taken 1) made-by-host)]
      (is (= "  (or xy(write! file)" (get (lines-now answered) proposed-line)))
      (is (= {} (get-in (after answered [:edit :undo] [:edit :undo]) [:tour :answers])))
      (is (= {} (get-in undone [:tour :answers])) "even when all of it was undone before the host answered")
      (is (= {} (get-in (after undone (taken 4) [:host {:type :host/answers :path "a.tour.edn" :answers {} :made {}}])
                        [:tour :answers]))))))

(deftest a-change-the-host-could-not-make-goes-away-again
  (let [refused (after typed-in-proposed
                       [:host {:type :host/document :path path :text (string/join "\n" save-lines) :content-key "k" :epoch 1 :dirty? false}]
                       [:host {:type :host/answers :path "a.tour.edn" :answers {} :made {}}])]
    (is (= save-lines (lines-now refused)))
    (is (= :open (choices/standing refused (choices/card refused))))))

(deftest typing-on-an-accepted-change-modifies-it
  (let [made (:made (:tour (after at-proposed [:edit :type "x"] [:edit :undo])))
        text (string/join "\n" (concat (butlast save-lines) ["  (or (write! file)" "      (throw 1)))"]))
        accepted (after throwing
                        [:pick ["Throwing"] :accept]
                        [:host {:type :host/document :path path :text text :content-key "a" :epoch 1 :dirty? true}]
                        [:host {:type :host/answers :path "a.tour.edn" :answers {"Throwing" {:picked :accept}} :made made}])
        answer-after (fn [& events] (get-in (apply after accepted events) [:tour :answers "Throwing" :picked]))]
    (is (= :accept (answer-after (click [3 2]) [:edit :type ";"])) "but not beside it")
    (is (= :modify (answer-after (click [43 13]) [:edit :type "2"])))))

(deftest modify-puts-the-caret-in-the-change
  (let [{:keys [state effects]} (run throwing [:modify])]
    (is (= [42 3] (caret state)) "where its words begin to differ")
    (is (= [:send :focus-editor] (map first effects)))
    (is (= [:modify "Changed"] [(get-in state [:tour :answers "Throwing" :picked]) (choices/standing-words state (choices/card state))]))
    (is (empty? (sent state [:end-editing] [:modify])) "which is made only once")
    (is (= [42 3] (caret (after state [:end-editing] [:modify]))))
    (testing "and a model of one's own that gives the tour is told, once"
      (let [with-model (assoc-in throwing [:presence :agents]
                                 [{:id "s1" :client roster/assistant-client :connection :connected :tour "a.tour.edn"}])
            told (fn [state] (keep :text (sent state [:modify])))]
        (is (= ["On the card “Throwing” of the tour a.tour.edn, I picked modify."] (told with-model)))
        (is (empty? (told (after with-model [:modify] [:end-editing]))))))))

(def ^:private with-throwing
  (concat (butlast save-lines) ["  (or (write! file)" "      (throw 1)))"]))

(def ^:private made-already
  "The slide of a change that was in the file before anything was picked."
  (after throwing [:host {:type :host/document :path path :text (string/join "\n" with-throwing) :content-key "m" :epoch 1 :dirty? false}]))

(deftest a-change-made-already-shows-what-was-there
  (is (= [3 4 nil 40 41 42 "−" 43 44] (numbers-shown made-already)) "with the file's own numbers")
  (is (= [3 4 nil 40 41 42 43 "+" "+"] (numbers-shown throwing)) "as a change that isn't made has them on the old lines")
  (is (nil? (:proposed-rows (first (slide-code/pieces made-already (choices/card made-already))))) "and nothing left to propose"))

(deftest typing-in-a-change-made-already-modifies-it
  (let [typing (after made-already (click [42 6]))
        typed (after typing [:edit :type "x"])
        answer #(get-in % [:tour :answers])]
    (is (= [:open {}] [(choices/standing typing (choices/card typing)) (or (answer typing) {})]) "but not yet by a click")
    (is (= [[:view/pick {:titles ["Throwing"] :picked :modify}] [:view/edit nil]]
           (map (juxt :type #(not-empty (select-keys % [:titles :picked]))) (sent typing [:edit :type "x"]))))
    (is (= [:view/edit] (map :type (sent typed [:edit :type "y"]))) "only once")
    (is (= "  (or x(write! file)" (get (lines-now typed) 42)))
    (is (= {"Throwing" {:picked :modify :was-made? true}} (answer typed)))
    (is (= [3 4 nil 40 41 42 43 44] (numbers-shown typed)) "and then the old lines are gone")
    (is (= {} (answer (after typed [:edit :undo]))) "until it is as it was")
    (testing "typing beside it leaves it open"
      (is (= [:view/edit] (map :type (sent made-already (click [3 2]) [:edit :type ";"]))))
      (is (= {} (or (answer (after made-already (click [3 2]) [:edit :type ";"])) {}))))
    (testing "and Modify goes to where it differs"
      (is (= [42 3] (caret (after made-already [:modify])))))))

(deftest a-file-outside-the-cloud-is-typed-in-too
  (let [outside (after overview [:go-to-slide 3])
        click-outside [:begin-on-slide {:piece [0 0] :path "notes/a.qmd" :position [0 3] :proposed? true :rows 20}]
        typed (after outside [:try-option "Loudly"] click-outside [:edit :type "!"])]
    (is (= ["THE! end."] (get-in typed [:buffers "notes/a.qmd" :lines])))
    (is (= {"Outside" {:picked "Loudly" :modified? true}} (get-in typed [:tour :answers])) "with the option that shows")))

(deftest finding-and-replacing-on-a-slide
  (let [found (after reading (click [3 2]) [:open-find {}] [:set-find-query "limit-20"])]
    (is (= [19 13] (caret found)))
    (is (some #{20} (numbers-shown found)) "opens the lines around what is found"))
  (is (= [:view/pick :view/edit]
         (map :type (sent at-proposed [:open-find {}] [:set-find-query "throw 1"] [:set-find-replacement "throw 2"] [:replace-match])))))

(deftest a-definition-shows-on-the-slide
  (let [asked (after throwing (click [42 5]) [:jump-to-name {:name "write!" :namespace-id "app.save" :language-id :clojure
                                                             :from {:path path :line 43}}])]
    (is (= [3 4] (numbers-shown asked)))
    (is (nil? (:editing asked)))
    (is (= [2 0] (caret (after asked (click [2 0] :piece [1 0])))) "and can be typed in")
    (testing "until one goes back"
      (doseq [back [[:go-back] [:escape] [:step-back]]]
        (is (= (numbers-shown throwing) (numbers-shown (after asked back))))))
    (is (empty? (get-in (after asked [:pick ["Throwing"] :accept]) [:tour :asides])) "or picks something")))

(deftest escape-closes-one-thing-at-a-time
  (let [states (reductions after (after reading (click [3 2]) [:open-find {}]) [[:escape] [:escape] [:escape]])]
    (is (= [[true true true] [false true true] [false false true] [false false false]]
           (map (juxt #(get-in % [:find :open?]) (comp some? :editing) (comp some? :tour)) states)))))
