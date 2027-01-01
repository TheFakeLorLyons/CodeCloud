(ns codecloud.presentation.tour-state-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.fixtures :as fixtures]
            [codecloud.languages :as languages]
            [codecloud.presentation.choices :as choices]
            [codecloud.presentation.jump-trail :as jump-trail]
            [codecloud.presentation.tour-state :as tour-state]
            [codecloud.presentation.ui-state :as ui-state]))

(defn- after [state & events]
  (reduce (fn [current event] (:state (ui-state/handle current event))) state events))

(defn- sent
  "The messages one event sends."
  [state event]
  (keep (fn [[kind message]] (when (= :send kind) (dissoc message :protocol/version))) (:effects (ui-state/handle state event))))

(defn- tour-message [path & titles]
  [:host {:type :host/tour :path path :tour {:title "T" :cards (mapv #(hash-map :title %) titles)}}])

(defn- mistaken [path]
  [:host {:type :host/tour :path path :problems [{:line 4 :message "Unmatched delimiter"}]}])

(def ^:private overview
  (after ui-state/initial-state (tour-message "a.tour.edn" "One" "Two" "Three")))

(def ^:private first-slide
  (after overview [:step-slide 1]))

(defn- card-title [state]
  (:title (choices/card state)))

(deftest a-tour-is-walked-slide-by-slide
  (is (= [0 nil] [(:slide (:tour overview)) (card-title overview)]) "from the first slide, which shows the others")
  (let [titles (fn [& events] (card-title (apply after first-slide events)))]
    (is (= "One" (titles)))
    (is (= "Two" (titles [:step-slide 1])))
    (is (= nil (titles [:step-slide -1] [:step-slide -1])) "there is none before the first")
    (is (= "Three" (titles [:step-slide 1] [:step-slide 1] [:step-slide 1])) "nor after the last")
    (is (= "Three" (titles [:go-to-slide 3])))
    (is (= "One" (titles [:go-to-slide 4])))
    (is (= nil (titles [:go-to-slide 0])))))

(deftest leaving-a-tour-leaves-the-cloud-as-it-was
  (is (tour-state/touring? first-slide))
  (is (= ui-state/initial-state (assoc (after first-slide [:leave-tour]) :jump-trail jump-trail/initial :tours tour-state/none-found))
      "but for the slide to go on from")
  (is (= [:view/close-tour] (map :type (sent first-slide [:leave-tour]))) "and its file is no longer followed")
  (is (empty? (sent ui-state/initial-state [:leave-tour]))))

(deftest leaving-a-slide-saves-what-it-changed
  (is (= {:type :view/leave-slide} (first (sent first-slide [:step-slide 1])) (first (sent first-slide [:go-to-slide 0]))))
  (is (empty? (concat (sent first-slide [:go-to-slide 1]) (sent overview [:step-slide -1]))) "but not while staying on it"))

;; Slides on the jump trail

(def ^:private view {:camera {:target [0 0 0] :distance 50}})

(defn- walking
  "As `after`, with the camera's view noted as the renderer does when a tour
  starts or ends."
  [state & events]
  (reduce (fn [current event]
            (let [{:keys [effects] now :state} (ui-state/handle current event)
                  noted (some (fn [[kind place]]
                                (case kind
                                  :note-departure {:from view :to place}
                                  :note-return {:from place :to view}
                                  nil))
                              effects)]
              (cond-> now noted (after [:departed noted]))))
          state
          events))

(def ^:private abc (tour-message "a.tour.edn" "One" "Two" "Three"))

(defn- trail-names [{{:keys [jumps at]} :jump-trail}]
  [(mapv (comp :label :to) jumps) at])

(deftest slides-join-the-trail-of-jumps
  (let [walked (walking ui-state/initial-state abc [:step-slide 1] [:go-to-slide 3])
        titles (fn [& events] (card-title (apply walking walked events)))]
    (is (= [["T" "Slide 1" "Slide 3"] 3] (trail-names walked)))
    (is (= "One" (titles [:go-back])))
    (is (= nil (titles [:go-back] [:go-back])) "the slide that shows the others")
    (is (= "Three" (titles [:go-back] [:go-back] [:go-forward] [:go-forward])))
    (is (some #{:view/leave-slide} (map :type (sent walked [:go-back]))) "which saves what the slide changed")
    (testing "walking to and fro goes along the trail, and elsewhere starts anew from there"
      (is (= [["T" "Slide 1" "Slide 3"] 2] (trail-names (walking walked [:go-to-slide 1]))))
      (is (= [["T" "Slide 1" "Slide 3"] 3] (trail-names (walking walked [:go-to-slide 1] [:go-to-slide 3]))))
      (is (= [["T" "Slide 1" "Slide 2"] 3] (trail-names (walking walked [:go-back] [:step-slide 1])))))
    (testing "a slide is found again among others"
      (is (= "One" (titles (tour-message "a.tour.edn" "New" "One" "Three") [:go-back]))))
    (testing "also as the one behind, once another was put before it"
      (is (= 2 (second (trail-names (walking walked (tour-message "a.tour.edn" "New" "One" "Two" "Three") [:go-to-slide 2]))))))
    (testing "what changes in the tour's file is no step"
      (is (= (trail-names walked)
             (trail-names (walking walked (tour-message "a.tour.edn" "New" "One" "Two" "Three")))
             (trail-names (walking walked (tour-message "a.tour.edn" "One" "Two" "Renamed"))))))))

(deftest the-trail-leads-out-of-a-tour-and-back-in
  (let [out (walking ui-state/initial-state abc [:step-slide 1] [:step-slide 1] [:leave-tour])
        again (walking out [:go-back] abc)]
    (is (not (tour-state/touring? out)))
    (is (= [{:type :view/open-tour :path "a.tour.edn"}] (sent out [:go-back])))
    (testing "back is the slide it was left at"
      (is (= "Two" (card-title again)))
      (is (= "One" (card-title (walking again [:go-back]))))
      (is (= "Two" (card-title (walking out [:go-back] (tour-message "a.tour.edn" "New" "One" "Two")))) "though it moved")
      (testing "back from its start is the cloud"
        (let [{:keys [state effects]} (ui-state/handle (walking again [:go-back] [:go-back]) [:go-back])]
          (is (not (tour-state/touring? state)))
          (is (= [:view/close-tour] (keep (fn [[kind message]] (when (= :send kind) (:type message))) effects)))
          (is (some #{[:fly-to-view (:camera view)]} effects)))))))

(deftest a-tour-goes-on-where-it-was-left
  (let [left (after ui-state/initial-state abc [:step-slide 2] [:leave-tour])
        started (fn [state & events] (card-title (apply after state events)))]
    (is (= "Two" (started left abc)))
    (is (= [2 3] (tour-state/left-at left "a.tour.edn")))
    (is (= "Two" (started left (tour-message "a.tour.edn" "New" "One" "Two"))) "though it moved")
    (is (= nil (started left (tour-message "a.tour.edn" "One" "Else" "Three"))) "or from its start, once the slide is gone")
    (is (= nil (started left (assoc-in abc [1 :anew?] true))) "or once it was written anew")
    (is (= nil (started left (tour-message "b.tour.edn" "Two"))))
    (testing "and from its start once it was walked to its end"
      (let [finished (after left abc [:step-slide 1] [:leave-tour])]
        (is (nil? (tour-state/left-at finished "a.tour.edn")))
        (is (= nil (started finished abc)))
        (is (= "Three" (started left abc [:step-slide 1] (tour-message "b.tour.edn" "Else") abc)) "though not on the way to another and back")))
    (testing "the host remembers it for the next time"
      (let [{:keys [value] :as saved} (last (sent (after ui-state/initial-state abc [:step-slide 1]) [:step-slide 1]))]
        (is (= [:view/save-preference :tour-places] ((juxt :type :key) saved)))
        (is (= "Two" (started ui-state/initial-state [:host {:type :host/init :tour-places value}] abc)))))
    (is (= {} (get-in (after left [:host {:type :host/tours :paths ["b.tour.edn"]}]) [:tours :places])) "as long as there is such a tour")))

(deftest a-tour-joins-the-trail-beside-another
  (let [other (walking ui-state/initial-state abc [:step-slide 1] (tour-message "b.tour.edn" "Else"))]
    (is (= [["T" "Slide 1" "T"] 3] (trail-names other)))
    (is (= [{:type :view/open-tour :path "a.tour.edn"}] (sent other [:go-back])))
    (is (= "One" (card-title (walking other [:go-back] abc))))
    (is (= [["T" "Slide 1" "T"] 2] (trail-names (walking other [:go-back] abc))))))

(def ^:private orchard
  (let [snapshot (fixtures/build-snapshot
                  (map (fn [[path text]] (languages/analyze-file path text {}))
                       {"src/orchard/core.clj" "(ns orchard.core)\n\n(defn plant [] 1)\n\n(defn water [] (plant))\n"
                        "src/orchard/util.clj" "(ns orchard.util)\n"})
                  {:id :working-tree :label "Working tree" :time 0})]
    (walking ui-state/initial-state
             [:host {:type :host/snapshot :snapshot snapshot}]
             [:host {:type :host/tour :path "a.tour.edn"
                     :tour {:title "T" :cards [{:title "One" :code [{:file "src/orchard/core.clj" :show ['water]}]}]}}]
             [:step-slide 1])))

(def ^:private planting {:namespace-id "orchard.core" :path "src/orchard/core.clj" :line 3})

(deftest a-slide-leads-to-its-code-in-the-cloud
  (let [{:keys [state effects]} (ui-state/handle orchard [:go-to-code planting])]
    (is (not (tour-state/touring? state)))
    (is (some #{[:fly-to-line planting]} effects))
    (is (= [:view/close-tour] (filter #{:view/close-tour} (map (comp :type second) (filter #(= :send (first %)) effects)))))
    (is (not-any? #{:note-return} (map first effects)) "the jump is noted once")
    (is (= [{:type :view/open-tour :path "a.tour.edn"}] (sent state [:go-back])) "and back is the slide"))
  (testing "as it is now, whatever commit the cloud shows"
    (let [commit (assoc (:snapshot orchard) :id "c1")
          in-history (walking orchard [:leave-tour] [:select-snapshot "c1"] [:host {:type :host/snapshot :snapshot commit}]
                              [:go-back] [:host {:type :host/tour :path "a.tour.edn" :tour (select-keys (:tour orchard) [:title :cards])}])
          there (walking in-history [:go-to-code planting])]
      (is (= ["c1" :working-tree] (map (comp :id :snapshot) [in-history there])))
      (is (= :working-tree (:snapshot-id (:to (peek (:jumps (:jump-trail there)))))))))
  (testing "a page that is hidden shows again"
    (let [hidden (walking orchard [:hide-page "orchard.core"])]
      (is (not (contains? (:visible-ids hidden) "orchard.core")))
      (is (contains? (:visible-ids (walking hidden [:go-to-code planting])) "orchard.core"))))
  (testing "what a page's menu does in the cloud, the tour is left for"
    (let [closer (walking orchard [:leave-tour-for-page "orchard.core"] [:click-namespace "orchard.core"])]
      (is (= [nil "orchard.core"] [(:tour closer) (:focused-id closer)]))
      (is (= "core.clj" (:label (:to (peek (:jumps (:jump-trail closer))))))))))

(deftest a-definition-looked-up-on-a-slide-is-a-step
  (let [asked (walking orchard [:show-definition planting])
        asides (fn [& events] (count (get-in (apply walking asked events) [:tour :asides])))]
    (is (= 1 (asides)))
    (is (= 0 (asides [:go-back]) (asides [:escape]) (asides [:step-back])))
    (is (= 1 (asides [:go-back] [:go-forward]) (asides [:escape] [:go-forward])))
    (is (= 2 (asides [:show-definition (assoc planting :line 5)])))
    (is (= 1 (asides [:show-definition (assoc planting :line 5)] [:go-back])))))

(def ^:private choosing
  (after ui-state/initial-state
         [:host {:type :host/tour :path "a.tour.edn" :answers {"One" {:picked :accept}}
                 :tour {:title "T" :cards [{:title "One" :change [{:file "a.md" :old "1" :new "2"}]}
                                           {:title "Two" :options [{:label "Back" :go "One"} {:label "Later"}]}]}
                 :documents [{:path "a.md" :text "2\n" :content-key "k" :epoch 1 :dirty? false}]}]
         [:step-slide 1]))

(deftest the-host-makes-what-is-picked
  (is (= [{:type :view/pick :titles ["One" "Two"] :picked :accept}] (sent choosing [:pick ["One" "Two"] :accept])))
  (is (= [{:type :view/undo-picks :titles ["One"]}] (sent choosing [:undo-picks ["One"]])))
  (let [answers {"Two" {:picked "Later"}}
        told (fn [path] (get-in (after choosing [:try-option "Later"] [:host {:type :host/answers :path path :answers answers :made {}}])
                                [:tour :answers]))]
    (is (= answers (told "a.tour.edn")))
    (is (= {"One" {:picked :accept}} (told "b.tour.edn")) "but not of a tour given before")))

(deftest an-agent-that-may-write-makes-its-changes-at-once
  (let [change (fn [words] [{:file "a.md" :old "1" :new words}])
        now-with (fn [& cards] [:host {:type :host/tour :path "a.tour.edn" :tour {:title "T" :cards (into [{:title "One" :change (change "2")}] cards)}}])
        picks (fn [state event] (map (juxt :type :titles :picked) (sent state event)))
        writing (after choosing [:let-agent-write true])
        another {:title "Another" :change (change "3")}]
    (is (empty? (picks choosing (now-with another))) "off at first, so they wait")
    (is (= [[:view/pick ["Another"] :accept]] (picks writing (now-with another))))
    (is (:by-agent? (first (sent writing (now-with another)))) "and the host tells of those it made")
    (is (empty? (picks writing (now-with))) "what was there before waits still")
    (is (empty? (picks (after writing (now-with another)) (now-with another))) "one undone stays undone")
    (is (= [[:view/pick ["Another"] :accept]] (picks (after writing (now-with another)) (now-with (assoc another :change (change "4"))))))
    (is (empty? (picks writing (now-with (assoc another :kind :sketch) (assoc another :title "Asks" :options [{:label "Later"}])))))
    (is (empty? (picks (after writing [:leave-tour] (now-with)) (now-with another))) "it is let for one sitting")
    (is (empty? (picks writing (assoc-in (now-with another) [1 :path] "b.tour.edn"))) "and for one tour")))

(deftest an-option-goes-to-its-slide
  (let [second-slide (after choosing [:step-slide 1])]
    (is (= "One" (card-title (after second-slide [:pick ["Two"] "Back"]))))
    (is (= [:view/pick :view/leave-slide] (take 2 (map :type (sent second-slide [:pick ["Two"] "Back"])))))
    (is (= "Two" (card-title (after second-slide [:pick ["Two"] "Later"]))))))

(deftest what-is-tried-or-chosen-lasts-for-the-slide
  (let [tried (after choosing [:try-option "Later"])
        chosen (after choosing [:go-to-slide 0] [:choose-cards ["One" "Two"]])]
    (is (= ["Later" nil] (map #(get-in % [:tour :trying]) [tried (after tried [:step-slide 1])])))
    (is (= [#{"One" "Two"} #{"Two"} nil]
           (map #(get-in % [:tour :chosen]) [chosen (after chosen [:choose-cards ["One"]]) (after chosen [:step-slide 1])])))
    (is (= #{"One" "Two"} (get-in (after chosen [:choose-cards ["One"]] [:choose-cards ["One" "Two"]]) [:tour :chosen]))
        "all are chosen when some weren't")))

(deftest a-file-the-cloud-leaves-out-is-kept-for-the-tour
  (is (= {:lines ["2"] :language :markdown :namespace-id nil}
         (select-keys (get-in choosing [:buffers "a.md"]) [:lines :language :namespace-id])))
  (is (= {} (:buffers (after choosing [:leave-tour]))))
  (is (= {} (:buffers (after ui-state/initial-state [:host {:type :host/document :path "a.md" :text "2" :epoch 1}])))
      "and not outside of one"))

(deftest a-tour-whose-file-changes-stays-at-its-slide
  (let [second-slide (after first-slide [:step-slide 1])
        title-after (fn [message] (card-title (after second-slide message)))]
    (is (= "New" (title-after (tour-message "a.tour.edn" "One" "New" "Three"))))
    (testing "or at the last, when it has fewer now"
      (is (= "Only" (title-after (tour-message "a.tour.edn" "Only")))))
    (testing "with a mistake in it, the tour is shown as it was"
      (let [{:keys [tour] :as state} (after second-slide (mistaken "a.tour.edn"))]
        (is (= ["Two" [4]] [(card-title state) (map :line (:problems tour))]))
        (is (empty? (get-in (after state (tour-message "a.tour.edn" "One" "Two")) [:tour :problems])))))))

(deftest a-slide-stays-when-others-come-before-it
  (let [second-slide (after first-slide [:step-slide 1])
        grown (after second-slide (tour-message "a.tour.edn" "One" "Added" "Two" "Three"))]
    (is (= ["Two" 3] [(card-title grown) (:slide (:tour grown))]))
    (is (= "Added" (card-title (after second-slide (tour-message "a.tour.edn" "Two" "One") [:step-slide 1]
                                      (tour-message "a.tour.edn" "Added")))))))

(defn- replying [& replies]
  [:host {:type :host/tour :path "a.tour.edn" :answers {"One" {:said [{:text "Why?" :after 0}]}}
          :tour {:title "T" :cards [{:title "One" :say "It is." :replies (vec replies)} {:title "Two"}]}}])

(deftest a-card-is-talked-on
  (let [asked (after first-slide [:say-on-card " Why?\n" 0])
        said (fn [state] (get-in state [:tour :answers "One" :said]))]
    (is (= [{:type :view/say :title "One" :text "Why?" :after 0}] (sent first-slide [:say-on-card " Why?\n" 0])))
    (is (= [{:text "Why?" :after 0}] (said asked)) "it shows at once")
    (is (= [1] (map :after (sent (after asked (replying "Because.")) [:say-on-card "Oh." 0]))))
    (is (empty? (concat (sent first-slide [:say-on-card " \n" 0]) (sent overview [:say-on-card "Why?" 0])))))
  (let [answered (after first-slide (replying "Because."))
        again (after answered (replying "Because." "Really."))]
    (is (= {"One" ["Because." "Really."]} (get-in again [:tour :replies])))
    (is (identical? (choices/card answered) (choices/card again)) "the slide has nothing to draw again")
    (is (= {:title "One" :say "It is."} (choices/card again)))
    (is (= {"One" ["Because." "Really."]} (get-in (after again (mistaken "a.tour.edn")) [:tour :replies])))))

(deftest an-agent-shows-by-the-tour-file-alone
  (let [by-file? (fn [state & events] (boolean (get-in (apply after state events) [:tour :by-file?])))
        named (fn [agent-name] (assoc-in (tour-message "a.tour.edn" "One" "Two" "Three") [1 :tour :agent] agent-name))
        answered (assoc-in (tour-message "a.tour.edn" "One" "Two" "Three") [1 :tour :cards 0 :replies] ["Because."])
        invitation [:host {:type :host/tour-invitation :path "a.tour.edn" :title "T" :slide-count 3}]]
    (is (= [false false false] [(by-file? first-slide) (by-file? first-slide (tour-message "a.tour.edn" "One" "Two")) (by-file? ui-state/initial-state answered)])
        "not by a card rewritten, which anyone can do, nor by answers from another day")
    (is (= [true true] [(by-file? first-slide answered) (by-file? first-slide (named "Codex"))]))
    (is (by-file? first-slide answered answered) "and it is still there when the file changes again")
    (is (not (by-file? first-slide answered [:leave-tour] answered)) "but not on another visit")
    (is (= [true false] [(by-file? ui-state/initial-state invitation (named "Codex")) (by-file? ui-state/initial-state (named "Codex"))])
        "who has just given a tour is there, and who gave it once need not be")
    (is (= "Codex" (get-in (after first-slide (named "Codex") (mistaken "a.tour.edn")) [:tour :giver])) "a mistake in the file doesn't take its name")
    (let [connected {:id "s1" :name "Codex" :connection :connected :tour "a.tour.edn"}]
      (is (not (by-file? (assoc-in first-slide [:presence :agents] [connected]) answered)) "a connected one shows by itself"))))

(deftest an-answer-on-another-slide-is-noticed
  (let [unread (fn [state] (get-in state [:tour :unread]))
        elsewhere (after first-slide [:step-slide 1] (replying "Because."))]
    (is (= #{"One"} (unread elsewhere) (unread (after elsewhere (replying "Because.")))))
    (is (= #{} (unread (after elsewhere [:step-slide -1]))))
    (is (= #{} (unread (after first-slide (replying "Because.")))) "one on the card shown is read there")
    (is (empty? (unread (after ui-state/initial-state (replying "Because.")))) "nor are those from before")))

(deftest an-invitation-is-from-an-agent
  (let [agent {:id "s1" :name "Claude Code" :connection :connected :calls 1 :since 1}
        invited (fn [& agents]
                  (after ui-state/initial-state [:host {:type :host/presence :agents (vec agents) :pins []}]
                         [:host {:type :host/tours :paths ["a.tour.edn" "b.tour.edn"]}]
                         [:host {:type :host/tour-invitation :path "a.tour.edn" :title "T" :slide-count 1}]))
        following (fn [state path] (get-in (after state [:start-tour path]) [:presence :following]))
        other {:id "s2" :name "Codex" :connection :connected :since 2}]
    (is (= "s1" (following (invited (assoc agent :tour "a.tour.edn") other) "a.tour.edn")))
    (is (= "s1" (following (invited agent) "a.tour.edn")) "or most likely is, when no other is connected")
    (is (nil? (following (invited agent other) "a.tour.edn")))
    (is (nil? (following (invited agent) "b.tour.edn")))
    (is (= "s2" (following (after (invited (assoc agent :tour "a.tour.edn") other) [:follow-agent "s2"]) "a.tour.edn"))
        "whom the person follows is theirs to change")))

(deftest a-tour-that-never-read-has-no-slides
  (let [{:keys [tour]} (after ui-state/initial-state (mistaken "tours/saving.tour.edn"))]
    (is (= ["saving" [] 0] ((juxt :title :cards :slide) tour)))))

(deftest up-and-down-are-other-tours
  (let [among (after first-slide [:host {:type :host/tours :paths ["a.tour.edn" "b.tour.edn"]}])]
    (is (= 1 (tour-state/tour-number among)))
    (is (= [{:type :view/open-tour :path "b.tour.edn"}] (sent among [:change-tour 1])))
    (is (empty? (sent among [:change-tour -1])))
    (testing "each is found at the slide it was left at"
      (let [other (after among (tour-message "b.tour.edn" "Else" "More"))]
        (is (= [0 2] [(:slide (:tour other)) (tour-state/tour-number other)]))
        (is (= "One" (card-title (after other (tour-message "a.tour.edn" "One" "Two")))))))))

(deftest an-invitation-waits-until-it-is-taken-up
  (let [invitation {:path "b.tour.edn" :title "B" :slide-count 7}
        invited (after ui-state/initial-state
                       [:host {:type :host/tours :paths ["a.tour.edn" "b.tour.edn"]}]
                       [:host (assoc invitation :type :host/tour-invitation)])
        waiting (fn [& events] (get-in (apply after invited events) [:tours :invitation]))]
    (is (= invitation (waiting)))
    (is (= (assoc invitation :later? true) (waiting [:put-off-tour])))
    (is (= invitation (waiting (tour-message "a.tour.edn" "One"))) "another tour doesn't take it up")
    (is (nil? (waiting (tour-message "b.tour.edn" "One"))))
    (is (nil? (waiting [:host {:type :host/tours :paths ["a.tour.edn"]}])) "or its file is gone")))

(deftest a-new-tour-is-about-the-file-in-hand
  (let [snapshot {:id :working-tree :namespaces {"app.save" {:id "app.save" :files [{:path "src/app/save.clj"}]}}}
        focused (assoc ui-state/initial-state :snapshot snapshot :focused-id "app.save")]
    (is (= [{:type :view/new-tour :path "src/app/save.clj"}] (sent focused [:new-tour])))
    (is (= [{:type :view/new-tour :path nil}] (sent ui-state/initial-state [:new-tour])))))

(deftest a-slide-is-added-about-what-is-selected
  (let [path "src/app/save.clj"
        snapshot {:id :working-tree
                  :namespaces {"app.save" {:id "app.save" :files [{:path path}] :definitions [{:name "save!" :line 2 :end-line 3}]}}}
        selecting (fn [anchor caret]
                    (assoc ui-state/initial-state :working-snapshot snapshot :editing {:path path :namespace-id "app.save"}
                           :buffers {path {:lines ["(ns app.save)" "(defn save! []" "  1)" "(def limit 3)"] :anchor anchor :caret caret}}))
        card-of (fn [state]
                  (let [[{:keys [type card]} & more] (sent state [:add-to-tour "app.save"])]
                    (is (= [:view/add-to-tour nil] [type more]))
                    (dissoc card :say)))]
    (is (= {:title "save.clj" :code [{:file path}]} (card-of (selecting [0 0] [0 0]))))
    (is (= {:title "save! in save.clj" :code [{:file path :show ['save!]}]} (card-of (selecting [2 1] [1 0])) (card-of (selecting [1 0] [3 0]))))
    (is (= {:title "save.clj, lines 1-2" :code [{:file path :show [["(ns app.save)" "(defn save! []"]]}]} (card-of (selecting [0 0] [1 3]))))))

(deftest changes-are-reviewed-on-request
  (is (= [{:type :view/review-changes :paths ["src/app"]}] (sent ui-state/initial-state [:review-changes ["src/app"]]))))

(deftest the-divider-is-remembered
  (let [split (fn [share] (:board-split (after ui-state/initial-state [:resize-board share])))]
    (is (= [0.6 0.75 0.25 0.5] (map split [0.6 0.9 0 nil])) "neither half can be closed, and nil evens them"))
  (is (= [{:type :view/save-preference :key :board-split :value 0.6}] (sent ui-state/initial-state [:resize-board 0.6]))))
