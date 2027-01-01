(ns codecloud.presentation.presence-state-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.agents.roster :as roster]
            [codecloud.presentation.presence-state :as presence-state]))

(def ^:private minute 60000)

(def ^:private snapshot
  {:id :working-tree
   :namespaces {"app.core" {:files [{:path "src/app/core.clj" :line-count 30}]}
                "app.db" {:files [{:path "src/app/db.clj" :line-count 12}]}}})

(def ^:private claude
  {:id "session-1" :name "Claude Code" :initials "CC" :hue 235 :present? true
   :place {:path "src/app/core.clj" :line 5} :doing "reading core.clj around line 5"
   :reads [{:path "src/app/core.clj" :start 1 :end 20 :at (* 2 minute)}]
   :changes []})

(def ^:private opencode
  {:id "session-2" :name "opencode" :initials "Op" :hue 150 :present? true
   :place {:path "src/app/db.clj" :line 4} :doing "changing db.clj"
   :reads []
   :changes [{:path "src/app/db.clj" :start 4 :end 5 :added 2 :removed 1 :at (* 3 minute) :credited? true}]})

(deftest paths-lead-to-pages
  (is (= {"src/app/core.clj" "app.core" "src/app/db.clj" "app.db"} (presence-state/page-index snapshot))))

(deftest the-followed-agent-stays-while-present
  (let [following (presence-state/received (assoc presence-state/initial :following "session-2") {:agents [claude opencode] :pins []})]
    (is (= "session-2" (:following following)))
    (is (nil? (:following (presence-state/received following {:agents [claude] :pins []})))
        "an agent gone from the presence is followed no longer")))

(deftest the-cloud-waits-for-the-next-agent-to-connect
  (let [connected (presence-state/received presence-state/initial {:agents [(assoc claude :since minute)] :pins []})
        waiting (presence-state/awaiting connected nil)
        newcomer (assoc opencode :id "session-3" :since (* 2 minute) :place nil :doing nil)]
    (is (= ["session-1"] (map :id (presence-state/connected-agents connected))))
    (is (= {:number 1 :agent nil :known #{"session-1"}} (:awaiting waiting)))
    (is (= waiting (presence-state/received waiting {:agents [(assoc claude :since minute)] :pins []}))
        "an agent known before the wait began is not the one awaited")
    (let [arrived (presence-state/received waiting {:agents [newcomer (assoc claude :since minute)] :pins []})]
      (is (= "session-3" (:following arrived)) "the next agent to connect is followed before it reads anything")
      (is (nil? (:awaiting arrived))))
    (is (nil? (:following (presence-state/received waiting {:agents [(assoc newcomer :present? false)] :pins []})))
        "an agent gone already is not followed")
    (is (= [nil nil] ((juxt :following :awaiting) (presence-state/stopped (assoc waiting :following "session-1")))))
    (is (empty? (presence-state/connected-agents {:agents [(assoc claude :parent "session-9") (assoc opencode :id "an-agent")]}))
        "subagents and the agent CodeCloud could not name are not offered")))

(deftest each-agent-stands-one-way
  (let [now (* 10 minute)
        fresh {:id "session-1" :name "Claude Code" :connection :connected :calls 0 :reads [] :changes []
               :subagents-active 0 :subagents-created 0}
        working (assoc fresh :calls 3 :active-at (- now 5000) :doing "reading core.clj")]
    (is (= :ready (presence-state/agent-status fresh now)))
    (is (= "Connected and ready, with no task taken yet" (presence-state/status-words fresh :ready)))
    (is (= :working (presence-state/agent-status working now)))
    (is (= "Working: reading core.clj" (presence-state/status-words working :working)))
    (is (= :idle (presence-state/agent-status working (+ now minute))) "a minute without work is idle")
    (is (= :idle (presence-state/agent-status (assoc fresh :calls 1) now)) "an agent that called a tool has taken work")
    (is (= :reconnecting (presence-state/agent-status (assoc working :connection :reconnecting) now)))
    (is (= :disconnected (presence-state/agent-status (assoc working :connection :disconnected) now)))
    (is (= "Subagents: none at work, none created yet" (presence-state/subagent-words fresh :full)))
    (is (= "Subagents: 1 at work, 3 created"
           (presence-state/subagent-words (assoc fresh :subagents-active 1 :subagents-created 3) :full)))
    (is (= "Subagents report only at Full reporting" (presence-state/subagent-words fresh :agents)))
    (let [presence {:agents [fresh (assoc working :id "session-2" :connection :reconnecting)
                             (assoc fresh :id "session-3" :connection :departed)
                             (assoc fresh :id "session-1/explorer" :parent "session-1")]}]
      (is (= ["session-1"] (map :id (presence-state/connected-agents presence)))
          "the badge and the pane count connected agents alone, so they agree")
      (is (= "1 agent connected" (presence-state/connected-words presence)))
      (is (= "No agent connected" (presence-state/connected-words {:agents []})))
      (is (= ["session-1" "session-2" "session-1/explorer"] (map :id (presence-state/listed-agents presence)))
          "an agent that left a while ago leaves the list"))))

(deftest an-agent-started-in-a-terminal-is-followed-once-it-connects
  (let [connected (presence-state/received presence-state/initial {:agents [(assoc opencode :since minute)] :pins []})
        launched (presence-state/launched connected "Claude Code" (* 2 minute))
        fresh-claude (assoc claude :id "session-4" :name "Claude Code 2" :since (+ (* 2 minute) 600) :place nil :doing nil)
        stray (assoc opencode :id "session-5" :since (+ (* 2 minute) 300))]
    (is (= {:number 1 :agent "Claude Code" :known #{"session-2"}} (:awaiting launched)))
    (is (= "session-4" (:following (presence-state/received launched {:agents [stray fresh-claude (assoc opencode :since minute)] :pins []})))
        "the agent the command started comes first, by its name")
    (is (= "session-5" (:following (presence-state/received launched {:agents [stray (assoc opencode :since minute)] :pins []})))
        "another newcomer will do when none has that name")
    (let [already (presence-state/received presence-state/initial {:agents [fresh-claude] :pins []})]
      (is (= ["session-4" nil] ((juxt :following :awaiting) (presence-state/launched already "Claude Code" (* 2 minute))))
          "an agent that connected just before the report came is followed at once")
      (is (= "Claude Code" (get-in (presence-state/launched already "Claude Code" (* 9 minute)) [:awaiting :agent]))
          "one that connected long before is not the one started"))))

(deftest the-chip-says-whom-the-cloud-follows-or-awaits
  (let [following #(assoc presence-state/initial :agents [%] :following "session-1")]
    (is (= "Following the agent (Claude Code), reading core.clj around line 5" (presence-state/chip-words (following claude))))
    (is (= "Following the agent (Claude Code), connected and yet to read a file"
           (presence-state/chip-words (following (assoc claude :place nil :doing nil)))))
    (is (= "Following the agent (Claude Code)" (presence-state/chip-words (following (assoc claude :doing nil)))))
    (is (= "Following the agent (Claude Code), reconnecting" (presence-state/chip-words (following (assoc claude :connection :reconnecting)))))
    (is (= "Following the agent (Claude Code), disconnected" (presence-state/chip-words (following (assoc claude :connection :disconnected))))
        "an agent that left is still followed, should it come back")
    (is (= "Waiting for the agent (Claude Code) to connect" (presence-state/chip-words (presence-state/awaiting presence-state/initial "Claude Code"))))
    (is (= "Waiting for an agent to connect" (presence-state/chip-words (presence-state/awaiting presence-state/initial nil))))
    (let [overdue (assoc-in (presence-state/awaiting presence-state/initial nil) [:awaiting :overdue?] true)]
      (is (= "No agent has connected to CodeCloud's hub" (presence-state/chip-words overdue)))
      (is (= "The agent (Claude Code) has not connected to CodeCloud's hub"
             (presence-state/chip-words (assoc-in overdue [:awaiting :agent] "Claude Code"))))
      (is (presence-state/overdue? overdue))
      (is (not (presence-state/overdue? (assoc overdue :following "session-1")))))
    (is (nil? (presence-state/chip-words presence-state/initial)))))

(deftest changes-to-open-files-raise-notices
  (let [[first-notices first-latest] (presence-state/change-notices [opencode] {:open-paths #{"src/app/db.clj"} :dirty-paths #{}} nil)]
    (is (= [] first-notices) "a view opening late raises nothing for changes made before")
    (is (= (* 3 minute) first-latest))
    (let [later (update opencode :changes conj {:path "src/app/db.clj" :start 9 :end 9 :added 1 :removed 1 :at (* 4 minute)})
          [notices latest] (presence-state/change-notices [later claude] {:open-paths #{"src/app/db.clj"} :dirty-paths #{}} first-latest)]
      (is (= ["The agent (opencode) changed src/app/db.clj, which is open here."] notices))
      (is (= (* 4 minute) latest))
      (is (= ["The agent (opencode) changed src/app/db.clj on disk while edits made here are unsaved. Saving them, VS Code asks whether to overwrite the agent's change."]
             (first (presence-state/change-notices [later claude] {:open-paths #{"src/app/db.clj"} :dirty-paths #{"src/app/db.clj"}}
                                                   first-latest)))
          "a change under unsaved edits says what saving them will do")
      (is (= ["The agent (opencode) changed src/app/db.clj by itself, outside the tour."]
             (first (presence-state/change-notices [later claude] {:open-paths #{} :dirty-paths #{} :tour-paths #{"src/app/db.clj"}}
                                                   first-latest)))))
    (is (= [] (first (presence-state/change-notices [opencode] {:open-paths #{"src/app/core.clj"} :dirty-paths #{}} 0)))
        "a change to a file not open here raises nothing")))

(deftest the-camera-keeps-up-with-the-agent-followed
  (let [page-of-path (presence-state/page-index snapshot)
        before (presence-state/received (assoc presence-state/initial :following "session-1") {:agents [claude opencode] :pins []})
        moved (presence-state/received before {:agents [(assoc claude :place {:path "src/app/db.clj" :line 9}) opencode] :pins []})]
    (is (= {:namespace-id "app.db" :path "src/app/db.clj" :line 9}
           (presence-state/followed-place before moved page-of-path #{"app.core" "app.db"})))
    (is (= {:namespace-id "app.db" :path "src/app/db.clj" :line 1 :whole? true}
           (presence-state/followed-place
            before
            (presence-state/received before {:agents [(assoc claude :place {:path "src/app/db.clj" :line 1 :whole? true}) opencode]
                                             :pins []})
            page-of-path #{"app.core" "app.db"}))
        "an agent reading a file whole is followed to the whole page")
    (is (nil? (presence-state/followed-place before before page-of-path #{"app.core" "app.db"})) "an agent that stays put needs no flight")
    (is (nil? (presence-state/followed-place before moved page-of-path #{"app.core"})) "nor one gone to a hidden page")
    (is (nil? (presence-state/followed-place (dissoc before :following) (dissoc moved :following) page-of-path #{"app.db"}))
        "nor any while no agent is followed")))

(deftest the-pane-lists-what-agents-did
  (let [pinned {:agents [claude opencode]
                :pins [{:id "pin-1" :agent-id "session-1" :path "src/app/core.clj" :line 9 :note "look here" :at (* 5 minute)}]}]
    (is (= [[:pin "Claude Code"] [:change "opencode"] [:read "Claude Code"]]
           (map (juxt :kind (comp :name :agent)) (presence-state/activity pinned 10)))
        "the newest first")
    (is (= 2 (count (presence-state/activity pinned 2))))))

(deftest marks-fade-and-changes-add-up
  (is (= 1 (presence-state/fade 1000 1000 presence-state/read-lifetime)))
  (is (= 0 (presence-state/fade 1000 (+ 1000 presence-state/read-lifetime) presence-state/read-lifetime)))
  (is (< 0.7 (presence-state/fade 0 (quot presence-state/read-lifetime 2) presence-state/read-lifetime) 0.8)
      "half its life gone, a mark keeps three quarters of its strength")
  (let [both {:agents [opencode (assoc claude :changes [{:path "src/app/db.clj" :start 1 :end 1 :added 1 :removed 0 :at (* 4 minute)}
                                                        {:path "src/app/core.clj" :at (* 4 minute)}])]}]
    (is (= {"app.db" {:added 3 :removed 1 :whole? false :agents ["opencode" "Claude Code"]}
            "app.core" {:added 0 :removed 0 :whole? true :agents ["Claude Code"]}}
           (presence-state/page-changes both (presence-state/page-index snapshot) (* 5 minute))))
    (is (empty? (presence-state/page-changes both (presence-state/page-index snapshot) (+ (* 4 minute) presence-state/change-lifetime)))
        "changes past their lifetime count no more")))

(deftest an-agent-is-linked-to-the-shell-tab-that-started-it
  (let [arrival (assoc claude :id "session-9" :since (* 4 minute))
        none-yet (presence-state/received presence-state/initial {:agents [] :pins []})
        waiting (presence-state/launched none-yet "Claude Code" (* 4 minute) "tab-2")]
    (is (= "tab-2" (get-in waiting [:awaiting :tab])) "the wait remembers the tab")
    (is (= {"tab-2" "session-9"} (:tab-agents (presence-state/received waiting {:agents [arrival] :pins []})))
        "the agent that connects is the tab's")
    (testing "an agent connected before the command's report came is linked at once"
      (let [connected (presence-state/received presence-state/initial {:agents [arrival] :pins []})
            launched (presence-state/launched connected "Claude Code" (+ (* 4 minute) 1000) "tab-2")]
        (is (= {"tab-2" "session-9"} (:tab-agents launched)))
        (is (= "session-9" (:following launched)))))
    (testing "a command no tab ran links nothing"
      (is (= {} (:tab-agents (presence-state/received (presence-state/launched none-yet "Claude Code" (* 4 minute))
                                                      {:agents [arrival] :pins []})))))))

(deftest an-agent-in-a-shell-tab-is-known-unconnected
  (let [received (fn [presence & agents] (presence-state/received presence {:agents (vec agents) :pins []}))
        started (presence-state/launched (received presence-state/initial) "Claude Code" minute "tab-2")
        overdue (assoc-in started [:awaiting :overdue?] true)
        arrival (assoc claude :since (+ minute 600))]
    (is (= {} (presence-state/unconnected started)) "it may connect yet")
    (is (= {"tab-2" "Claude Code"} (presence-state/unconnected overdue)))
    (is (= {} (presence-state/unconnected (received started arrival)) (presence-state/unconnected (received overdue arrival))))
    (is (= {"tab-2" "Claude Code"} (presence-state/unconnected (received (received started arrival) (assoc arrival :connection :disconnected))))
        "its connection can go while it runs on")
    (is (= {} (presence-state/unconnected (presence-state/ended overdue "tab-2"))))
    (is (= [nil nil] (map (comp :awaiting #(presence-state/ended % "tab-2")) [started overdue])) "nothing is waited for that has quit")
    (is (:awaiting (presence-state/ended started "tab-1")) "another tab's end says nothing of it")
    (is (= {} (presence-state/unconnected (presence-state/launched presence-state/initial "Claude Code" minute)))
        "one in a terminal elsewhere can't be reached")))

(deftest where-the-agent-asked-for-is-at-work
  (let [received (fn [presence agents] (presence-state/received presence {:agents agents :pins []}))
        second-claude (assoc claude :id "session-4" :since (* 4 minute))
        first-claude (assoc claude :since minute)]
    (is (nil? (presence-state/at-work presence-state/initial "Claude Code")) "none connected, none awaited")
    (testing "an agent connected from no shell tab of the cloud"
      (is (= {:agent first-claude} (presence-state/at-work (received presence-state/initial [first-claude]) "Claude Code"))))
    (testing "an agent a shell tab started comes with its tab, even when another connected later"
      (let [started (-> (received presence-state/initial [first-claude])
                        (presence-state/launched "Claude Code" (+ minute 1000) "tab-3")
                        (received [first-claude second-claude]))]
        (is (= {:agent first-claude :tab "tab-3"} (presence-state/at-work started "Claude Code")))))
    (testing "an agent a command started is at work on its way to connect"
      (let [waiting (presence-state/launched presence-state/initial "Claude Code" minute "tab-3")]
        (is (= {:tab "tab-3"} (presence-state/at-work waiting "Claude Code")))
        (is (nil? (presence-state/at-work (assoc-in waiting [:awaiting :overdue?] true) "Claude Code"))
            "one that has not come in time is not at work")
        (is (nil? (presence-state/at-work waiting "opencode")) "nor is a wait for another program's agent")))
    (testing "another agent's presence says nothing of Claude Code"
      (is (nil? (presence-state/at-work (received presence-state/initial [opencode]) "Claude Code"))))))

(deftest a-tour-is-from-an-agent
  (let [assistant {:id "session-3" :name "Assistant" :client roster/assistant-client :present? true}
        maker (fn [& agents] (:id (presence-state/tour-maker {:agents (vec agents)} "a.tour.edn")))]
    (is (= "session-1" (maker opencode (assoc claude :tour "a.tour.edn")) (maker claude)))
    (is (nil? (maker opencode claude)))
    (is (= "session-1" (maker claude assistant)) "the assistant writes none by itself")
    (is (nil? (maker)))))
