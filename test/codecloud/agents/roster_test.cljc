(ns codecloud.agents.roster-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.agents.roster :as roster]))

(def ^:private minute (* 60 1000))

(def ^:private second-ms 1000)

(def ^:private claude-info {"name" "claude-code" "version" "2.1.330"})

(deftest agents-are-called-by-familiar-names
  (is (= "Claude Code" (roster/agent-name {"name" "claude-code" "version" "2.1.0"})))
  (is (= "Codex" (roster/agent-name {"name" "codex-mcp-client" "title" "Codex"})))
  (is (= "VS Code" (roster/agent-name {"name" "Visual Studio Code"})))
  (is (= "Fleet Captain" (roster/agent-name {"name" "fleet" "title" "Fleet Captain"})) "a title beats a bare name")
  (is (= "fleet" (roster/agent-name {"name" "fleet"})))
  (is (= "An agent" (roster/agent-name nil)))
  (is (= "An agent" (roster/agent-name {"name" ""}))))

(deftest a-sentence-is-about-the-agent-whichever-it-is
  (is (= ["The agent (Codex)" "The agent" "The agent"] (map roster/agent-words ["Codex" "An agent" nil])))
  (is (= "the agent (deepseek-chat)" (roster/agent-words "the agent" "deepseek-chat"))))

(deftest sessions-come-and-go
  (let [opened (-> {}
                   (roster/opened "first" claude-info "2025-06-18" 0)
                   (roster/opened "second" {"name" "opencode"} "2025-03-26" (* 3 minute)))]
    (testing "a session that has neither listened nor called a tool is connecting, which counts as no agent"
      (is (= :connecting (roster/status (get opened "first") (* 30 second-ms))))
      (is (empty? (roster/present-agents opened (* 3 minute))))
      (is (= :gone (roster/status (get opened "first") (* 2 minute))) "and is gone after a minute"))
    (testing "an agent listening on a stream is connected however quiet it is"
      (let [listening (roster/listening opened "first" (* 30 second-ms))]
        (is (= [{:session "first" :name "Claude Code" :since 0 :calls 0 :status :connected}]
               (roster/present-agents listening (* 12 minute))))
        (is (= 1 (roster/connected-count (roster/present-agents listening (* 12 minute)))))))
    (testing "an agent that only calls tools is connected while it spoke within ten minutes"
      (let [called (-> opened (roster/called "second" (* 4 minute)) (roster/called "second" (* 5 minute)))]
        (is (= [["opencode" 2 :connected]] (map (juxt :name :calls :status) (roster/present-agents called (* 14 minute)))))
        (is (empty? (roster/present-agents called (* 16 minute))))))
    (testing "CodeCloud's assistant is connected until it closes its session"
      (let [asked (-> opened (roster/opened "ours" {"name" roster/assistant-client} "2025-06-18" 0) (roster/called "ours" 1))]
        (is (= ["ours"] (map :session (roster/present-agents asked (* 60 minute)))))
        (is (nil? (roster/next-change asked (* 60 minute))))
        (is (empty? (roster/present-agents (roster/closed asked "ours") (* 60 minute))))))
    (testing "an ended session leaves, and changes to unknown sessions change nothing"
      (is (= ["second"] (keys (roster/closed opened "first"))))
      (is (= opened (roster/seen opened "missing" 5)))
      (is (= opened (roster/stopped-listening opened "missing" 5))))
    (testing "streams never count below zero"
      (is (zero? (:streams (get (roster/stopped-listening opened "first" 1) "first")))))))

(deftest an-agent-that-listened-reconnects-or-leaves-within-seconds
  (let [listened (-> {}
                     (roster/opened "claude" claude-info "2025-06-18" 0)
                     (roster/listening "claude" second-ms))
        quit (roster/stopped-listening listened "claude" (* 5 minute))
        moment (+ (* 5 minute) (* 2 second-ms))]
    (is (= [:reconnecting] (map :status (roster/present-agents quit moment)))
        "a stream reopening within a few seconds keeps the agent")
    (is (zero? (roster/connected-count (roster/present-agents quit moment))) "though it no longer counts as connected")
    (is (empty? (roster/present-agents quit (+ (* 5 minute) (* 4 second-ms)))) "after three seconds without a stream it left")
    (is (= roster/reconnect-grace-milliseconds (roster/next-change quit (* 5 minute)))
        "the hub looks again when the grace runs out")
    (is (nil? (roster/next-change listened (* 5 minute))) "and a listening agent changes by itself never")
    (is (= [:connected] (map :status (roster/present-agents (roster/listening quit "claude" moment) (* 9 minute))))
        "coming back on a new stream it is connected again")))

(deftest an-agent-connecting-again-takes-its-place
  (let [quit (-> {}
                 (roster/opened "old" claude-info "2025-06-18" 0)
                 (roster/listening "old" second-ms)
                 (roster/stopped-listening "old" (* 2 second-ms)))
        again (roster/opened quit "new" claude-info "2025-06-18" (* 3 second-ms))]
    (is (= ["new"] (keys again)) "a client that lost its streams and initializes again is one agent")
    (is (= ["old"] (get-in again ["new" :supersedes])))
    (testing "two agents of one client both listening stay two"
      (let [two (-> {}
                    (roster/opened "a" claude-info "2025-06-18" 0)
                    (roster/listening "a" 1)
                    (roster/opened "b" claude-info "2025-06-18" (* 9 second-ms)))]
        (is (= #{"a" "b"} (set (keys two))))))
    (testing "a session opened a moment before is not taken for a stale one"
      (is (= #{"a" "b"} (set (keys (-> {}
                                       (roster/opened "a" claude-info "2025-06-18" 0)
                                       (roster/opened "b" claude-info "2025-06-18" 10)))))))
    (testing "a client's check that never listened gives way to the agent a while later"
      (is (= ["real"] (keys (-> {}
                                (roster/opened "check" claude-info "2025-06-18" 0)
                                (roster/opened "real" claude-info "2025-06-18" (* 6 second-ms)))))))
    (testing "another client's session stays"
      (is (= #{"old" "other"} (set (keys (roster/opened quit "other" {"name" "opencode"} "2025-06-18" (* 3 second-ms)))))))))

(deftest agents-with-one-name-are-numbered
  (let [twins (-> {}
                  (roster/opened "b" claude-info "2025-06-18" 5)
                  (roster/opened "a" claude-info "2025-06-18" 1)
                  (roster/opened "c" {"name" "opencode"} "2025-06-18" 3)
                  (roster/listening "a" 6)
                  (roster/listening "b" 6)
                  (roster/listening "c" 6))]
    (is (= [["a" "Claude Code"] ["c" "opencode"] ["b" "Claude Code 2"]]
           (map (juxt :session :name) (roster/present-agents twins 10))))))

(deftest a-day-of-silence-forgets-a-session
  (let [day (* 24 60 minute)
        sessions (-> {}
                     (roster/opened "quiet" claude-info "2025-06-18" 0)
                     (roster/opened "listening" {"name" "opencode"} "2025-06-18" 0)
                     (roster/listening "listening" 0))]
    (is (= #{"quiet" "listening"} (set (keys (roster/forgotten sessions day)))))
    (is (= #{"listening"} (set (keys (roster/forgotten sessions (inc day))))))))
