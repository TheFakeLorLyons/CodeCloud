(ns codecloud.io.commit-reads-test
  (:require [cljs.test :refer [async deftest is]]
            [codecloud.io.commit-reads :as commit-reads]
            [codecloud.io.task :as task]))

(defn- repository
  "Reads of the commits in `unreadable` fail, and one of \"malformed\"
  throws at once. `log` keeps what happened."
  [unreadable]
  (let [log (atom [])
        remembered (atom {})]
    {:log log
     :actions {:at-hand #(get @remembered %)
               :read! (fn [sha]
                        (swap! log conj [:read sha])
                        (when (= "malformed" sha) (throw (js/Error. "malformed")))
                        (task/then (task/pause 5)
                                   (fn [_]
                                     (when (contains? unreadable sha) (throw (js/Error. "gone")))
                                     (swap! remembered assoc sha {:id sha})
                                     {:id sha})))
               :show! (fn [{:keys [id]}] (swap! log conj [:show id]))
               :failed! (fn [sha _error] (swap! log conj [:failed sha]))}}))

(defn- checking
  "Runs `act!`, waits for the reads to end, and passes the log to `check!`."
  [done unreadable act! check!]
  (let [{:keys [log actions]} (repository unreadable)
        reads (commit-reads/create)
        reads-end 60]
    (act! #(commit-reads/choose! reads actions %))
    (-> (task/pause reads-end)
        (task/then (fn [_] (check! @log)))
        (task/then (fn [_] (done))))))

(deftest only-the-latest-choice-is-read-and-shown
  (async done
    (checking done #{}
              (fn [choose!]
                (doseq [sha ["c1" "c2" "c3" "c4"]]
                  (choose! {:snapshot-id sha})))
              (fn [log]
                (is (= [[:read "c1"] [:read "c4"] [:show "c4"]] log)
                    "the first was being read, and the two after it never are")))))

(deftest the-next-commit-is-read-ahead
  (async done
    (checking done #{}
              (fn [choose!]
                (choose! {:snapshot-id "c1" :next-id "c2"})
                (js/setTimeout #(choose! {:snapshot-id "c2" :next-id "c3"}) 30))
              (fn [log]
                (is (= [[:read "c1"] [:show "c1"] [:read "c2"] [:show "c2"] [:read "c3"]] log)
                    "c2 shows without another read")))))

(deftest a-commit-already-read-shows-at-once
  (async done
    (checking done #{}
              (fn [choose!]
                (choose! {:snapshot-id "c1"})
                (js/setTimeout (fn []
                                 (choose! {:snapshot-id "c2"})
                                 (choose! {:snapshot-id "c1"}))
                               20))
              (fn [log]
                (is (= [[:read "c1"] [:show "c1"] [:read "c2"] [:show "c1"]] log)
                    "without waiting for the read that began before it")))))

(deftest a-commit-that-cannot-be-read-is-reported-once
  (async done
    (checking done #{"c1" "c3"}
              (fn [choose!]
                (choose! {:snapshot-id "c1"})
                (js/setTimeout #(choose! {:snapshot-id "c2" :next-id "c3"}) 20))
              (fn [log]
                (is (= [[:read "c1"] [:failed "c1"] [:read "c2"] [:show "c2"] [:read "c3"]] log)
                    "reading ahead fails quietly")))))

(deftest a-read-that-throws-leaves-the-others-readable
  (async done
    (checking done #{}
              (fn [choose!]
                (choose! {:snapshot-id "malformed"})
                (js/setTimeout #(choose! {:snapshot-id "c2"}) 20))
              (fn [log]
                (is (= [[:read "malformed"] [:failed "malformed"] [:read "c2"] [:show "c2"]] log))))))
