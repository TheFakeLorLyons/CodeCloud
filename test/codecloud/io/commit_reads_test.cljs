(ns codecloud.io.commit-reads-test
  (:require [cljs.test :refer [async deftest is]]
            [codecloud.io.commit-reads :as commit-reads]
            [codecloud.io.task :as task]))

(defn- repository
  "Reads of the commits in `unreadable` fail, and one of \"malformed\"
  throws at once. `log` keeps what happened, and `under-way` counts reads."
  [unreadable]
  (let [log (atom [])
        under-way (atom 0)
        remembered (atom {})]
    {:log log
     :under-way under-way
     :actions {:at-hand #(get @remembered %)
               :read! (fn [sha]
                        (swap! log conj [:read sha])
                        (when (= "malformed" sha) (throw (js/Error. "malformed")))
                        (swap! under-way inc)
                        (task/then (task/pause 5)
                                   (fn [_]
                                     (swap! under-way dec)
                                     (when (contains? unreadable sha) (throw (js/Error. "gone")))
                                     (swap! remembered assoc sha {:id sha})
                                     {:id sha})))
               :show! (fn [{:keys [id]}] (swap! log conj [:show id]))
               :failed! (fn [sha _error] (swap! log conj [:failed sha]))}}))

(defn- all-read [under-way]
  (task/then (task/next-turn) (fn [_] (when (pos? @under-way) (all-read under-way)))))

(defn- check-log
  "Each round of choices is made once the reads of the one before it end."
  [done unreadable rounds expected why]
  (let [{:keys [log under-way actions]} (repository unreadable)
        reads (commit-reads/create)]
    (-> (reduce (fn [before choices]
                  (task/then before (fn [_]
                                      (run! #(commit-reads/choose! reads actions %) choices)
                                      (all-read under-way))))
                (task/resolved nil)
                rounds)
        (task/then (fn [_]
                     (is (= expected @log) why)
                     (done))))))

(deftest only-the-latest-choice-is-read-and-shown
  (async done
    (check-log done #{}
               [[{:snapshot-id "c1"} {:snapshot-id "c2"} {:snapshot-id "c3"} {:snapshot-id "c4"}]]
               [[:read "c1"] [:read "c4"] [:show "c4"]]
               "the first was being read, and the two after it never are")))

(deftest the-next-commit-is-read-ahead
  (async done
    (check-log done #{}
               [[{:snapshot-id "c1" :next-id "c2"}] [{:snapshot-id "c2" :next-id "c3"}]]
               [[:read "c1"] [:show "c1"] [:read "c2"] [:show "c2"] [:read "c3"]]
               "c2 shows without another read")))

(deftest a-commit-already-read-shows-at-once
  (async done
    (check-log done #{}
               [[{:snapshot-id "c1"}] [{:snapshot-id "c2"} {:snapshot-id "c1"}]]
               [[:read "c1"] [:show "c1"] [:read "c2"] [:show "c1"]]
               "without waiting for the read that began before it")))

(deftest a-commit-that-cannot-be-read-is-reported-once
  (async done
    (check-log done #{"c1" "c3"}
               [[{:snapshot-id "c1"}] [{:snapshot-id "c2" :next-id "c3"}]]
               [[:read "c1"] [:failed "c1"] [:read "c2"] [:show "c2"] [:read "c3"]]
               "reading ahead fails quietly")))

(deftest a-read-that-throws-leaves-the-others-readable
  (async done
    (check-log done #{}
               [[{:snapshot-id "malformed"}] [{:snapshot-id "c2"}]]
               [[:read "malformed"] [:failed "malformed"] [:read "c2"] [:show "c2"]]
               "and is reported")))
