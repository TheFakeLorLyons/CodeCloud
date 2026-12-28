(ns codecloud.model.line-changes-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.model.line-changes :as line-changes]
            [codecloud.model.source :as source]))

(def ^:private committed
  ["(ns app.core)"
   ""
   "(defn greet [person]"
   "  (str \"hello \" person))"
   ""
   "(defn wave [] :wave)"])

(defn- kinds
  "With each step's old and new line indexes."
  [steps]
  (mapv (juxt :kind :old :new) steps))

(defn- new-kinds [steps]
  (into [] (keep #(when (:new %) (:kind %))) steps))

(deftest unchanged-text-has-no-changes
  (is (every? #(= :same (:kind %)) (line-changes/line-diff committed committed)))
  (is (= 6 (count (line-changes/line-diff committed committed))))
  (is (= {:changes 0 :changed-lines 0} (line-changes/change-counts committed committed)))
  (is (= [] (line-changes/line-diff [] [])))
  (is (= {:changes 0 :changed-lines 0}
         (line-changes/change-counts (source/split-lines "a\nb\n") (source/split-lines "a\nb")))))

(deftest an-edited-line-is-changed
  (let [retyped-name (assoc committed 2 "(defn greet [persona]")
        rewritten (assoc committed 2 "(println :xyzzy)")]
    (is (= [:same :same :changed :same :same :same] (new-kinds (line-changes/line-diff committed retyped-name))))
    (is (= [:changed 2 2] (nth (kinds (line-changes/line-diff committed retyped-name)) 2)))
    (testing "but one rewritten into something unlike it was removed, and its replacement added"
      (is (= [[:removed 2 nil] [:added nil 2]] (subvec (kinds (line-changes/line-diff committed rewritten)) 2 4))))
    (is (= {:changes 1 :changed-lines 1} (line-changes/change-counts committed retyped-name)))))

(deftest added-and-removed-lines
  (testing "a line with nothing in its place is added"
    (let [inserted (vec (concat (take 2 committed) ["(def answer 42)" ""] (drop 2 committed)))]
      (is (= [:same :same :added :added :same :same :same :same]
             (new-kinds (line-changes/line-diff committed inserted))))
      (is (= {:changes 1 :changed-lines 2} (line-changes/change-counts committed inserted)))))
  (testing "removed lines take no new line"
    (let [shortened (vec (take 3 committed))]
      (is (= [[:same 0 0] [:same 1 1] [:same 2 2] [:removed 3 nil] [:removed 4 nil] [:removed 5 nil]]
             (kinds (line-changes/line-diff committed shortened))))
      (is (= {:changes 1 :changed-lines 3} (line-changes/change-counts committed shortened)))))
  (testing "a new file is all added"
    (is (= [[:added nil 0] [:added nil 1]] (kinds (line-changes/line-diff [] ["a" "b"]))))
    (is (= {:changes 1 :changed-lines 2} (line-changes/change-counts [] ["a" "b"])))))

(deftest a-block-begins-where-it-reads-best
  (let [definition (fn [definition-name] [(str "(defn " definition-name " [x]") "  (trim x))" ""])
        file (fn [& names] (into ["(ns app)" ""] (mapcat definition) names))
        both-ways (fn [this-file that-file] [(line-changes/hunks this-file that-file) (line-changes/hunks that-file this-file)])]
    (testing "with a definition's first line, though its last ones are the same as those above it"
      (is (= [[{:old [8 8] :new [8 11]}] [{:old [8 11] :new [8 8]}]] (both-ways (file "a" "b" "d") (file "a" "b" "c" "d"))))
      (is (= [{:old [2 3] :new [2 3]} {:old [8 8] :new [8 11]}] (line-changes/hunks (file "a" "b" "d") (file "z" "b" "c" "d")))
          "with other changes in the file, too"))
    (testing "or as late as it can, without empty lines"
      (is (= [{:old [2 2] :new [2 3]}] (line-changes/hunks ["(a)" "(b)" "(c)"] ["(a)" "(b)" "(b)" "(c)"]))))))

(defn- rebuilt
  "The new lines, out of the old ones and what the hunks replace, or nil
  when two hunks touch."
  [old-lines new-lines]
  (let [hunks (line-changes/hunks old-lines new-lines)]
    (when (every? (fn [[above below]] (< (second (:old above)) (first (:old below)))) (partition 2 1 hunks))
      (loop [[{[old-from old-to] :old [new-from new-to] :new} & more] (conj hunks {:old [(count old-lines)] :new [(count new-lines)]})
             old-next 0
             lines []]
        (let [lines (into lines (subvec old-lines old-next old-from))]
          (if old-to
            (recur more old-to (into lines (subvec new-lines new-from new-to)))
            lines))))))

(deftest hunks-tell-one-version-from-the-other
  (let [most-lines 5
        files (mapcat identity (take (inc most-lines) (iterate (fn [files] (for [file files, line ["" "a"]] (conj file line))) [[]])))]
    (is (empty? (for [old-lines files, new-lines files
                      :when (not= new-lines (rebuilt old-lines new-lines))]
                  [old-lines new-lines]))
        "wherever its blocks could begin as well")))

(deftest each-edited-spot-is-one-change
  (testing "whether code was added, changed, or removed there, and however many lines it takes"
    (let [edited ["(ns app.core)"
                  "(def answer 42)"
                  "(def question :unknown)"
                  ""
                  "(defn greet [persona]"
                  "  (str \"hello \" person))"
                  ""]]
      (is (= {:changes 3 :changed-lines 4} (line-changes/change-counts committed edited)))))
  (testing "lines changed side by side are one change"
    (let [edited (assoc committed 2 "(defn greet [persona]" 3 "  (str \"hello \" persona))")]
      (is (= {:changes 1 :changed-lines 2} (line-changes/change-counts committed edited)))))
  (testing "code replaced by unlike code is one change"
    (is (= {:changes 1 :changed-lines 1}
           (line-changes/change-counts committed (assoc committed 5 "(println :xyzzy)")))))
  (testing "a line changed with others added around it is one change"
    (is (= {:changes 1 :changed-lines 3}
           (line-changes/change-counts committed (into (assoc committed 5 ";; Says goodbye.")
                                                       ["(defn wave [] :waves)" "(def waved? true)"]))))))

(deftest a-stretch-pairs-its-most-alike-lines
  (testing "lines added around an edited one leave it changed"
    (let [old-lines ["(defn total [items]" "  (reduce + items))"]
          new-lines ["(defn total [items]" "  ;; Sums the prices." "  (reduce + 0 items)" "  )"]]
      (is (= [[:same 0 0] [:added nil 1] [:changed 1 2] [:added nil 3]]
             (kinds (line-changes/line-diff old-lines new-lines))))))
  (testing "a removed line beside an edited one is removed, before what was added"
    (let [old-lines ["(ns app.core)" "(def unused 1)" "(def port 8080)" "(start)"]
          new-lines ["(ns app.core)" "(def port 8081)" "(def host \"localhost\")" "(start)"]]
      (is (= [[:same 0 0] [:removed 1 nil] [:changed 2 1] [:added nil 2] [:same 3 3]]
             (kinds (line-changes/line-diff old-lines new-lines))))))
  (testing "a stretch too large to compare line by line pairs its lines in order"
    (let [old-lines (mapv #(str "old line " %) (range 80))
          new-lines (into ["first new line"] (map #(str "new " %) (range 80)))
          steps (line-changes/line-diff old-lines new-lines)]
      (is (= 81 (count (filter :new steps))))
      (is (= [:changed 0 0] (first (kinds steps))))
      (is (= [:added nil 80] (peek (kinds steps)))))))

(deftest the-changed-characters-lie-between-what-both-share
  (is (= [[19 19] [19 20]] (line-changes/changed-spans "(defn greet [person]" "(defn greet [persona]")))
  (is (= [[5 8] [5 8]] (line-changes/changed-spans "(def port 8080)" "(def host 8080)"))
      "past the shared start and end")
  (is (= [[0 0] [0 2]] (line-changes/changed-spans "foo" "  foo")) "added indentation")
  (is (= [[0 3] [0 0]] (line-changes/changed-spans "abc" "")))
  (testing "a repeated character is shared once, not from both ends"
    (is (= [[2 2] [2 3]] (line-changes/changed-spans "aa" "aaa")))))

(deftest a-large-file-finds-its-few-changes
  (let [long-file (vec (for [form-number (range 4000)
                             line [(str "(def value-" form-number) "  :same)"]]
                         line))
        edited (-> long-file
                   (assoc 2 "(def value-1-near-the-top")
                   (assoc 7996 "(def value-3998-near-the-bottom"))
        changed (filter #(= :changed (:kind %)) (line-changes/line-diff long-file edited))]
    (is (= [2 7996] (map :new changed)))
    (is (= {:changes 2 :changed-lines 2} (line-changes/change-counts long-file edited)))))

(deftest changes-reach-the-pages-holding-the-files
  (let [snapshot {:namespaces {:app {:metrics {:lines 9} :files [{:path "a.clj"} {:path "b.clj"} {:path "c.clj"}]}
                               :other {:metrics {:lines 2} :files [{:path "d.clj"}]}}}
        decorated (line-changes/with-uncommitted-changes
                   snapshot
                   {"a.clj" {:changes 1 :changed-lines 2 :base-key "abc" :base-text "old"}
                    "c.clj" {:changes 3 :changed-lines 3 :base-key "new" :base-text ""}})]
    (is (= {:lines 9 :changes 4 :changed-lines 5} (get-in decorated [:namespaces :app :metrics])))
    (is (= [{:path "a.clj" :base-key "abc" :base-text "old"}
            {:path "b.clj"}
            {:path "c.clj" :base-key "new" :base-text ""}]
           (get-in decorated [:namespaces :app :files])))
    (is (= (get-in snapshot [:namespaces :other]) (get-in decorated [:namespaces :other])))))
