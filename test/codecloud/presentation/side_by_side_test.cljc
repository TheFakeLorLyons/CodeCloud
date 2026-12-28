(ns codecloud.presentation.side-by-side-test
  (:require [clojure.string :as string]
            [clojure.test :refer [deftest is testing]]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.side-by-side :as side-by-side]))

(def ^:private character-width 0.6)

(def ^:private edited-file
  "Line 2 is new code in place of old, line 3 changed, and line 5 is added."
  {:path "src/app/core.clj"
   :language :clojure
   :old "(ns app.core)\n(def unused 1)\n(def port 8080)\n(start)\n"
   :new "(ns app.core)\n;; Ports\n(def port 8081)\n(start)\n(stop)\n"})

(defn- text-of [{:keys [tokens]}]
  (apply str (map second tokens)))

(defn- drawn-columns
  "Each column's rows, as a page cuts them."
  [{:keys [geometry lines]}]
  (partition-all (:rows geometry) lines))

(deftest old-code-stands-to-the-left-of-new-code
  (let [{:keys [geometry] :as shown} (side-by-side/page [edited-file] :new 1 character-width)
        [old-column new-column :as columns] (drawn-columns shown)]
    (is (= 2 (:columns geometry) (count columns)))
    (is (= ["Last commit" "(ns app.core)" "(def unused 1)" "(def port 8080)" "(start)" ""] (map text-of old-column)))
    (is (= ["Now" "(ns app.core)" ";; Ports" "(def port 8081)" "(start)" "(stop)"] (map text-of new-column)))
    (testing "marks say what became of each line"
      (is (= [:committed :committed :removed :changed :committed :missing] (map :change old-column))
          "old code without a change has a mark of its own")
      (is (= [nil nil :added :changed nil :added] (map :change new-column)))
      (is (= [13 14] (:change-span (nth old-column 3)) (:change-span (nth new-column 3)))))
    (testing "each side has its own line numbers"
      (is (= [nil 1 2 3 4 nil] (map :number old-column)))
      (is (= [nil 1 2 3 4 5] (map :number new-column))))))

(deftest every-column-of-the-page-gets-its-old-code-beside-it
  (let [numbered (fn [word] (string/join "\n" (map #(str word " " %) (range 1 11))))
        columns (drawn-columns (side-by-side/page [{:path "notes.txt" :old (numbered "line")
                                                    :new (str (numbered "line") "\nline 11")}]
                                                  :new 2 character-width))]
    (is (= 4 (count columns)))
    (is (= ["Last commit" "Now" "Last commit" "Now"] (map (comp text-of first) columns)))
    (is (= ["line 1" "line 1" "line 7" "line 7"] (map (comp text-of second) columns))
        "a pair of columns holds the same stretch of the file")
    (is (apply = (map count columns)) "the last pair is as long as the others")))

(deftest a-line-that-wraps-leaves-both-sides-on-the-same-row
  (let [long-line (string/join " " (repeat 40 "word"))
        [old-column new-column] (drawn-columns (side-by-side/page [{:path "notes.txt"
                                                                    :old "short\nend"
                                                                    :new (str "short " long-line "\nend")}]
                                                                  :new 1 character-width))
        row-of-end (fn [column] (count (take-while #(not= "end" (text-of %)) column)))]
    (is (< 2 (row-of-end new-column)) "the new line takes more than one row")
    (is (= (row-of-end old-column) (row-of-end new-column)))))

(deftest a-line-now-is-found-in-its-new-column
  (let [numbered (string/join "\n" (map #(str "line " %) (range 1 11)))
        {:keys [geometry lines line-rows] :as shown} (side-by-side/page [{:path "notes.txt" :old numbered
                                                                          :new (str "first\n" numbered)}]
                                                                        :new 2 character-width)
        visual (assoc shown :files [{:path "notes.txt" :line-count 11}])]
    (is (= "first" (text-of (nth lines (get-in line-rows ["notes.txt" 0])))))
    (is (= "line 10" (text-of (nth lines (get-in line-rows ["notes.txt" 10])))))
    (let [[x] (page/line-point visual "notes.txt" 11)]
      (is (< (page/column-left geometry 3) x) "the last of four columns"))
    (is (= (page/line-point visual "notes.txt" 11) (page/line-point visual "notes.txt" 99))
        "a line past the end is the last one")
    (testing "and the line now by a point is found over either version"
      (doseq [line [1 6 7 11]
              :let [[x y] (page/line-point visual "notes.txt" line)
                    to-old-code (+ (:column-width geometry) page/column-gap)]]
        (is (= {:path "notes.txt" :line line} (page/line-beside visual [x y])))
        (is (= {:path "notes.txt" :line line} (page/line-beside visual [(- x to-old-code) y]))))
      (is (nil? (page/line-beside visual [(page/column-left geometry 1) (page/code-top geometry)])) "a heading"))))

(deftest a-page-of-an-earlier-commit-owns-its-old-column
  (let [{:keys [geometry lines line-rows] :as shown} (side-by-side/page [edited-file] :old 1 character-width)
        [old-column] (drawn-columns shown)
        path (:path edited-file)]
    (is (= "Then" (text-of (first old-column))))
    (is (= "(start)" (text-of (nth lines (get-in line-rows [path 3])))))
    (testing "its lines are found over either version"
      (doseq [line [1 4]
              :let [[x y] (page/line-point shown path line)
                    to-new-code (+ (:column-width geometry) page/column-gap)]]
        (is (< x (page/column-left geometry 1)))
        (is (= {:path path :line line} (page/line-beside shown [x y])))
        (is (= {:path path :line line} (page/line-beside shown [(+ x to-new-code) y])))))))

(deftest a-page-of-two-files-names-each-on-both-sides
  (let [header {:path "board.hpp" :language :cpp :old "int size;\n" :new "int size;\n"}
        {:keys [lines line-rows] :as shown} (side-by-side/page [header (assoc edited-file :path "board.clj")]
                                                               :new 1 character-width)
        [old-column new-column] (drawn-columns shown)]
    (is (= ["board.hpp" "board.clj"] (filter #{"board.hpp" "board.clj"} (map text-of old-column))
           (filter #{"board.hpp" "board.clj"} (map text-of new-column))))
    (is (= "(stop)" (text-of (nth lines (get-in line-rows ["board.clj" 4])))))))

(deftest a-file-emptied-or-new-has-one-side
  (let [emptied (side-by-side/page [{:path "a.txt" :old "gone\n" :new ""}] :new 1 character-width)]
    (is (= [[:committed :removed] [nil :missing]] (map #(map :change %) (drawn-columns emptied))))
    (is (vector? (page/line-point emptied "a.txt" 1)))))
