(ns codecloud.model.uncommitted-test
  (:require [clojure.string :as string]
            [clojure.test :refer [deftest is testing]]
            [codecloud.model.change :as change]
            [codecloud.model.tour :as tour]
            [codecloud.model.tour-writing :as tour-writing]
            [codecloud.model.uncommitted :as uncommitted]))

(defn- text-of [& lines]
  (str (string/join "\n" lines) "\n"))

(def ^:private store-before
  (text-of "(ns app.store)" "" "(defn save! [file]" "  (write! file)" "  true)" "" "(defn load! [file]" "  (slurp file))" ""
           "(defn close! []" "  (write! nil)" "  true)"))

(def ^:private definitions
  [{:name "save!" :line 3 :end-line 5} {:name "load!" :line 7 :end-line 8} {:name "close!" :line 10 :end-line 12}])

(defn- file
  "One in src/app, whose text now has each [words others] replaced."
  [file-name before & replacements]
  {:path (str "src/app/" file-name) :base-text before :definitions definitions
   :text (reduce (fn [text [words others]] (string/replace text words others)) before replacements)})

(defn- titles [files]
  (map (juxt :kind :title) (uncommitted/cards files nil)))

(def ^:private slurping ["(slurp file)" "(slurp (str file))"])

(deftest each-definition-that-changed-has-a-card
  (let [changed (file "store.clj" store-before ["  true)\n\n(defn load" "  :saved)\n\n(defn load"] slurping ["(ns app.store)" "(ns app.store \"Files\")"])
        [top :as cards] (uncommitted/cards [changed] nil)]
    (is (= ["store.clj" "save! in store.clj" "load! in store.clj"] (map :title cards)))
    (is (= {:title "store.clj" :say "1 line added, 1 line removed."
            :change [{:file "src/app/store.clj" :old "(ns app.store)" :new "(ns app.store \"Files\")"}]}
           top)
        "as does the rest of the file")
    (is (= "1 line added, 1 line removed." (:say (last cards))))
    (is (= [] (uncommitted/cards [(file "store.clj" store-before)] nil))))
  (testing "one that was removed is named by its first line"
    (is (= [[nil "“(defn load! [file]” is gone from store.clj"]]
           (titles [(assoc (file "store.clj" store-before ["(defn load! [file]\n  (slurp file))\n\n" ""])
                           :definitions [{:name "save!" :line 3 :end-line 5} {:name "close!" :line 7 :end-line 9}])])))
    (is (= [[nil "save! in store.clj"]] (titles [(file "store.clj" store-before ["  (write! file)\n" ""])])) "lines within one by its name"))
  (testing "new ones that came together are on one"
    (let [added (assoc (file "store.clj" store-before ["(defn close!" "(def one 1)\n(def two 2)\n(def three 3)\n(def four 4)\n\n(defn close!"])
                       :definitions (map #(hash-map :name %1 :line %2) ["one" "two" "three" "four"] (iterate inc 10)))]
      (is (= [[nil "one, two, and 2 more in store.clj"]] (titles [added])))
      (is (= "5 lines added, in `one`, `two`, `three`, `four`." (:say (first (uncommitted/cards [added] nil))))))))

(deftest a-change-made-in-many-places-has-one-card
  (let [renamed ["write!" "put!"]
        files [(file "store.clj" store-before renamed) (file "cache.clj" store-before renamed slurping)]
        [_ everywhere :as cards] (uncommitted/cards files nil)]
    (is (= [[nil "load! in cache.clj"] [:everywhere "“write!” is now “put!”"]] (map (juxt :kind :title) cards)))
    (is (= 4 (count (:change everywhere))))
    (is (= "4 lines added, 4 lines removed, in 2 files: `src/app/cache.clj`, `src/app/store.clj`." (:say everywhere))))
  (testing "a definition's new name is, wherever it is used"
    (is (= [[:everywhere "“save!” is now “keep!”"]]
           (titles [(file "store.clj" store-before ["save!" "keep!"])
                    (file "use.clj" "(store/save! 1)\n" ["save!" "keep!"])
                    (file "tell.clj" "(tell [:app/save! store/save!])\n" ["save!" "keep!"])]))))
  (testing "but not one made only within a definition"
    (is (= [[nil "load! in store.clj"]] (titles [(file "store.clj" store-before ["file))" "path))"] ["load! [file]" "load! [path]"])]))))
  (testing "whole lines are the same too, and so are spaces"
    (let [logged ["  true)" "  (log 1)\n  true)"]
          indented [#"\n  \(" "\n    ("]]
      (is (= [[:everywhere "“(log 1)” is new"]] (titles [(file "store.clj" store-before logged)])))
      (is (= [[:layout "Only spaces and line breaks"]] (titles [(file "store.clj" store-before indented)]))))))

(deftest many-changes-have-larger-cards
  (let [changed-in (fn [folder-of file-count]
                     (for [number (range file-count)]
                       {:path (str (folder-of number) "/file" number ".clj") :base-text store-before :definitions definitions
                        ;; No two of them are the same.
                        :text (-> store-before
                                  (string/replace "(slurp file)" (str "(slurp file " number ")"))
                                  (string/replace "  (write! nil)" (str "  (close-it " number " now)")))}))
        by-definition (titles (changed-in (constantly "src") 12))
        by-file (titles (changed-in (constantly "src") 13))
        by-folder (titles (changed-in #(str "src/" (mod % 3)) 30))]
    (is (= [24 [nil "load! in file0.clj"]] [(count by-definition) (first by-definition)]))
    (is (= [13 [nil "src/file0.clj"]] [(count by-file) (first by-file)]))
    (is (= [[nil "src/0"] [nil "src/1"] [nil "src/2"]] by-folder))))

(deftest a-new-file-keeps-what-was-said-of-it
  (let [added (assoc (file "store.clj" "") :text store-before)
        explained (assoc (first (uncommitted/cards [added] nil)) :say "Files have a home of their own." :replies ["For now."])]
    (is (= [explained] (uncommitted/cards [(update added :text str "(more)\n")] [explained])))))

(deftest a-new-file-only-shows
  (is (= [{:title "store.clj is new" :kind :new :code [{:file "src/app/store.clj"}]}]
         (uncommitted/cards [(assoc (file "store.clj" "") :text store-before)] nil)))
  (is (= [{:title "store.clj" :say "12 lines removed."}] (uncommitted/cards [(assoc (file "store.clj" store-before) :text "")] nil))
      "as does what can't be quoted"))

(defn- after-rejecting [texts cards]
  (reduce (fn [texts {:keys [change title]}]
            (let [{:keys [problem was-made?] after :texts} (change/bring texts change :old)]
              (is (and was-made? (nil? problem)) title)
              (or after texts)))
          texts
          cards))

(deftest rejecting-every-card-gives-the-old-text
  (let [repeated (apply text-of (concat (repeat 6 "(is (= 1 (write! file)))") ["(end)"] (repeat 6 "(is (= 1 (write! file)))")))
        files [(file "store.clj" store-before ["write!" "put!"] slurping ["(ns app.store)" ";; Stores\n(ns app.store)"] ["  true)\n\n(defn load" "  :saved)\n\n(defn load"])
               (file "test.clj" repeated ["write!" "put!"] ["(end)" ""])
               (file "moved.clj" store-before ["(defn load! [file]\n  (slurp file))\n\n" ""] ["(ns app.store)\n" "(ns app.store)\n\n(defn load! [file]\n  (slurp file))\n"])]
        cards (uncommitted/cards files nil)
        before (into {} (map (juxt :path :base-text)) files)
        now (into {} (map (juxt :path :text)) files)]
    (is (= before (after-rejecting now cards)))
    (is (= before (after-rejecting now (reverse cards))) "in any order")
    (is (= (map :change cards)
           (map :change (:cards (:tour (tour/read-tour (tour-writing/new-tour "T" cards))))))
        "also once the tour was written")))

(deftest a-tour-asked-for-again-keeps-what-was-said
  (let [changed (file "store.clj" store-before slurping ["  true)\n\n(defn load" "  :saved)\n\n(defn load"])
        [saving loading] (uncommitted/cards [changed] nil)
        explained (assoc saving :title "Saving says so" :say "Callers ask for it." :replies ["Two do."])
        again (uncommitted/cards [(update changed :text string/replace "(str file)" "(str file 1)")]
                                 [explained (assoc loading :say "Old words." :replies ["Because."])])]
    (is (= explained (first again)) "all of it while the change is the same")
    (is (= (assoc loading :replies ["Because."]) (dissoc (assoc (second again) :change (:change loading)) :none))
        "and else what was talked about")))

(deftest titles-differ
  (let [same-name [{:path "a/core.clj" :base-text "(a)\n" :text "(b c)\n"} {:path "b/core.clj" :base-text "(d)\n" :text "(e f)\n"}]]
    (is (= ["core.clj" "core.clj (2)"] (map :title (uncommitted/cards same-name nil))))))

(deftest a-review-is-a-tour
  (let [files [(dissoc (file "store.clj" store-before) :text) (dissoc (file "gone.clj" "a\n") :text)]
        path "src/app/store.clj"
        {:keys [text cards earlier-cards]} (uncommitted/review files {path "(ns app.shop)\n"} nil)]
    (is (= [["store.clj"] nil] [(map :title cards) earlier-cards]))
    (is (= "Uncommitted changes" (:title (:tour (tour/read-tour text)))))
    (is (= (map :title cards) (map :title (:earlier-cards (uncommitted/review files {path "(ns app.b)\n"} text)))))
    (is (nil? (uncommitted/review files {path (string/replace store-before "\n" "\r\n")} nil)) "line endings are no change")))

(deftest files-that-are-gone-are-told-of-last
  (let [snapshot {:namespaces {} :gone-files ["src/old.clj" "src/older.clj" "tours/a.tour.edn"]}
        told (fn [& paths] (:cards (uncommitted/review (uncommitted/changed-files snapshot paths) {} nil)))]
    (is (= [{:kind :gone :title "2 files are gone"
             :say "`src/old.clj`, `src/older.clj`. A slide can't bring a file back, but `git checkout HEAD -- <file>` can."}]
           (told)))
    (is (= ["old.clj is gone"] (map :title (told "src/old.clj"))))
    (is (nil? (told "test")))))

(deftest a-change-is-quoted-by-its-place
  (let [changed (file "store.clj" store-before ["write!" "put!"] slurping ["(defn close! []\n" ""])
        news (fn [parts] (map (comp string/trim :new) (uncommitted/changes-at changed parts)))]
    (is (= ["(put! file)"] (news '[save!])))
    (is (= ["(slurp (str file)))"] (news [[8 8]])))
    (is (= ["(put! file)" "(put! nil)"] (news ["put!"])) "on every line with the words")
    (is (= ["(put! nil)"] (news ["defn close!"])) "or with those that were there")
    (is (= 3 (count (news nil))))
    (is (= [] (news ["nothing"])))))

(deftest changed-files-come-by-their-importance
  (let [page (fn [id importance & files] [id {:id id :importance importance :files files :definitions [{:name "go" :path (:path (first files)) :line 1}]}])
        snapshot {:namespaces (into {} [(page "low" 1 {:path "low.clj" :base-text "1"}) (page "same" 9 {:path "same.clj"})
                                        (page "high" 5 {:path "high.h" :base-text "2"} {:path "high.c" :base-text "3"})
                                        (page "tour" 9 {:path "a.tour.edn" :base-text ""}) (page "answers" 9 {:path "a.answers.edn" :base-text ""})])}]
    (is (= [["high.h" ["go"]] ["high.c" []] ["low.clj" ["go"]]]
           (map (juxt :path #(map :name (:definitions %))) (uncommitted/changed-files snapshot))))
    (is (= ["high.c" "low.clj"] (map :path (uncommitted/changed-files snapshot ["low.clj" "high.c" "high"])))
        "or only those asked for")))
