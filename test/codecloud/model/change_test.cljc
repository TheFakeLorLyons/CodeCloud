(ns codecloud.model.change-test
  (:require [clojure.string :as string]
            [clojure.test :refer [deftest is testing]]
            [codecloud.model.change :as change]))

(def ^:private save-text
  (string/join "\n" ["(ns app.save)" "" "(defn write! [file]" "  (spit file 1))" "" "(defn save! [file]"
                     "  (do (write! file) true))" "" "(def limit 3)" "" "(defn close! [] nil)"]))

(def ^:private texts
  {"save.clj" save-text "notes.md" "Teh first line.\nA last line."})

(defn- entry [file old-words new-words]
  {:file file :old old-words :new new-words})

(defn- made [texts proposed]
  (change/bring texts proposed :new))

(defn- applied [text edits]
  (reduce (fn [current {:keys [start from to]}]
            (is (= from (subs current start (+ start (count from)))))
            (str (subs current 0 start) to (subs current (+ start (count from)))))
          text
          (reverse edits)))

(deftest a-change-quotes-words-found-once
  (let [made-with (fn [& words] (get-in (made texts [(apply entry "save.clj" words)]) [:texts "save.clj"]))
        problem-of (fn [& words] (:problem (made texts [(apply entry words)])))]
    (is (= (string/replace save-text "(do (write! file) true)" "(write! file)")
           (made-with "(do (write! file) true)" "(write! file)"))
        "even when the new words are part of the old")
    (is (= (string/replace save-text "(def limit 3)" "(def limit 3)\n(def most 9)")
           (made-with "(def limit 3)" "(def limit 3)\n(def most 9)"))
        "or the old part of the new")
    (is (= "“(defn” is in save.clj 3 times, so it isn't clear which one is meant." (problem-of "save.clj" "(defn" "(fn")))
    (is (= "“gone” isn't in save.clj." (problem-of "save.clj" "gone" "here")))
    (is (= "“(defn gone []…” isn't in save.clj." (problem-of "save.clj" "\n  (defn gone []\n    1)" "")))
    (is (= "other.clj isn't there." (problem-of "other.clj" "a" "b")))
    (is (= "Two parts of this change overlap in save.clj."
           (:problem (made texts [(entry "save.clj" "(def limit 3)" "") (entry "save.clj" "limit" "most")]))))))

(deftest a-change-has-two-sides
  (doseq [[old-words new-words] [["(do (write! file) true)" "(write! file)"]
                                 ["(def limit 3)" "(def limit 3)\n(def most 9)"]
                                 ["(defn close! [] nil)" "(defn close! [] :closed)"]]
          :let [proposed [(entry "save.clj" old-words new-words)]
                {after :texts :keys [was-made?]} (made texts proposed)]]
    (is (false? was-made?))
    (is (= [[] true] ((juxt :edits :was-made?) (made after proposed))) "one that is in the file already is known")
    (is (= [texts true] ((juxt :texts :was-made?) (change/bring after proposed :old))) "and goes back by its words")
    (is (= [[] false] ((juxt :edits :was-made?) (change/bring texts proposed :old))))
    (is (= [:old :new] (map #(change/side-now % (first proposed)) [texts after])))
    (testing "and what went back comes again"
      (is (= after (:texts (change/take-back texts (:spots (change/bring after proposed :old)) false))))))
  (is (= "“Teh” isn't in a.md." (:problem (change/bring {"a.md" "The end. The end."} [(entry "a.md" "Teh" "The")] :old)))
      "unless they are there more than once"))

(deftest a-change-is-made-in-every-place-or-in-none
  (let [proposed [(entry "save.clj" "(def limit 3)" "(def limit 30)") (entry "notes.md" "Teh" "The")
                  (entry "save.clj" "write! [file]" "write-all! [file]")]
        {:keys [edits spots] after :texts} (made texts proposed)]
    (is (= [["notes.md" 0] ["save.clj" 21] ["save.clj" 100]] (map (juxt :file :start) edits)))
    (is (= "The first line.\nA last line." (get after "notes.md")))
    (doseq [[file text] texts]
      (is (= (get after file) (applied text (filter #(= file (:file %)) edits)))))
    (doseq [{:keys [file start now]} spots]
      (is (= now (subs (get after file) start (+ start (count now)))) "each spot is where its new words are"))
    (is (:problem (made texts (conj proposed (entry "notes.md" "gone" "here")))))))

(defn- undone [texts spots typed?]
  (let [{:keys [problem] before :texts} (change/take-back texts spots typed?)]
    (or problem before)))

(deftest a-change-is-undone-where-it-is-now
  (let [{:keys [spots] after :texts} (made texts [(entry "save.clj" "(do (write! file) true)" "(write! file)")])
        changed-by (fn [old-words new-words] (update after "save.clj" string/replace old-words new-words))]
    (is (= texts (undone after spots false)))
    (testing "after lines were added above"
      (is (= (update texts "save.clj" string/replace "(ns app.save)" "(ns app.save)\n;; Saving\n")
             (undone (changed-by "(ns app.save)" "(ns app.save)\n;; Saving\n") spots false))))
    (testing "after its neighbor on one side changed"
      (is (= (update texts "save.clj" string/replace "save! [file]" "save! [file] ;")
             (undone (changed-by "save! [file]" "save! [file] ;") spots false))))
    (testing "with what was typed in it, when that is the person's own"
      (let [typed (changed-by "  (write! file)" "  (or (write! file)\n      (throw 1))")]
        (is (= "The code there has changed since, in save.clj. Take it back in the editor." (undone typed spots false)))
        (is (= texts (undone typed spots true)))))))

(defn- typing
  "[texts spots] after each [old-words new-words] was typed in save.clj."
  [now spots & replacements]
  (reduce (fn [[now spots] [old-words new-words]]
            (let [text (get now "save.clj")
                  edit {:file "save.clj" :start (string/index-of text old-words) :from old-words :to new-words}]
              [(update now "save.clj" string/replace old-words new-words) (change/after-edit spots text edit)]))
          [now spots]
          replacements))

(deftest a-change-takes-in-what-is-typed-on-it
  (let [{:keys [spots] after :texts} (made texts [(entry "save.clj" "(do (write! file) true)" "(write! file)")])
        undone-after (fn [& replacements]
                       (let [[now spots] (apply typing after spots replacements)]
                         [(undone now spots false) (count spots)]))]
    (is (= [texts 1] (undone-after ["write! file))" "write! file 2))"])) "within it")
    (is (= [texts 1] (undone-after ["  (write! file)" "  (or (write! file)"] ["(or (write! file)" "(or (write! file) 1)"])) "at its ends")
    (is (= [(update texts "save.clj" string/replace "(def limit 3)" "(def limit 4)") 1]
           (undone-after ["(def limit 3)" "(def limit 4)"] ["write! file))" "write! it))"] ["(write! it)" ""]))
        "and not what was typed elsewhere")
    (is (= [texts 1] (undone-after ["write! file))\n\n(def limit 3)" "write! it))"])) "but what it reached into"))
  (testing "several typed over at once"
    (let [{:keys [spots] after :texts} (made texts [(entry "save.clj" "(spit file 1)" "(spit file 2)") (entry "save.clj" "limit 3" "limit 4")])
          [now spots] (typing after spots ["file 2))\n\n(defn save! [file]" "file 2)) ; Saved"])]
      (is (= 2 (count spots)))
      (is (= texts (undone now spots false)))
      (let [all-of-it (subs (get now "save.clj") (string/index-of (get now "save.clj") "(spit") (string/index-of (get now "save.clj") "(defn close"))
            [now spots] (typing now spots [all-of-it ""])]
        (is (= 1 (count spots)))
        (is (= texts (undone now spots false)))))))

(deftest the-nearest-of-several-is-undone
  (let [line "The same words on every line, over and over again.\n"
        before {"a.md" (str (string/join (repeat 5 line)) "Teh end.\n" (string/join (repeat 5 line)) "The end.\n")}
        {:keys [spots] after :texts} (made before [(entry "a.md" "Teh end." "The end.")])]
    (is (= before (undone after spots false)))))

(deftest a-change-at-the-ends-of-a-file-is-undone
  (doseq [[old-words new-words] [["(ns app.save)" ";; Saving\n(ns app.save)"] ["(defn close! [] nil)" ""] ["(defn close! [] nil)" "(def x 1)"]]
          :let [{:keys [spots] after :texts} (made texts [(entry "save.clj" old-words new-words)])]]
    (is (= texts (undone after spots false)) new-words)
    (is (= texts (undone after spots true)) new-words)))

(deftest a-change-undone-in-an-editor-is-noticed
  (let [{:keys [spots] after :texts} (made texts [(entry "save.clj" "(def limit 3)" "(def limit 3)\n(def most 9)")])]
    (is (change/undone? texts spots))
    (is (not (change/undone? after spots)))
    (is (not (change/undone? (update after "save.clj" string/replace "most 9" "most 10") spots)) "not when typed on")
    (is (not (change/undone? after (:spots (made after [(entry "save.clj" "(def limit 3)" "(def limit 3)\n(def most 9)")]))))
        "nor when it was there already")))

(deftest a-change-is-shown-by-its-two-sides
  (let [proposed [(entry "save.clj" "(def limit 3)" "(def limit 30)") (entry "notes.md" "Teh" "The")]
        {:keys [spots] after :texts} (made texts proposed)
        sides-of (fn [now spots & [side]] (update-vals (:files (change/sides now proposed spots (or side :new))) (juxt :before :after :made?)))
        pairs (fn [before after made?] (into {} (map (fn [file] [file [(get before file) (get after file) made?]])) (keys texts)))]
    (is (= (pairs texts after false) (sides-of texts nil)))
    (is (= (pairs texts after true) (sides-of after nil) (sides-of after spots)) "made, whether or not its spots are known")
    (let [typed (update after "save.clj" string/replace "limit 30" "limit 31")]
      (is (= (pairs texts typed true) (sides-of typed spots)) "with what was typed on it")
      (is (= "“(def limit 3)” isn't in save.clj." (:problem (change/sides typed proposed nil :new)))))
    (is (= {:files {}} (change/sides (assoc after "save.clj" "") proposed spots :new)) "and not at all once it is gone")
    (testing "in the files already"
      (let [typed #(update % "save.clj" string/replace "limit 3" "limit 4")
            kept (:spots (made after proposed))
            [_ kept-and-typed] (typing after kept ["limit 30" "limit 40"])
            {back :spots} (change/bring after proposed :old)]
        (is (= (pairs texts after true) (sides-of after kept)))
        (is (= (pairs texts (typed after) true) (sides-of (typed after) kept-and-typed)) "typing shows against the old words")
        (is (= (pairs texts after false) (sides-of texts back :old)) "and once it was put back")
        (is (= (pairs (typed texts) after false) (sides-of (typed texts) back :old)))))))
