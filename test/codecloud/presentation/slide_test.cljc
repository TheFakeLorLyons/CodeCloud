(ns codecloud.presentation.slide-test
  (:require [clojure.string :as string]
            [clojure.test :refer [deftest is testing]]
            [codecloud.model.change :as change]
            [codecloud.presentation.file-texts :as file-texts]
            [codecloud.presentation.slide :as slide]
            [codecloud.presentation.slide-code :as slide-code]))

(def ^:private save-text
  (string/join "\n" ["(ns app.save)" "" "(defn write! [file]" "  (spit file 1))" "" "(def limit 3)" "" "(defn save! [file]"
                     "  (write! file))"]))

(def ^:private snapshot
  {:id :working-tree
   :namespaces {"app.save" {:id "app.save" :name "app.save" :kind :namespace :namespace "app.save" :language :clojure
                            :files [{:path "src/app/save.clj" :language :clojure :content-key "k" :line-count 9}]
                            :definitions [{:name "write!" :path "src/app/save.clj" :line 3 :end-line 4}
                                          {:name "save!" :path "src/app/save.clj" :line 8 :end-line 9}]}}})

(def ^:private waiting-state
  {:working-snapshot snapshot :sources {} :buffers {}})

(def ^:private state
  (assoc waiting-state :sources {(file-texts/source-key snapshot "app.save") [{:path "src/app/save.clj" :text save-text}]}))

(defn- pages-of [shown-state slide-number pieces]
  (slide/pages shown-state slide-number pieces 80 0.5))

(defn- numbers-shown [shown-state code]
  (let [found (slide-code/pieces shown-state {:code [code]})]
    (map :number (:rows (first (pages-of shown-state 0 found))))))

(deftest a-slide-shows-the-parts-it-names
  (is (= [3 4 nil 8 9] (numbers-shown state {:file "src/app/save.clj" :show '[save! write!]})))
  (is (= (range 1 10) (numbers-shown state {:file "src/app/save.clj"})) "or the whole file")
  (is (= [3 4 5 6] (numbers-shown state {:file "src/app/save.clj" :show '[write!] :light ["limit"]}))
      "what is lit always shows")
  (testing "code that is in no file"
    (is (= [1 2] (numbers-shown state {:text "(+ 1\n   2)" :language :clojure}))))
  (testing "text typed but not saved"
    (is (= [2 3] (numbers-shown (assoc state :buffers {"src/app/save.clj" {:lines ["" "one" "two"]}})
                                {:file "src/app/save.clj" :show [[2 3]]})))))

(deftest lit-lines-are-marked
  (let [found (slide-code/pieces state {:code [{:file "src/app/save.clj" :light ["spit"]}]})]
    (is (= [4] (keep #(when (= :lit (:change %)) (:number %)) (:rows (first (pages-of state 0 found))))))))

(deftest a-slide-says-what-it-lacks
  (let [pieces-of (fn [shown-state code] (first (slide-code/pieces shown-state {:code [code]})))]
    (is (= {:waiting-for "app.save"} (pieces-of waiting-state {:file "src/app/save.clj"})))
    (is (= {:note "src/gone.clj isn't there."} (pieces-of state {:file "src/gone.clj"})))
    (is (= "gone! isn't in src/app/save.clj." (:note (pieces-of state {:file "src/app/save.clj" :show '[gone! save!]}))))
    (is (empty? (pages-of state 0 [(pieces-of state {:file "src/app/save.clj" :show '[gone!]})])))))

(def ^:private throwing
  {:title "Throw" :change [{:file "src/app/save.clj" :old "  (write! file))" :new "  (or (write! file)\n      (throw 1)))"}]})

(defn- lines-on
  "[[gutter text mark]] of the lines of the card's first page."
  [shown-state card]
  (mapv (fn [{:keys [number mark tokens change]}] [(or number mark) (apply str (map second tokens)) change])
        (:rows (first (pages-of shown-state 1 (slide-code/pieces shown-state card))))))

(deftest a-change-shows-in-red-and-green
  (let [around [[6 "(def limit 3)" nil] [7 "" nil] [8 "(defn save! [file]" nil]]
        proposed (conj around [9 "  (write! file))" :removed] ["+" "  (or (write! file)" :added] ["+" "      (throw 1)))" :added])]
    (is (= proposed (lines-on state throwing)) "with a few lines around it, when the card names no code")
    (is (= (into [[3 "(defn write! [file]" :lit] [4 "  (spit file 1))" nil] [5 "" nil]] proposed)
           (lines-on state (assoc throwing :code [{:file "src/app/save.clj" :show '[write!] :light ["defn write!"]}])))
        "or with what it names")
    (testing "declined, the code is as it was"
      (is (= (conj around [9 "  (write! file))" nil])
             (lines-on (assoc state :tour {:answers {"Throw" {:picked :reject}}}) throwing))))
    (testing "made, the new lines are marked in place"
      (let [after (string/replace save-text "  (write! file))" "  (or (write! file)\n      (throw 1)))")
            made (assoc state :buffers {"src/app/save.clj" {:lines (string/split-lines after)}})]
        (is (= (conj around [9 "  (or (write! file)" :added] [10 "      (throw 1)))" :added])
               (lines-on (assoc made :tour {:answers {"Throw" {:picked :accept}}}) throwing)))
        (is (= (conj around ["−" "  (write! file))" :removed] [9 "  (or (write! file)" :added] [10 "      (throw 1)))" :added])
               (lines-on made throwing))
            "below the old ones, while nothing is picked")
        (is (empty? (keep :gap-before (mapcat :rows (pages-of made 1 (slide-code/pieces made throwing)))))
            "with no seam beside them for what they replaced")
        (is (nil? (:note (first (slide-code/pieces made (assoc throwing :code [{:file "src/app/save.clj" :light ["  (write! file))"]}])))))
            "and the words it replaced aren't missed")))
    (testing "made, lines left out leave a seam"
      (let [dropping {:title "Drop" :change [{:file "src/app/save.clj" :old "(def limit 3)\n\n" :new ""}]}
            {:keys [texts spots]} (change/bring {"src/app/save.clj" save-text} (:change dropping) :new)
            reopened (assoc state :buffers (update-vals texts #(hash-map :lines (string/split-lines %)))
                            :tour {:answers {"Drop" {:picked :accept}}})
            made (assoc-in reopened [:tour :made] {"Drop" spots})]
        (is (= [{:note "It isn't clear any more where this change went."}] (slide-code/pieces reopened dropping))
            "or none, once nothing tells where they were")
        (is (= [[3 nil] [4 nil] [5 nil] [6 :removed] [7 nil]]
               (map (juxt :number :gap-before) (:rows (first (pages-of made 1 (slide-code/pieces made dropping)))))))))))

;; After a change is saved, the cloud reads the file again and knows the
;; definitions by their new names, while the tour has the old ones.

(defn- read-again [definitions text answer]
  (-> state
      (assoc-in [:working-snapshot :namespaces "app.save" :definitions] definitions)
      (assoc :buffers {"src/app/save.clj" {:lines (string/split-lines text)}}
             :tour {:answers {"Better" {:picked answer}}})))

(deftest a-definition-is-found-after-its-change-renamed-it
  (let [card {:title "Better"
              :code [{:file "src/app/save.clj" :show '[save!]}]
              :change [{:file "src/app/save.clj" :old "(defn save! [file]" :new "(defn keep-file! [file]"}]}
        renamed (read-again [{:name "write!" :path "src/app/save.clj" :line 3 :end-line 4}
                             {:name "keep-file!" :path "src/app/save.clj" :line 8 :end-line 9}]
                            (string/replace save-text "defn save!" "defn keep-file!")
                            :accept)]
    (is (= [nil] (map :note (slide-code/pieces renamed card))))
    (is (some #{[9 "  (write! file))" nil]} (lines-on renamed card)) "to its last line")))

(deftest a-definition-its-change-removed-is-not-missed
  (let [card {:title "Better"
              :code [{:file "src/app/save.clj" :show '[write!]}]
              :change [{:file "src/app/save.clj" :old "(defn write! [file]\n  (spit file 1))\n\n" :new ""}]}
        removed (read-again [{:name "save!" :path "src/app/save.clj" :line 5 :end-line 6}]
                            (string/replace save-text "(defn write! [file]\n  (spit file 1))\n\n" "")
                            :accept)
        spots (:spots (change/bring {"src/app/save.clj" (str save-text "\n")} (:change card) :new))]
    (is (= [nil] (map :note (slide-code/pieces (assoc-in removed [:tour :made "Better"] spots) card))))
    (is (= [nil "It isn't clear any more where this change went."] (map :note (slide-code/pieces removed card)))
        "nor in a tour opened again")))

(deftest a-change-that-does-not-fit-says-why
  (is (= [{:note "This change can't be made. “gone” isn't in src/app/save.clj." :misfit? true}]
         (slide-code/pieces state {:title "A" :change [{:file "src/app/save.clj" :old "gone" :new "here"}]})))
  (is (= [{:waiting-for "app.save"}] (slide-code/pieces waiting-state throwing))))

(deftest a-slide-is-read-without-a-view
  (let [change-to (fn [words] [{:file "src/app/save.clj" :old words :new "(def limit 4)"}])
        card {:title "A" :change (change-to "(def limit 5)")
              :options [:accept {:label "Twice" :change (change-to "write!")} {:label "Three" :change (change-to "(def limit 3)")}]}
        read-by-agent (partial slide-code/state-of snapshot {"src/app/save.clj" save-text})]
    (is (= ["This change can't be made. “(def limit 5)” isn't in src/app/save.clj."
            "This change can't be made. “write!” is in src/app/save.clj 2 times, so it isn't clear which one is meant."]
           (slide-code/misfits (read-by-agent {}) card))
        "in all that it offers")
    (is (nil? (slide-code/misfits (read-by-agent {:answers {"A" {:picked :reject}}}) card)) "until it is answered")
    (is (= [{:number 5 :change nil :text ""}
            {:number 6 :change :removed :text "(def limit 3)"}
            {:number nil :change :added :text "(def limit 4)"}]
           (take 3 (drop 2 (slide-code/lines-shown (first (slide-code/pieces (read-by-agent {}) {:title "A" :change (change-to "(def limit 3)")})))))))
    (is (= [3 4 nil 8 9] (map :number (slide-code/lines-shown (first (slide-code/pieces (read-by-agent {}) {:code [{:file "src/app/save.clj" :show '[save! write!]}]})))))
        "nil where lines are left out")))

(deftest an-agent-is-told-what-the-slide-notes
  (let [file "src/app/save.clj"
        misfit [{:file file :old "gone" :new "here"}]]
    (doseq [card [{:code [{:file file :show '[gone! save!]} {:file "src/gone.clj"} {:text "1"}]}
                  {:code [{:file file :light ["not there"]}] :change misfit}
                  {:code [{:file file :show ["(throw 1)"]}] :change (:change throwing)}
                  {:change [{:file "src/gone.clj" :old "a" :new "b"}]}]
            :let [card (assoc card :title "A")]]
      (is (= (keep :note (slide-code/pieces state card)) (slide-code/misfits state card))))
    (is (= 2 (count (slide-code/misfits state {:title "A" :code [{:file file :light ["not there"]}] :change misfit}))))))

(deftest a-file-the-cloud-leaves-out-shows-what-the-host-sent
  (let [outside (assoc state :buffers {"notes/a.qmd" {:lines ["Teh end."] :language :plain}} :dirty-paths #{"notes/a.qmd"})
        card {:title "A" :change [{:file "notes/a.qmd" :old "Teh" :new "The"}]}]
    (is (= [[1 "Teh end." :removed] ["+" "The end." :added]] (lines-on outside card)))
    (is (= {:prefix "notes/" :leaf "a.qmd" :dirty? true}
           (select-keys (:visual (first (pages-of outside 1 (slide-code/pieces outside card)))) [:prefix :leaf :dirty?])))))

(deftest a-change-to-many-files-shows-the-first-of-them
  (let [paths (map #(str "notes/" % ".txt") (range 14))
        everywhere (assoc state :buffers (into {} (map #(vector % {:lines ["Teh end."] :language :plain})) paths))
        card {:title "A" :change (for [path paths] {:file path :old "Teh" :new "The"})}
        shown (slide-code/pieces everywhere card)]
    (is (= (concat (take 12 paths) [nil]) (map :path shown)))
    (is (= "The change goes on in 2 more files." (:note (last shown))))
    (is (= "notes/13.txt" (:path (first (slide-code/pieces everywhere (assoc card :code [{:file "notes/13.txt"}])))))
        "and those it names")))

(deftest a-small-picture-shows-the-first-lines
  (let [pieces (slide-code/pieces state {:code [{:file "src/app/save.clj" :show '[write! save!]} {:text "1\n2\n3"}]})
        shown-in (fn [most-lines] (map :parts (slide/shortened pieces most-lines)))]
    (is (= [[[3 4] [8 9]] [[1 3]]] (shown-in 20)))
    (is (= [[[3 4] [8 8]] [[1 3]]] (shown-in 6)))
    (is (= [[[3 3]] [[1 1]]] (shown-in 2)))
    (is (= [[[6 9]]] (map :parts (slide/shortened (slide-code/pieces state (assoc throwing :code [{:file "src/app/save.clj"}])) 4)))
        "or those around its change")))

(deftest pages-share-a-width
  (let [found (slide-code/pieces state {:code [{:file "src/app/save.clj"} {:text (string/join (repeat 60 "x"))}]})]
    (is (apply = (map (comp :width :geometry :visual) (pages-of state 0 found))))))

(defn- geometry
  "Of a page in one column."
  [width height]
  {:width width :height height :column-width width})

(deftest code-is-scaled-to-fit
  (let [area {:left 100 :top 50 :width 600 :height 400}
        limits {:least 10 :most 30}
        fit (fn [geometries scroll] (slide/fitted geometries area limits scroll 1))]
    (testing "short code grows, up to a limit, in the middle of its half"
      (let [{:keys [pixels scroll most-scroll centers]} (fit [(geometry 10 4)] 0)
            nearest (fn [value] (Math/round (double value)))]
        (is (= [30 0 0] (map nearest [pixels scroll most-scroll])))
        (is (= [[400 250]] (map #(map nearest %) centers)))))
    (testing "a line is a whole number of the screen's pixels tall"
      (is (= 23.0 (double (:pixels (fit [(geometry 25.5 4)] 0)))))
      (is (= 23.5 (double (:pixels (slide/fitted [(geometry 25.5 4)] area limits 0 0.5))))))
    (testing "two pages stand one above the other"
      (let [{:keys [pixels centers]} (fit [(geometry 20 9.2) (geometry 20 9.2)] 0)]
        (is (= 20.0 (double pixels)))
        (is (apply < (map second centers)))))
    (testing "code too long to be readable scrolls no further than its end"
      (let [{:keys [pixels scroll most-scroll]} (fit [(geometry 50 100)] 9000)]
        (is (= 12.0 (double pixels)))
        (is (= 800.0 (double most-scroll) (double scroll)))))
    (testing "code typed in stays where it was, while there is room"
      (let [top-of (fn [limits lines] (double (:top (slide/fitted [(geometry 10 lines)] area limits 0 1))))
            held (merge limits (select-keys (fit [(geometry 10 4)] 0) [:left :top]))]
        (is (= [190.0 190.0] (map #(top-of held %) [4 5])))
        (is (= 175.0 (top-of limits 5)) "or it would move with every line")
        (is (= 60.0 (top-of held 13)) "and moves up once it would go below the board")))))

(deftest long-code-scrolls-to-the-caret
  (let [area {:left 100 :top 50 :width 600 :height 400}
        fitted {:pixels 10 :scroll 300 :most-scroll 800}
        scroll (fn [y] (double (slide/scroll-to-show fitted area y 2.5)))]
    (is (= 300.0 (scroll 200)) "not while there are lines around it")
    (is (= 275.0 (scroll 50)))
    (is (= 345.0 (scroll 470)))
    (is (= [0.0 800.0] (map scroll [-900 2000])) "nor past the code's ends")))
