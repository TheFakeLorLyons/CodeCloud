(ns codecloud.tours-test
  "The tours in tours/ still match the code they show, and the guide beside
  them shows a tour that reads."
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.fixtures :as fixtures]
            [codecloud.languages :as languages]
            [codecloud.model.tour :as tour]
            [codecloud.presentation.file-texts :as file-texts]
            [codecloud.presentation.slide-code :as slide-code]))

(defn- state-showing
  "As the view has it once the files' text arrived."
  [paths]
  (let [texts (into {} (map (juxt identity fixtures/read-text)) paths)
        working (fixtures/build-snapshot (map (fn [[path text]] (languages/analyze-file path text {})) texts)
                                         {:id :working-tree :label "Working tree" :time 0})]
    {:working-snapshot working
     :sources (into {}
                    (map (fn [[namespace-id {:keys [files]}]]
                           [(file-texts/source-key working namespace-id)
                            (mapv (fn [{:keys [path]}] {:path path :text (texts path)}) files)]))
                    (:namespaces working))}))

(deftest every-tour-finds-its-code
  (doseq [[tour-file text] (fixtures/file-texts "tours")
          :when (tour/tour-path? tour-file)
          :let [{:keys [problems] {:keys [cards]} :tour} (tour/read-tour text)]]
    (testing tour-file
      (is (empty? problems))
      (is (seq cards))
      (let [state (state-showing (distinct (keep :file (mapcat :code cards))))]
        (doseq [{:keys [title] :as card} cards]
          (testing title
            (is (every? #(and (seq (:parts %)) (nil? (:note %))) (slide-code/pieces state card)))))))))

(deftest the-guides-example-reads
  (let [[_ example] (re-find #"```clojure\n([\s\S]*?)```" (fixtures/read-text "tours/README.md"))
        {:keys [problems] {:keys [cards]} :tour} (tour/read-tour example)]
    (is (empty? problems))
    (is (= 2 (count cards)))))
