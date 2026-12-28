(ns codecloud.model.snapshot-test
  "A cloud built from its last build is the one built from nothing."
  (:require [clojure.test :refer [deftest is]]
            [codecloud.fixtures :as fixtures]
            [codecloud.languages :as languages]
            [codecloud.model.config :as config]
            [codecloud.model.snapshot :as snapshot]))

(defn- facts-by-path [root]
  (into (sorted-map)
        (keep (fn [[path text]]
                (when (fixtures/source-path? config/default-config path)
                  (when-let [facts (languages/analyze-file path text {:parse-tree (fixtures/recorded-parse-tree (str root "/" path))})]
                    [path facts]))))
        (fixtures/file-texts root)))

(def ^:private edits
  "What an edit can do to a file's facts, as others see them."
  {:renamed (fn [facts] (update facts :definitions (partial mapv #(update % :name str "-renamed"))))
   :moved-down (fn [facts] (update facts :definitions (partial mapv #(update % :line inc))))
   :without-imports (fn [facts] (assoc facts :imports [] :requirements []))
   :ignored (fn [facts] (assoc facts :ignored? true))
   :gone (constantly nil)})

(defn- built [before facts-by-path]
  (snapshot/build before (filterv some? (vals facts-by-path)) {:id :working-tree :label "Working tree" :time 0}))

(deftest a-build-from-the-last-is-one-from-nothing
  (doseq [root [fixtures/polyglot-root fixtures/orchard-root "test/example/language-adapters/r" "test/example/language-adapters/shell"]
          :let [originals (facts-by-path root)]]
    ;; Each edit is made as the one before it is undone.
    (reduce (fn [before [path [edit-name edit]]]
              (let [facts (update originals path edit)
                    build (built before facts)]
                (is (= (:snapshot (built nil facts)) (:snapshot build)) (str root "/" path " " edit-name))
                build))
            (built nil originals)
            (map vector (mapcat #(repeat (count edits) %) (keys originals)) (cycle edits)))))

(deftest an-edit-leaves-the-other-pages-as-they-were
  (let [originals (facts-by-path fixtures/orchard-root)
        before (built nil originals)
        edited-path "src/orchard/core.clj"
        after (built before (update originals edited-path (:moved-down edits)))
        pages (get-in before [:snapshot :namespaces])
        changed (into #{} (keep (fn [[id page]] (when-not (identical? page (get pages id)) id))) (get-in after [:snapshot :namespaces]))]
    (is (= #{"orchard.core"} changed))))
