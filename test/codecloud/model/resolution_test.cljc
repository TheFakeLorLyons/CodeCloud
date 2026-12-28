(ns codecloud.model.resolution-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.languages :as languages]
            [codecloud.model.resolution :as resolution]
            [codecloud.model.source :as source]))

(defn- facts-of
  "Only `importing-path` has an import."
  [paths importing-path import-entry]
  (for [path paths]
    {:path path
     :unit-id path
     :language (condp re-find path
                 #"\.py$" :python
                 #"\.(?:ts|tsx)$" :typescript
                 #"\.(?:js|jsx|mjs)$" :javascript
                 #"\.(?:css|scss|sass)$" :css
                 #"\.html$" :html
                 #"\.java$" :java
                 #"\.clj$" :clojure
                 :shell)
     :requirements []
     :imports (if (= path importing-path) [(assoc import-entry :line 1 :binds [])] [])}))

(defn- resolved-target
  "A path, or [:external specifier]."
  ([paths importing-path import-entry] (resolved-target paths importing-path import-entry []))
  ([paths importing-path import-entry manifest-facts]
   (let [resolved (resolution/resolve-imports languages/adapters (facts-of paths importing-path import-entry) manifest-facts)
         requirement (first (:requirements (first (filter #(= importing-path (:path %)) resolved))))]
     (if (:external? requirement) [:external (:target requirement)] (:target requirement)))))

(deftest an-unknown-resolver-fails-loudly
  (is (thrown-with-msg? #?(:clj Exception :cljs ExceptionInfo) #"No resolver named :nonsense"
                        (resolution/resolve-imports languages/adapters
                         (facts-of ["src/a.py" "src/b.py"] "src/a.py" {:specifier "b" :kind :import :resolver :nonsense})
                         []))))

(deftest joins-paths
  (is (= "a/c.js" (source/joined "a/b" "../c.js")))
  (is (= "a/b/c.js" (source/joined "a/b" "./c.js")))
  (is (= "c.js" (source/joined "" "c.js")))
  (is (nil? (source/joined "a" "../../c.js"))))

(deftest resolves-python-imports
  (let [paths ["src/eeg/__init__.py" "src/eeg/filters.py" "src/eeg/io/serial.py" "tools/run.py" "tools/util.py"]]
    (doseq [[importing specifier names expected]
            [["src/eeg/filters.py" ".io.serial" nil "src/eeg/io/serial.py"]
             ["src/eeg/io/serial.py" "..filters" nil "src/eeg/filters.py"]
             ["src/eeg/io/serial.py" ".." ["filters"] "src/eeg/filters.py"]
             ["tools/run.py" "eeg.filters" nil "src/eeg/filters.py"]
             ["tools/run.py" "eeg" ["bandpass"] "src/eeg/__init__.py"]
             ["tools/run.py" "util" nil "tools/util.py"]
             ["src/eeg/filters.py" "numpy" nil [:external "numpy"]]]]
      (is (= expected (resolved-target paths importing {:specifier specifier :names names :kind :import :resolver :python}))
          (str importing " imports " specifier))))
  (testing "a module inside a package does not import its neighbors by bare name"
    (is (= [:external "filters"]
           (resolved-target ["pkg/__init__.py" "pkg/filters.py" "pkg/main.py"] "pkg/main.py"
                            {:specifier "filters" :kind :import :resolver :python})))))

(deftest resolves-script-imports
  (let [paths ["web/app.js" "web/plot.js" "web/util.ts" "web/lib/index.ts" "web/style.css"
               "packages/charts/src/index.ts" "packages/charts/package.json" "src/shared/math.ts"]
        package (languages/analyze-file "packages/charts/package.json"
                                        "{\"name\": \"@demo/charts\", \"main\": \"src/index.ts\"}"
                                        {})
        config (languages/analyze-file "tsconfig.json"
                                       "{\"compilerOptions\": {\"baseUrl\": \".\", // aliases\n \"paths\": {\"@shared/*\": [\"src/shared/*\"],}}}"
                                       {})]
    (doseq [[specifier expected] [["./plot.js" "web/plot.js"]
                                  ["./plot" "web/plot.js"]
                                  ["./util.js" "web/util.ts"]
                                  ["./lib" "web/lib/index.ts"]
                                  ["./style.css" "web/style.css"]
                                  ["@demo/charts" "packages/charts/src/index.ts"]
                                  ["@shared/math" "src/shared/math.ts"]
                                  ["three" [:external "three"]]]]
      (is (= expected (resolved-target paths "web/app.js" {:specifier specifier :kind :import :resolver :javascript}
                                       [package config]))
          specifier))))

(deftest a-default-import-uses-what-the-script-calls-its-default
  (let [importing (fn [bind] {:path "play.js" :language :javascript
                              :imports [{:specifier "./level.js" :kind :import :resolver :javascript :binds [bind]}]})
        references (fn [bind]
                     (:resolved-references (first (resolution/resolve-imports languages/adapters
                                                   [(importing bind) {:path "level.js" :language :javascript :default-name "Level"}] []))))]
    (is (= {"level.js" {"Level" 3}} (references {:local "Floor" :name "default" :uses {nil 2 "generate" 1}})))
    (is (= {"level.js" {}} (references {:local "Floor" :name "default" :passed-on? true}))
        "one a file only passes on is not a use")))

(deftest resolves-style-sheets-pages-and-commands
  (testing "Sass partials and index files"
    (let [paths ["scss/app.scss" "scss/_mixins.scss" "scss/theme/_index.scss" "css/main.css" "css/base.css"]]
      (is (= "scss/_mixins.scss" (resolved-target paths "scss/app.scss" {:specifier "mixins" :kind :import :resolver :css})))
      (is (= "scss/theme/_index.scss" (resolved-target paths "scss/app.scss" {:specifier "theme" :kind :import :resolver :css})))
      (is (= "css/base.css" (resolved-target paths "css/main.css" {:specifier "base.css" :kind :import :resolver :css})))
      (is (= [:external "sass:math"] (resolved-target paths "scss/app.scss" {:specifier "sass:math" :kind :import :resolver :css})))))
  (testing "a page's root-relative address is found under the folders above it"
    (let [paths ["resources/public/index.html" "resources/public/js/main.js" "resources/public/docs/index.html"]]
      (is (= "resources/public/js/main.js"
             (resolved-target paths "resources/public/index.html" {:specifier "/js/main.js" :kind :script :resolver :html})))
      (is (= "resources/public/docs/index.html"
             (resolved-target paths "resources/public/index.html" {:specifier "docs/" :kind :link :resolver :html})))))
  (testing "commands run scripts by path, by module, and by namespace"
    (let [paths ["bin/run.sh" "bin/env.sh" "scripts/train.py" "src/eeg/stream.py"]]
      (is (= "bin/env.sh" (resolved-target paths "bin/run.sh" {:specifier "$DIR/env.sh" :kind :source :resolver :path})))
      (is (= "bin/env.sh" (resolved-target paths "bin/run.sh" {:specifier "$(dirname $0)/env.sh" :kind :source :resolver :path})))
      (is (= "scripts/train.py" (resolved-target paths "bin/run.sh" {:specifier "scripts/train.py" :kind :invoke :resolver :path})))
      (is (= "src/eeg/stream.py" (resolved-target paths "bin/run.sh" {:specifier "eeg.stream" :kind :invoke :resolver :python-module})))
      (is (= [:external "$HOME/x.sh"] (resolved-target paths "bin/run.sh" {:specifier "$HOME/x.sh" :kind :source :resolver :path}))))))

(deftest resolves-java-classes-from-clojure
  (let [paths ["src/app/core.clj" "src-java/app/Native.java" "test/Fixture.java"]]
    (is (= "src-java/app/Native.java"
           (resolved-target paths "src/app/core.clj" {:specifier "app.Native" :kind :interop :resolver :java-class})))
    (testing "an import that reaches nothing and asks to be dropped leaves no requirement"
      (is (nil? (resolved-target paths "src/app/core.clj"
                                 {:specifier "java.util.Date" :kind :interop :resolver :java-class :drop-unresolved? true}))))))

(defn- sharing-facts
  "An R file that defines `defined` and uses the names `used` counts."
  [path defined used more]
  (merge {:path path :unit-id path :language :r :requirements [] :imports []
          :definitions (mapv (fn [definition-name] {:name definition-name :kind :function :line 1}) defined)
          :identifier-counts used}
         more))

(defn- shared-uses
  "{[path target] {name uses}}."
  [& file-facts]
  (into {}
        (for [{:keys [path requirements]} (resolution/resolve-imports languages/adapters file-facts [])
              {:keys [target kind binds]} requirements
              :when (= :shared kind)]
          [[path target] (into {} (map (fn [{:keys [uses] local :local}] [local (get uses nil)])) binds)])))

(deftest files-of-a-scope-use-one-another's-names
  (testing "a name leads to the last file by path that defines it, and never to the file itself"
    (is (= {["a" "b"] {"roll" 2} ["a" "c"] {"carve" 1}}
           (shared-uses (sharing-facts "a" ["draw"] {"roll" 2 "carve" 1 "print" 4} {:shares-in [:game] :sees [:game]})
                        (sharing-facts "b" ["roll" "carve"] {} {:shares-in [:game] :sees [:game]})
                        (sharing-facts "c" ["carve"] {"carve" 1} {:shares-in [:game] :sees [:game]})))))
  (testing "a file sees the scopes it says, the nearest first, and gives its names only to its own"
    (is (= {["test" "helper"] {"roll" 1} ["test" "game"] {"carve" 1}}
           (shared-uses (sharing-facts "test" ["small"] {"roll" 1 "carve" 1} {:sees [:tests :game]})
                        (sharing-facts "helper" ["roll"] {} {:shares-in [:tests]})
                        (sharing-facts "game" ["roll" "carve"] {"small" 1} {:shares-in [:game] :sees [:game]})
                        (sharing-facts "other" ["roll"] {"carve" 1} {})))))
  (testing "a name an import brings is that import's"
    (is (= {}
           (shared-uses (sharing-facts "a" [] {"roll" 1}
                                       {:sees [:game] :imports [{:specifier "dice" :resolver :java-class :kind :import :line 1
                                                                 :binds [{:local "roll" :name "roll"}]}]})
                        (sharing-facts "b" ["roll"] {} {:shares-in [:game]}))))))

(deftest an-import-takes-names-from-a-scope
  (let [taking (fn [& names] {:specifier "game" :resolver :shared-names :kind :import :line 1 :scope :game :drop-unresolved? true
                              :binds (mapv (fn [taken] {:local taken :name taken :uses {nil 1}}) names)})
        targets (fn [file-import]
                  (let [[importing] (resolution/resolve-imports languages/adapters [(sharing-facts "a" [] {} {:imports [file-import]})
                                                                 (sharing-facts "b" ["roll"] {} {:shares-in [:game]})
                                                                 (sharing-facts "c" ["carve"] {} {:shares-in [:game]})]
                                                                [])]
                    (into {} (map (juxt :target #(mapv :name (:binds %)))) (:requirements importing))))]
    (is (= {"b" ["roll"] "c" ["carve"]} (targets (taking "roll" "carve" "missing"))))
    (is (= {} (targets (taking "missing"))))))
