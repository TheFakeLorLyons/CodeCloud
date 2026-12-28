(ns codecloud.vscode.language-answers-test
  (:require ["path" :as path]
            [cljs.test :refer [deftest is testing]]
            [codecloud.vscode.language-answers :as language-answers]))

(defn- span [line column end-line end-column]
  #js {:start #js {:line line :character column} :end #js {:line end-line :character end-column}})

(defn- file-uri [file-path]
  #js {:scheme "file" :fsPath file-path})

(deftest symbols-become-definitions
  (let [kind-names {4 "Class" 5 "Method"}
        nested #js [#js {:name "Greeter" :kind 4 :range (span 2 0 9 1)
                         :children #js [#js {:name "greet" :kind 5 :range (span 6 4 8 5)}]}]
        flat #js [#js {:name "main" :kind 5 :location #js {:range (span 3 2 5 3)}}]]
    (testing "nested symbols flatten, with lines counted from one"
      (is (= [{:name "Greeter" :kind :class :line 3 :end-line 10}
              {:name "greet" :kind :method :line 7 :end-line 9}]
             (language-answers/symbols nested kind-names))))
    (testing "flat symbols carry their range in a location"
      (is (= [{:name "main" :kind :method :line 4 :end-line 6}] (language-answers/symbols flat kind-names))))))

(deftest tokens-unpack-relative-positions
  (let [legend #js {:tokenTypes #js ["class" "method"] :tokenModifiers #js ["declaration" "static"]}
        packed #js {:data (js/Uint32Array.from #js [1 4 7 0 1
                                                    0 10 5 1 3
                                                    2 2 7 0 0])}]
    (is (= [[1 4 7 :class [:declaration]]
            [1 14 5 :method [:declaration :static]]
            [3 2 7 :class []]]
           (language-answers/tokens legend packed)))))

(deftest hovers-join-as-markdown
  (is (= "Plain words\n\n---\n\n```java\nint size\n```\n\n---\n\n**Bold**"
         (language-answers/hover-markdown
          #js [#js {:contents #js ["Plain words" #js {:language "java" :value "int size"}]}
               #js {:contents #js [#js {:value "**Bold**"} "  "]}])))
  (is (nil? (language-answers/hover-markdown #js [#js {:contents #js [""]}]))))

(deftest locations-name-files-as-the-view-does
  (let [root (path/resolve "cloud")
        inside (path/join root "src" "app" "Greeter.java")
        outside (path/resolve "elsewhere" "Lib.java")]
    (is (= {:path "src/app/Greeter.java" :line 2 :column 13}
           (language-answers/location root #js {:uri (file-uri inside) :range (span 2 13 2 20)})))
    (testing "a location link points at the name it selects"
      (is (= {:path "src/app/Greeter.java" :line 4 :column 6}
             (language-answers/location root #js {:targetUri (file-uri inside)
                                                  :targetRange (span 2 0 9 1)
                                                  :targetSelectionRange (span 4 6 4 13)}))))
    (testing "a file outside the cloud keeps its full path"
      (is (= outside (:path (language-answers/location root #js {:uri (file-uri outside) :range (span 0 0 0 1)})))))
    (testing "a place inside a jar keeps the address that opens it"
      (let [address "jar:file:///home/m2/clojure.jar!/clojure/core.clj"
            in-jar #js {:scheme "jar" :path "/clojure/core.clj" :toString (constantly address)}]
        (is (= {:path "/clojure/core.clj" :uri address :line 7 :column 2}
               (language-answers/location root #js {:uri in-jar :range (span 7 2 7 9)})))))))
