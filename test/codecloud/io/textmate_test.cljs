(ns codecloud.io.textmate-test
  (:require ["fs" :as fs]
            ["os" :as os]
            ["path" :as path]
            [cljs.test :refer [async deftest is]]
            [codecloud.fixtures :as fixtures]
            [codecloud.io.textmate :as textmate]
            [codecloud.languages.scopes :as scopes]))

(def ^:private grammar
  {:scopeName "source.nimbus"
   :patterns [{:match "#.*$" :name "comment.line.number-sign.nimbus"}
              {:match "\"[^\"]*\"" :name "string.quoted.double.nimbus"}
              {:match "\\b\\d+\\b" :name "constant.numeric.nimbus"}
              {:match "\\b(cloud)\\s+(\\w+)" :captures {"1" {:name "keyword.other.nimbus"}
                                                        "2" {:name "entity.name.type.nimbus"}}}
              {:match "\\b(say|count|end)\\b" :name "keyword.control.nimbus"}]})

(deftest grammars-color-text-as-vs-code-does
  (async done
    (let [folder (fs/mkdtempSync (path/join (os/tmpdir) "codecloud-grammars-"))
          grammar-path (path/join folder "nimbus.tmLanguage.json")
          registry (textmate/registry (path/resolve "dist" "onig.wasm")
                                      #(when (= "source.nimbus" %) {:path grammar-path})
                                      (constantly []))]
      (fs/writeFileSync grammar-path (js/JSON.stringify (clj->js grammar)))
      (-> (js/Promise.all #js [(textmate/tokens registry "source.nimbus"
                                                "# hi\ncloud Greeting\n  say \"hello\"\n  count 3\nend"
                                                scopes/kind-of)
                               (-> (textmate/tokens registry "source.unknown" "text" scopes/kind-of)
                                   (.then (constantly :colored) (constantly :rejected)))])
          (.then (fn [results]
                   (let [[marks unknown] (array-seq results)]
                     (is (= [[0 0 4 :comment]
                             [1 0 5 :special] [1 6 8 :definition]
                             [2 2 3 :special] [2 6 7 :string]
                             [3 2 5 :special] [3 8 1 :number]
                             [4 0 3 :special]]
                            marks))
                     (is (= :rejected unknown) "a scope no grammar holds rejects"))))
          (.catch (fn [error] (is (nil? error))))
          (.finally (fn []
                      (fixtures/remove-folder! folder)
                      (done)))))))
