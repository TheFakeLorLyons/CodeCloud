(ns codecloud.assistant.conversation-test
  (:require [clojure.string :as string]
            [clojure.test :refer [deftest is]]
            [codecloud.assistant.conversation :as conversation]))

(deftest a-question-goes-through-tools-to-an-answer
  (let [asked (conversation/asked (conversation/noted conversation/empty-conversation "Stopped.") "What uses clamp?")
        call {:id "call-a" :name "uses_of" :input {"name" "orchard.util/clamp"} :input-json "{}"}
        replied (conversation/replied asked {:text "Let me look." :tool-calls [call]})
        answered (conversation/tools-answered replied [{:id "call-a" :name "uses_of" :text "5 uses" :error? false}])]
    (is (nil? (:said asked)) "what was said of the last question goes")
    (is (= "Let me look." (:said answered)))
    (is (= [[:user 0] [:assistant 1] [:tool 0]]
           (map (juxt :role (comp count :tool-calls)) (:turns answered)))
        "the turns hold the question, the reply with its call, and the tool's answer")
    (is (= answered (conversation/replied answered {:text "" :tool-calls []})) "a reply that says nothing is no turn")
    (is (= [(:turns answered) "The key is refused."] ((juxt :turns :said) (conversation/noted answered "The key is refused.")))
        "the model isn't told what CodeCloud says of it")))

(deftest a-model-goes-on-only-in-its-own-conversation
  (let [begun (-> conversation/empty-conversation
                  (conversation/for-model "deepseek-flash")
                  (conversation/asked "What uses clamp?")
                  (conversation/replied {:text "Two pages." :tool-calls [] :reasoning "Look at its uses."}))]
    (is (= [nil "Look at its uses."] (map :reasoning (:turns begun))) "with the reasoning that has to go back")
    (is (= begun (conversation/for-model begun "deepseek-flash")))
    (is (= {:turns [] :said nil :model "test-chat"} (conversation/for-model begun "test-chat")))))

(deftest results-and-prompts
  (is (string/ends-with? (conversation/clipped-result (apply str (repeat (inc conversation/most-result-characters) "x")))
                         "[The result went on; ask for less to see the rest.]"))
  (is (= "short" (conversation/clipped-result "short")))
  (is (= [{:name "uses_of" :description "Every use" :schema {"type" "object"}}]
         (conversation/tool-definitions [{"name" "uses_of" "title" "Uses" "description" "Every use" "inputSchema" {"type" "object"}
                                          "annotations" {"readOnlyHint" true}}])))
  (let [prompt (conversation/system-prompt "Use cloud_overview first." "orchard" true)]
    (is (string/includes? prompt "called orchard"))
    (is (string/includes? prompt "Use cloud_overview first."))
    (is (string/includes? prompt "path:line"))
    (is (string/includes? prompt "tour_answer"))
    (is (string/includes? prompt "point_out")))
  (is (not (string/includes? (conversation/system-prompt "Use cloud_overview first." "orchard" false) "point_out"))
      "without pins offered, the prompt leaves point_out out"))
