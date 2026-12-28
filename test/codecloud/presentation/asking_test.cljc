(ns codecloud.presentation.asking-test
  (:require [clojure.test :refer [deftest is testing]]
            [codecloud.presentation.asking :as asking]))

(deftest asking-by-intent
  (let [offered {:host-intents #{:hover}}]
    (testing "a host that offers the intent is asked, and the question remembers what follows"
      (let [[state [effect-kind message]] (asking/asked offered :hover {:path "a.java"} [:then 1])]
        (is (= {1 [:then 1]} (:questions state)))
        (is (= 2 (:next-question-id state)))
        (is (= :send effect-kind))
        (is (= {:type :view/ask :id 1 :intent :hover :arguments {:path "a.java"}}
               (select-keys message [:type :id :intent :arguments])))))
    (testing "a host that does not offer it is not asked"
      (is (= [offered nil] (asking/asked offered :references {} [:then]))))
    (testing "an intent the protocol does not list is never asked"
      (is (thrown? #?(:clj AssertionError :cljs js/Error)
                   (asking/asked {:host-intents #{:weather}} :weather {} [:then]))))
    (testing "an answer completes its event and forgets the question"
      (let [[state _effect] (asking/asked offered :hover {} [:then 1])
            [answered event] (asking/answered state {:id 1 :value {:html "<p>x</p>"}})]
        (is (empty? (:questions answered)))
        (is (= [:then 1 {:html "<p>x</p>"}] event))
        (is (= [answered nil] (asking/answered answered {:id 1 :value nil})))))))
