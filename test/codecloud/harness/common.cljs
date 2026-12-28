(ns codecloud.harness.common
  "What every part of the harness replies with."
  (:require [cljs.reader :as reader]
            [codecloud.render.dom :as dom]))

(defn query-parameter [parameter-name]
  (.get (js/URLSearchParams. (.-search js/location)) parameter-name))

(defn show-toast!
  "What VS Code would have done."
  [message]
  (let [^js toast (dom/element [:p {:style {:position "fixed" :left "50%" :bottom "96px"
                                            :transform "translateX(-50%)" :padding "8px 14px"
                                            :border-radius "12px" :background "rgba(20,30,50,0.85)"
                                            :color "white" :font "550 13px Recursive, sans-serif"
                                            :z-index "10"}}
                                message])]
    (.appendChild (.-body js/document) toast)
    (js/setTimeout #(.remove toast) 2600)))

(defn remembered [preference-key]
  (try
    (some-> (.getItem js/localStorage (str "codecloud:" (name preference-key))) reader/read-string)
    (catch :default _error nil)))

(defn later! [deliver! milliseconds reply]
  (js/setTimeout #(deliver! reply) milliseconds))

(defmulti answer!
  "Replies to one of the view's messages."
  (fn [_bundle message _deliver!] (:type message)))

(defmethod answer! :default [_bundle _message _deliver!]
  nil)
