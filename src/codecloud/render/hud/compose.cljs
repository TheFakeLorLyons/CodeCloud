(ns codecloud.render.hud.compose
  "A box to type a message in, which grows with it. Enter sends,
  Shift+Enter starts a line, and Escape leaves the box."
  (:require [clojure.string :as string]
            [codecloud.render.dom :as dom]
            [codecloud.render.icons :as icons]
            [codecloud.render.typing :as typing]))

(defn input
  "The text area of the box in `root`."
  ^js [^js root]
  (dom/find-in root ".compose-input"))

(defn settle!
  "After the text or the buttons changed. Those of the class .needs-text
  wait until something is typed."
  [^js root]
  (let [tallest-pixels 150
        text-area (input root)]
    (dom/fit-height! text-area tallest-pixels)
    (doseq [^js button (array-seq (.querySelectorAll root ".needs-text"))]
      (set! (.-disabled button) (string/blank? (.-value text-area))))))

(defn set-text! [^js root text]
  (set! (.-value (input root)) text)
  (settle! root))

(defn- box-of ^js [^js event]
  (.closest (.-currentTarget event) ".compose"))

(defn submit!
  "On an event in the box. `send!` takes what is typed and returns whether
  that empties the box."
  [send! event]
  (let [root (box-of event)
        text (string/trim (.-value (input root)))]
    (when (and (seq text) (send! text))
      (set-text! root ""))))

(defn- on-key-down!
  "Keeps Enter and Escape from the cloud and VS Code."
  [send! ^js event]
  (let [answered! (fn []
                    (.preventDefault event)
                    (.stopPropagation event))]
    (cond
      (typing/composing-key? event) nil

      (and (= "Enter" (.-key event)) (not (.-shiftKey event)))
      (do (answered!)
          (submit! send! event))

      (= "Escape" (.-key event))
      (do (answered!)
          (.blur (.-currentTarget event))))))

(defn box
  "`send!` is as in `submit!`. `beside` goes in the box, after the button
  that sends when `send-title` names one, and `below` under it."
  [{:keys [label placeholder send! send-title beside below]}]
  [:div.compose
   [:div.compose-box
    [:textarea.compose-input {:rows "1" :aria-label label :placeholder placeholder :spellcheck "true"
                              :on-input #(settle! (box-of %))
                              :on-keydown #(on-key-down! send! %)}]
    (when send-title
      (icons/button send-title icons/send
                    (fn [event]
                      (submit! send! event)
                      (.focus (input (box-of event))))
                    {:class "compose-send needs-text" :disabled true}))
    beside]
   below])
