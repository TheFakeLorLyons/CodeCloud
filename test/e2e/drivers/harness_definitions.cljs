(ns harness-definitions
  (:require [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def harvest-path "src/orchard/harvest.clj")

(defn- inspecting [page]
  (p/let [_ (harness/fly-to! page "orchard.harvest" "harvest")
          [x y] (harness/point-of page "orchard.harvest" harvest-path 4 10)
          _ (.move (.-mouse page) x y)
          _ (.down (.-keyboard page) "Control")
          lit (wait/until #(p/let [found (harness/lit page)] (when (seq found) found)) 5000)
          previewed (wait/until #(p/let [found (dom/texts page ".hud-preview .preview-name")]
                                   (when (some (fn [entry] (string/includes? entry "round-to")) found) found))
                                5000)
          top-before (harness/state-at page [:preview :stack 0 :top])
          _ (.wheel (.-mouse page) 0 300)
          top-after (wait/until #(p/let [top (harness/state-at page [:preview :stack 0 :top])
                                         rows (harness/state-at page [:preview :stack 0 :rows])]
                                   (when (or (not= top top-before) (> rows 1)) [top rows]))
                                3000)
          _ (.up (.-keyboard page) "Control")
          closed (wait/until #(p/let [found (harness/state-at page [:preview :stack])] (empty? found)) 5000)]
    (check! "holding the inspect key lights the name under the pointer" (some? lit) lit)
    (check! "and previews its definition" (some? previewed) previewed)
    (check! "the wheel moves through the preview's file" (some? top-after) {:before top-before :after top-after})
    (check! "letting the key go closes the preview" closed)))

(defn- jumping [page]
  (p/let [point (harness/point-of page "orchard.harvest" harvest-path 4 10)
          _ (harness/click-holding! page point ["Control"])
          _ (wait/until #(harness/flying? page) 3000 50)
          _ (harness/still! page)
          util (harness/screen-of page "orchard.util")
          trail (wait/until #(dom/visible? page ".hud-title .trail-back") 5000)
          _ (.press (.-keyboard page) "Alt+ArrowLeft")
          _ (wait/until #(harness/flying? page) 3000 50)
          _ (harness/still! page)
          harvest (harness/screen-of page "orchard.harvest")]
    (check! "Ctrl+click flies to the definition's page" (and util (harness/near-center? util)) util)
    (check! "the jump leaves a step back under the cloud's name" trail)
    (check! "Alt+Left flies back to where the jump began" (and harvest (harness/near-center? harvest)) harvest)))

(defn- polyglot [chromium]
  (p/let [page (harness/open! chromium {:data "polyglot" :sky "night" :arrive "native/cpp/main.cpp:9"})
          _ (wait/until #(p/let [found (harness/screen-of page "native/cpp/main.cpp")] (some? found)) 10000)
          _ (wait/pause 2500)
          _ (harness/still! page)
          point (wait/until #(harness/point-of page "native/cpp/main.cpp" "native/cpp/main.cpp" 8 30) 10000)
          _ (harness/click-holding! page point ["Control"])
          board (wait/until #(p/let [found (harness/screen-of page "native/cpp/Board.cpp")]
                               (when (and found (< (js/Math.abs (- (first found) 640)) 640) (> (nth found 3) 60)) found))
                            15000)
          _ (harness/still! page)
          _ (harness/dispatch! page [:set-header-mode :hidden])
          folded (harness/state-becomes! page [:header-mode] #(= :hidden %))
          header-gone (wait/until #(p/let [found (harness/state-at page [:visible-ids])]
                                     (not-any? (fn [id] (string/ends-with? id "Board.hpp")) found))
                                  5000)
          _ (harness/dispatch! page [:set-header-mode :beside])
          header-back (wait/until #(p/let [found (harness/state-at page [:visible-ids])]
                                     (some (fn [id] (string/ends-with? id "Board.hpp")) found))
                                  5000)]
    (check! "in C++, Ctrl+click on a call flies to the source defining it" (some? board) board)
    (check! "the hidden header mode folds a header into its source" (and (= :hidden folded) header-gone))
    (check! "beside brings the header back as a page of its own" (some? header-back))
    (check! "the polyglot page threw no errors" (empty? (harness/errors page)) (harness/errors page))))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:data "orchard" :sky "night"})
           _ (harness/still! page)]
     (p/do (inspecting page)
           (jumping page)
           (check! "the page threw no errors" (empty? (harness/errors page)) (harness/errors page))
           (harness/close! page)
           (polyglot chromium)))))
