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
  (p/let [_ (harness/lift-page! page "orchard.harvest" "harvest")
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

(defn- jump-from!
  "Zero-based. Resolves to the path the trail says it led to."
  [page path line column]
  (p/let [_ (harness/lift-page! page path path)
          point (harness/point-of page path path line column)
          _ (harness/click-holding! page point ["Control"])
          jumps (harness/state-becomes! page [:jump-trail :jumps] seq)
          _ (harness/still! page)]
    (get-in (last jumps) [:to :path])))

(defn- polyglot [chromium]
  (p/let [page (harness/open! chromium {:data "polyglot" :sky "night"})
          _ (harness/still! page)
          source (jump-from! page "native/cpp/main.cpp" 8 30)
          board (harness/screen-of page "native/cpp/Board.cpp")
          _ (harness/dispatch! page [:set-header-mode :hidden])
          folded (harness/state-becomes! page [:header-mode] #(= :hidden %))
          header-gone (wait/until #(p/let [found (harness/state-at page [:visible-ids])]
                                     (not-any? (fn [id] (string/ends-with? id "Board.hpp")) found))
                                  5000)
          _ (harness/dispatch! page [:set-header-mode :beside])
          header-back (wait/until #(p/let [found (harness/state-at page [:visible-ids])]
                                     (some (fn [id] (string/ends-with? id "Board.hpp")) found))
                                  5000)]
    (check! "in C++, Ctrl+click on a call flies to the source defining it"
            (and (= "native/cpp/Board.cpp" source) board (harness/near-center? board))
            [source board])
    (check! "the hidden header mode folds a header into its source" (and (= :hidden folded) header-gone))
    (check! "beside brings the header back as a page of its own" (some? header-back))
    (check! "the polyglot page threw no errors" (empty? (harness/errors page)) (harness/errors page))))

(defn- jumping-in
  "Zero-based."
  [chromium description {:keys [path line column expected]}]
  (p/let [page (harness/open! chromium {:data "polyglot" :sky "night"})
          _ (harness/still! page)
          defining (jump-from! page path line column)
          place (harness/screen-of page expected)]
    (check! description
            (and (= expected defining) place (harness/near-center? place))
            [defining place])
    (check! (str "the page of " path " threw no errors") (empty? (harness/errors page)) (harness/errors page))
    (harness/close! page)))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:data "orchard" :sky "night"})
           _ (harness/still! page)]
     (p/do (inspecting page)
           (jumping page)
           (check! "the page threw no errors" (empty? (harness/errors page)) (harness/errors page))
           (harness/close! page)
           ;; %||% is a name without a letter.
           (jumping-in chromium "in R, Ctrl+click on an operator flies to the file of the package defining it"
                       {:path "stats/R/report.R" :line 4 :column 26 :expected "stats/R/bands.R"})
           ;; The library passes Packet on from the module that defines it.
           (jumping-in chromium "in Rust, Ctrl+click on a method flies past the library to the file defining its type"
                       {:path "codec/src/main.rs" :line 12 :column 36 :expected "codec/src/packet/mod.rs"})
           ;; Recorder inherits line from a class it needs no import for.
           (jumping-in chromium "in Java, Ctrl+click on an inherited method flies to the class defining it"
                       {:path "recorder/src/eeg/recorder/Recorder.java" :line 13 :column 9 :expected "recorder/src/eeg/recorder/Sink.java"})
           (polyglot chromium)))))
