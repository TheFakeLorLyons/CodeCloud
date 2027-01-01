(ns harness-environments
  (:require [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.pixels :as pixels]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(defn- choose! [page environment-name]
  (p/do (.hover (.locator page ".sky-button"))
        (wait/until #(dom/visible? page ".sky-menu .sky-choice") 3000)
        (dom/click-text! page ".sky-menu .sky-choice" environment-name)
        (.move (.-mouse page) 640 600)))

(def edge
  "Where the cloud leaves the backdrop bare."
  {:x 10 :y 250 :width 160 :height 300})

(defn- backdrop-after-settling [page]
  (p/do (wait/pause 2000)
        (pixels/stats page edge)))

(defn- listing [page]
  (p/let [_ (.hover (.locator page ".sky-button"))
          shown (wait/until #(dom/visible? page ".sky-menu .sky-choice") 3000)
          names (dom/texts page ".sky-menu .sky-choice-name")
          chosen (dom/text page ".sky-menu .sky-choice.is-chosen .sky-choice-name")
          _ (.move (.-mouse page) 640 600)]
    (check! "resting on the sky button lists the environments" shown)
    (check! "the list holds Simple, Backrooms, and the Night Library"
            (every? (set names) ["Simple" "Backrooms" "Night Library"]) names)
    (check! "the environment shown is the one checked" (string/includes? (str chosen) "Night") chosen)))

(defn- simple [page]
  (p/let [_ (choose! page "Simple")
          mode (harness/state-becomes! page [:sky-mode] #(= :simple %))
          plain (backdrop-after-settling page)
          _ (harness/dispatch! page [:choose-simple-color "#2f5d62"])
          colored (harness/state-becomes! page [:simple-color] #(= "#2f5d62" %))
          _ (.hover (.locator page ".sky-button"))
          _ (wait/until #(dom/visible? page ".sky-menu .sky-color-default") 3000)
          _ (dom/click! page ".sky-menu .sky-color-default")
          uncolored (harness/state-becomes! page [:simple-color] nil?)
          _ (.move (.-mouse page) 640 600)]
    (check! "choosing Simple shows it" (= :simple mode) mode)
    (check! "Simple draws a plain gradient behind the cloud" (< (:spread plain) 0.006) plain)
    (check! "Simple takes a color of its own" (= "#2f5d62" colored) colored)
    (check! "and gives it back to the editor theme" (nil? uncolored) uncolored)))

(defn- rooms [page]
  (p/let [_ (choose! page "Backrooms")
          backrooms (harness/state-becomes! page [:sky-mode] #(= :backrooms %))
          office (backdrop-after-settling page)
          _ (choose! page "Night Library")
          library (harness/state-becomes! page [:sky-mode] #(= :night-library %))
          wood (backdrop-after-settling page)
          [office-red _ office-blue] (:mean office)
          [wood-red _ wood-blue] (:mean wood)]
    (check! "Backrooms draws its yellow offices around the cloud"
            (and (= :backrooms backrooms) (> (:luminance office) 0.2) (> office-red office-blue)) office)
    (check! "the Night Library draws its dark wood and red carpet"
            (and (= :night-library library) (< (:luminance wood) 0.1) (> wood-red wood-blue)) wood)))

(defn- by-key [page]
  (p/let [_ (.focus (.locator page ".sky-button"))
          _ (wait/until #(dom/visible? page ".sky-menu .sky-choice") 3000)
          _ (dom/press! page "Tab")
          _ (dom/press! page "Tab")
          wanted (dom/evaluate page "() => document.activeElement.querySelector('.sky-choice-name')?.textContent")
          _ (dom/press! page "Enter")
          chosen (wait/until #(p/let [shown (dom/text page ".sky-menu .sky-choice.is-chosen .sky-choice-name")]
                                (when (= wanted shown) shown))
                             5000)
          focused (dom/focused? page "sky-choice is-chosen")
          open (dom/visible? page ".sky-menu .sky-choice")
          _ (dom/evaluate page "() => document.activeElement.blur()")]
    (check! "an environment can be chosen by key" (and wanted chosen) [wanted chosen])
    (check! "which leaves the keyboard on it and the list open" (and focused open) {:focused focused :open open})))

(defn- described-spaces [chromium]
  (p/let [page (harness/open! chromium {:data "orchard" :sky "night" :spaces "demo"})
          _ (.hover (.locator page ".sky-button"))
          _ (wait/until #(dom/visible? page ".sky-menu .sky-choice") 3000)
          headings (dom/texts page ".sky-menu .sky-menu-heading")
          names (dom/texts page ".sky-menu .sky-choice-name")
          _ (dom/click-text! page ".sky-menu .sky-choice" "Greenhouse")
          mode (harness/state-becomes! page [:sky-mode] #(not= :night %))]
    (check! "spaces from settings join the list under their own heading"
            (and (some #(string/includes? % "Spaces from settings") headings) (some #{"Greenhouse"} names))
            {:headings headings :names names})
    (check! "a described space can be chosen" (not= :night mode) mode)
    (check! "that page threw no errors" (empty? (harness/errors page)) (harness/errors page))))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:data "orchard" :sky "night"})
           _ (harness/still! page)]
     (p/do (listing page)
           (simple page)
           (rooms page)
           (by-key page)
           (check! "the page threw no errors" (empty? (harness/errors page)) (harness/errors page))
           (harness/close! page)
           (described-spaces chromium)))))
