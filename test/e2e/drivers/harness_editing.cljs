(ns harness-editing
  (:require [clojure.string :as string]
            [codecloud.e2e.browser :as browser]
            [codecloud.e2e.check :as check :refer [check!]]
            [codecloud.e2e.dom :as dom]
            [codecloud.e2e.harness :as harness]
            [codecloud.e2e.wait :as wait]
            [promesa.core :as p]))

(def harvest-path "src/orchard/harvest.clj")

(def ^:private untouched-line
  "Line 4 of the harvest page before any typing."
  "  (util/round-to x))")

(defn- lines [page]
  (harness/state-at page [:buffers harvest-path :lines]))

(defn- line-becomes! [page index wanted?]
  (wait/until #(p/let [found (lines page)] (when (wanted? (get found index)) (get found index))) 5000))

(defn- keyboard [page] (.-keyboard page))

(defn- begin [page]
  (p/let [_ (harness/fly-to! page "orchard.harvest" "harvest")
          [x y] (harness/point-of page "orchard.harvest" harvest-path 4 6)
          _ (.click (.-mouse page) x y)
          path (harness/state-becomes! page [:editing :path] #(= harvest-path %))
          focused (wait/until #(dom/focused? page "edit-input") 5000)
          caret (harness/state-at page [:buffers harvest-path :caret])]
    (check! "a click into code edits its file" (= harvest-path path) path)
    (check! "the keys go to the code" focused)
    (check! "the caret lands on the line clicked" (= 4 (first caret)) caret)))

(defn- brackets [page]
  (p/let [_ (.press (keyboard page) "End")
          _ (.type (keyboard page) " (inc" #js {:delay 30})
          paired (line-becomes! page 4 #(string/ends-with? (str %) "(inc)"))
          _ (.type (keyboard page) ")" #js {:delay 30})
          _ (wait/pause 300)
          stepped (lines page)]
    (check! "an opening bracket brings its closer" (some? paired) paired)
    (check! "typing the closer where it stands steps over it" (string/ends-with? (get stepped 4) "(inc)") (get stepped 4))))

(defn- undone!
  "Undoes until line 4 reads as it did before the typing."
  [page]
  (wait/until (fn []
                (p/let [_ (.press (keyboard page) "Control+z")
                        _ (wait/pause 150)
                        found (lines page)]
                  (= untouched-line (get found 4))))
              6000 50))

(defn- undoing [page]
  (p/let [restored (undone! page)]
    (check! "undo takes the typing back" restored)))

(defn- wrapping [page]
  (p/let [comment-text (str " ; rounds to the nearest whole unit, since the harvest reports weights to buyers"
                            " who count in whole units")
          wrapped-column 110
          point-at #(harness/point-of page "orchard.harvest" harvest-path 4 %)
          _ (.press (keyboard page) "End")
          _ (.type (keyboard page) comment-text #js {:delay 5})
          typed (line-becomes! page 4 #(> (count %) wrapped-column))
          line-start (point-at 2)
          wrapped (wait/until #(p/let [found (point-at wrapped-column)]
                                 (when (and found (> (second found) (+ (second line-start) 2))) found))
                              5000)
          _ (when wrapped (.click (.-mouse page) (first wrapped) (second wrapped)))
          caret (harness/state-at page [:buffers harvest-path :caret])
          restored (undone! page)
          _ (.press (keyboard page) "End")]
    (check! "a line typed past a page's rows wraps onto the row below" (and typed (some? wrapped)) [line-start wrapped])
    (check! "a click on the row below places the caret along the same line"
            (and (= 4 (first caret)) (<= (js/Math.abs (- (second caret) wrapped-column)) 1)) caret)
    (check! "and undo takes the long line back" restored)))

(defn- indenting [page]
  (p/let [_ (.press (keyboard page) "ArrowUp")
          _ (.press (keyboard page) "End")
          _ (.press (keyboard page) "Enter")
          opened (line-becomes! page 4 #(= "  " %))
          _ (.press (keyboard page) "Control+z")
          _ (line-becomes! page 4 #(= "  (util/round-to x))" %))]
    (check! "Enter after a defn's arguments indents its body two spaces" (= "  " opened) (pr-str opened))))

(defn- saving [page]
  (p/let [_ (.type (keyboard page) " " #js {:delay 30})
          _ (.press (keyboard page) "Control+s")
          saved (wait/until #(p/let [types (harness/sent page)] (some #{:view/save} types)) 5000)]
    (check! "Ctrl+S asks the host to save the file" (some? saved))
    (.press (keyboard page) "Backspace")))

(defn- finding [page]
  (p/let [_ (.press (keyboard page) "Control+f")
          opened (harness/state-becomes! page [:find :open?] true?)
          _ (.fill (.locator page ".find-query") "round-to")
          boxes (wait/until #(p/let [[shown] (harness/find-boxes page)] (when (>= shown 3) shown)) 5000)
          counted (dom/text page ".find-count")
          _ (.press (keyboard page) "Escape")
          closed (harness/state-becomes! page [:find :open?] false?)]
    (check! "Ctrl+F opens find" (true? opened))
    (check! "every match in the file is marked" (= 3 boxes) boxes)
    (check! "the bar counts the matches" (string/includes? (str counted) "3") counted)
    (check! "Escape closes find before it stops editing" (false? closed))))

(defn- replacing [page]
  (p/let [_ (.press (keyboard page) "Control+h")
          replace-shown (harness/state-becomes! page [:find :replace?] true?)
          _ (.fill (.locator page ".find-query") "round-to")
          _ (.fill (.locator page ".find-replacement") "round-off")
          _ (.focus (.locator page ".find-replacement"))
          _ (.press (keyboard page) "Control+Alt+Enter")
          replaced (wait/until #(p/let [found (lines page)]
                                  (when (= 3 (count (filter (fn [line] (string/includes? line "round-off")) found))) found))
                               5000)
          _ (.press (keyboard page) "Escape")
          _ (wait/until #(p/let [found (lines page)
                                 _ (when (some (fn [line] (string/includes? line "round-off")) found)
                                     (p/do (.press (keyboard page) "Control+z") (wait/pause 100)))]
                           (not-any? (fn [line] (string/includes? line "round-off")) found))
                        8000 50)]
    (check! "Ctrl+H adds the replace row" (true? replace-shown))
    (check! "Ctrl+Alt+Enter replaces every match" (some? replaced))))

(defn- ending [page]
  (p/let [_ (.press (keyboard page) "Escape")
          editing (harness/state-becomes! page [:editing] nil?)]
    (check! "Escape stops editing" (nil? editing) editing)))

(defn- history-read-only [page]
  (p/let [_ (harness/dispatch! page [:step-history -1])
          _ (harness/state-becomes! page [:snapshot :id] #(not= :working-tree %))
          _ (harness/dispatch! page [:begin-editing {:namespace-id "orchard.harvest" :path harvest-path :position [4 2]}])
          notices (wait/until #(p/let [found (dom/texts page ".hud-notices .notice span")]
                                 (when (some (fn [notice] (string/includes? notice "read-only")) found) found))
                              5000)
          editing (harness/state-at page [:editing])]
    (check! "history refuses edits and says so" (and (some? notices) (nil? editing)) notices)
    (p/do (harness/dispatch! page [:step-history 99])
          (harness/state-becomes! page [:snapshot :id] #(= :working-tree %))
          (harness/dispatch! page [:dismiss-notice 0]))))

(defn- new-file [page]
  (p/let [_ (dom/evaluate page "() => { window.codecloudNewFileName = 'src/orchard/fresh.clj'; }")
          _ (dom/click! page ".new-file-button")
          arrived (harness/state-becomes! page [:visible-ids] #(some #{"orchard.fresh"} %) 10000)
          editing (harness/state-becomes! page [:editing :path] #(= "src/orchard/fresh.clj" %))
          text (harness/state-at page [:buffers "src/orchard/fresh.clj" :lines])]
    (check! "the toolbar's new file button makes a page for the file" (some #{"orchard.fresh"} arrived))
    (check! "and edits it at once" (= "src/orchard/fresh.clj" editing) editing)
    (check! "a new Clojure file starts with its ns form" (string/starts-with? (str (first text)) "(ns orchard.fresh") text)))

(check/run!
 (fn []
   (p/let [chromium (browser/launch!)
           page (harness/open! chromium {:data "orchard" :sky "night"})
           _ (harness/still! page)]
     (p/do (begin page)
           (brackets page)
           (undoing page)
           (wrapping page)
           (indenting page)
           (saving page)
           (finding page)
           (replacing page)
           (ending page)
           (history-read-only page)
           (new-file page)
           (check! "the page threw no errors" (empty? (harness/errors page)) (harness/errors page))))))
