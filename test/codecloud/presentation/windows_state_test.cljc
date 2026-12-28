(ns codecloud.presentation.windows-state-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.walk :as walk]
            [codecloud.presentation.event-runs :as event-runs]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.scene :as scene]
            [codecloud.presentation.ui-state :as ui-state]
            [codecloud.presentation.windows-state :as windows-state]))

(defn- sent [effects message-type]
  (filter #(= message-type (get-in % [1 :type])) effects))

(defn- after [state & events]
  (:state (event-runs/handle-all state events)))

(defn- in-doubles
  "So 120 equals 120.0 on the JVM too."
  [places]
  (walk/postwalk #(if (number? %) (double %) %) places))

(deftest windows-know-their-files-and-addresses
  (is (= :markdown (windows-state/file-kind "docs/Guide.MD")))
  (is (= :html (windows-state/file-kind "site\\index.htm")))
  (is (= :pdf (windows-state/file-kind "paper.pdf")))
  (is (= :image (windows-state/file-kind "pictures/plot.svg")))
  (is (nil? (windows-state/file-kind "src/core.clj")))
  (is (nil? (windows-state/file-kind ".md")) "a name that is all extension names no kind")
  (is (= "http://localhost:1971" (windows-state/web-address "localhost:1971")))
  (is (= "http://localhost:1971" (windows-state/web-address " 1971 ")) "a port alone is this computer's")
  (is (= "http://localhost:8888/lab" (windows-state/web-address ":8888/lab")))
  (is (nil? (windows-state/web-address "70000")) "past the last port is no address")
  (is (= "https://clojure.org/guides" (windows-state/web-address " https://clojure.org/guides ")))
  (is (nil? (windows-state/web-address "not a page")))
  (is (= "localhost:1971/notebook" (windows-state/window-title {:kind :web :source "HTTP://localhost:1971/notebook"})))
  (is (= "guide.md" (windows-state/window-title {:kind :markdown :source "docs/guide.md"})))
  (is (= "localhost:1971" (windows-state/window-label {:kind :web :source "http://localhost:1971/notebook?cell=2"})))
  (is (= "guide.md" (windows-state/window-label {:kind :markdown :source "docs/guide.md"}))))

(deftest a-file-opens-in-one-window
  (let [{opened :state effects :effects} (ui-state/handle ui-state/initial-state
                                                          [:open-window {:kind :markdown :source "docs/guide.md"}])]
    (is (= [{:id "window-1" :kind :markdown :source "docs/guide.md"}] (:windows opened)))
    (is (= [{:type :view/window-open :id "window-1" :kind :markdown :source "docs/guide.md"}]
           (map second (sent effects :view/window-open))))
    (is (= [[:fly-to-window "window-1"]] (filter #(= :fly-to-window (first %)) effects)))
    (is (= 1 (count (sent effects :view/save-preference))) "the windows are remembered")
    (testing "opening it again flies to its window"
      (let [{again :state again-effects :effects} (ui-state/handle opened [:open-window {:kind :markdown :source "docs/guide.md"}])]
        (is (= (:windows opened) (:windows again)))
        (is (= [[:fly-to-window "window-1"]] again-effects))))
    (testing "a new window takes the next number"
      (is (= ["window-1" "window-2"]
             (map :id (:windows (after opened [:open-window {:kind :web :source "localhost:3000"}]))))))
    (testing "an address that names no page opens nothing and says so"
      (let [refused (after opened [:open-window {:kind :web :source "not a page"}])]
        (is (= (:windows opened) (:windows refused)))
        (is (seq (:notices refused)))))))

(deftest windows-move-reload-and-close
  (let [opened (after ui-state/initial-state
                      [:open-window {:kind :web :source "localhost:3000"}]
                      [:pin {:kind :window :id "window-1"}])]
    (is (= [0 4 -2] (:offset (first (:windows (after opened [:move-window "window-1" [0 4 -2]])))))
        "a moved window keeps its offset")
    (is (= "http://localhost:4000/notes"
           (:source (first (:windows (after opened [:set-window-address "window-1" "localhost:4000/notes"]))))))
    (is (= 1 (count (sent (:effects (ui-state/handle opened [:reload-window "window-1"])) :view/window-open)))
        "reloading asks the host again")
    (let [{closed :state effects :effects} (ui-state/handle opened [:close-window "window-1"])]
      (is (empty? (:windows closed)))
      (is (= {:cells [] :shown? false :splits windows-state/even-splits} (:grid closed)) "a closed window leaves the grid")
      (is (= 1 (count (sent effects :view/window-close)))))))

(deftest windows-hide-from-the-cloud-and-stay-open
  (let [opened (after ui-state/initial-state
                      [:open-window {:kind :web :source "localhost:3000"}]
                      [:open-window {:kind :pdf :source "paper.pdf"}])
        {hidden :state effects :effects} (ui-state/handle opened [:toggle-window-shown "window-1"])
        saved (fn [effects] (get-in (first (sent effects :view/save-preference)) [1 :value]))]
    (is (= [true nil] (map :hidden? (:windows hidden))) "the window stays open, hidden from the cloud")
    (is (= [{:id "window-1" :kind :web :source "http://localhost:3000" :hidden? true}
            {:id "window-2" :kind :pdf :source "paper.pdf"}]
           (saved effects))
        "and the cloud remembers it hidden")
    (is (= [{:id "window-1" :kind :web :source "http://localhost:3000" :hidden? true}]
           (windows-state/valid-windows [{:id "window-1" :kind :web :source "http://localhost:3000" :hidden? true}]))
        "a remembered hidden window comes back hidden")
    (is (nil? (:hidden? (first (:windows (after hidden [:toggle-window-shown "window-1"])))))
        "the box shows it again")
    (let [{flown :state flown-effects :effects} (ui-state/handle hidden [:fly-to-window "window-1"])]
      (is (nil? (:hidden? (first (:windows flown)))) "flying to a hidden window shows it first")
      (is (some #{[:fly-to-window "window-1"]} flown-effects)))
    (is (nil? (:hidden? (first (:windows (after hidden [:open-window {:kind :web :source "localhost:3000"}])))))
        "opening its address again shows it too")
    (is (= [{:tabs [{:kind :window :id "window-1"}] :active 0 :zoom 1.0}]
           (:cells (:grid (after hidden [:pin {:kind :window :id "window-1"}]))))
        "a hidden window still pins to the grid")))

(defn- cell [& items]
  {:tabs (vec items) :active 0 :zoom 1.0})

(defn- page [id]
  {:kind :page :id id})

(deftest the-grid-pins-into-cells-and-then-tabs
  (let [pinned (after ui-state/initial-state
                      [:pin (page "app.core")]
                      [:pin (page "app.ui")]
                      [:pin (page "app.core")])]
    (is (= [(cell (page "app.core")) (cell (page "app.ui"))] (get-in pinned [:grid :cells]))
        "pinning shows the grid in a cell of its own, and pinning a page twice keeps one tab")
    (is (true? (get-in pinned [:grid :shown?])))
    (is (= 0 (get-in pinned [:grid :focused])) "a page pinned again comes forward in its cell")
    (is (= #{"app.core" "app.ui"} (windows-state/pinned-page-ids pinned)))
    (is (windows-state/pinned? pinned (page "app.ui")))
    (let [full (after ui-state/initial-state [:pin (page "app.core")] [:pin (page "app.ui")] [:pin (page "app.a")] [:pin (page "app.b")])
          overflowing (after full [:pin (page "app.c")])]
      (is (= 4 (count (get-in full [:grid :cells]))))
      (is (= [(page "app.b") (page "app.c")] (get-in overflowing [:grid :cells 3 :tabs]))
          "once the grid is full, a pin becomes a tab of the last cell")
      (is (= 1 (get-in overflowing [:grid :cells 3 :active])) "and shows there")
      (is (empty? (:notices overflowing)))
      (testing "the cell last clicked takes the pins once the grid is full"
        (let [focused (after full [:focus-grid-cell 1] [:pin (page "app.c")])]
          (is (= [(page "app.ui") (page "app.c")] (get-in focused [:grid :cells 1 :tabs])))
          (is (= #{"app.core" "app.c" "app.a" "app.b"} (windows-state/pinned-page-ids focused))
              "a page on a tab not shown goes back to the cloud")
          (is (windows-state/pinned? focused (page "app.ui")) "while it stays pinned"))))
    (testing "a pin may ask for a cell, joining it as a tab"
      (let [joined (after pinned [:pin (page "app.db") 0])]
        (is (= [(page "app.core") (page "app.db")] (get-in joined [:grid :cells 0 :tabs])))
        (is (= 2 (count (get-in joined [:grid :cells]))))))
    (testing "hiding the grid sends its pages back to the cloud and keeps its cells"
      (let [hidden (after pinned [:toggle-grid])]
        (is (false? (get-in hidden [:grid :shown?])))
        (is (empty? (windows-state/pinned-page-ids hidden)))
        (is (= 2 (count (get-in hidden [:grid :cells]))))))
    (testing "unpinning the last cell hides the grid"
      (let [emptied (:grid (after pinned [:unpin (page "app.core")] [:unpin (page "app.ui")]))]
        (is (= [] (:cells emptied)))
        (is (false? (:shown? emptied)))))
    (testing "a page edited in the grid takes its own columns back when unpinned"
      (let [editing (assoc pinned :editing {:namespace-id "app.core" :path "src/app/core.clj" :columns 1 :rows 40})]
        (is (nil? (get-in (after editing [:unpin (page "app.core")]) [:editing :columns])))))
    (testing "an empty grid explains how to fill it"
      (is (seq (:notices (after ui-state/initial-state [:toggle-grid])))))))

(deftest a-file-and-its-preview-pin-side-by-side
  (let [preview {:kind :window :id "window-1"}
        opened (after ui-state/initial-state [:open-window {:kind :markdown :source "README.md"}])
        {paired :state effects :effects} (ui-state/handle ui-state/initial-state
                                                         [:pin-beside-preview "README.md" {:kind :markdown :source "README.md"}])]
    (is (= [(cell (page "README.md")) (cell preview)] (get-in paired [:grid :cells]))
        "an empty grid takes the file on the left and its preview, opened for it, on the right")
    (is (= [{:id "window-1" :kind :markdown :source "README.md"}] (:windows paired)))
    (is (empty? (filter #(= :fly-to-window (first %)) effects)) "without flying to the preview in the cloud")
    (testing "the pair takes the first two cells, which sit side by side, and the others follow"
      (is (= [(cell (page "README.md")) (cell preview) (cell (page "app.core"))]
             (get-in (after opened [:pin (page "app.core")] [:pin-side-by-side (page "README.md") preview]) [:grid :cells]))))
    (testing "a full grid takes the pair as the shown tabs of its first two cells"
      (let [full (after opened [:pin (page "a")] [:pin (page "b")] [:pin (page "c")] [:pin (page "d")])
            cells (get-in (after full [:pin-side-by-side (page "README.md") preview]) [:grid :cells])]
        (is (= [[(page "a") (page "README.md")] [(page "b") preview]] (map :tabs (take 2 cells))))
        (is (= [1 1] (map :active (take 2 cells))))))
    (testing "a pair sharing a cell parts into two"
      (let [shared (after opened [:pin (page "README.md")] [:pin preview 0])]
        (is (= [(cell (page "README.md")) (cell preview)]
               (get-in (after shared [:pin-side-by-side (page "README.md") preview]) [:grid :cells])))))))

(deftest tabs-show-close-and-move-between-cells
  (let [tabbed (after ui-state/initial-state
                      [:pin (page "app.core")]
                      [:pin (page "app.ui")]
                      [:pin (page "app.db") 0]
                      [:pin (page "app.util") 0])]
    (is (= [(page "app.core") (page "app.db") (page "app.util")] (get-in tabbed [:grid :cells 0 :tabs])))
    (is (= 2 (get-in tabbed [:grid :cells 0 :active])))
    (testing "a tab chosen shows in its cell"
      (let [{chosen :state effects :effects} (ui-state/handle tabbed [:select-grid-tab 0 0])]
        (is (= 0 (get-in chosen [:grid :cells 0 :active])))
        (is (= #{"app.core" "app.ui"} (windows-state/pinned-page-ids chosen)))
        (is (= [:grid] (map #(get-in % [1 :key]) (sent effects :view/save-preference))) "and the grid remembers it")))
    (testing "closing the tab shown shows the one after it, or before it at the end"
      (is (= [(page "app.core") (page "app.db")] (get-in (after tabbed [:close-grid-tab 0 2]) [:grid :cells 0 :tabs])))
      (is (= 1 (get-in (after tabbed [:close-grid-tab 0 2]) [:grid :cells 0 :active])))
      (is (= 1 (get-in (after tabbed [:select-grid-tab 0 1] [:close-grid-tab 0 1]) [:grid :cells 0 :active])))
      (is (= 1 (get-in (after tabbed [:close-grid-tab 0 0]) [:grid :cells 0 :active]))
          "closing a tab before the one shown keeps that one shown"))
    (testing "closing a cell's last tab takes the cell away"
      (is (= [(get-in tabbed [:grid :cells 0])] (get-in (after tabbed [:close-grid-tab 1 0]) [:grid :cells]))))
    (testing "a tab carried to another cell shows there"
      (let [moved (after tabbed [:move-grid-tab 0 1 1])]
        (is (= [(page "app.core") (page "app.util")] (get-in moved [:grid :cells 0 :tabs])))
        (is (= [(page "app.ui") (page "app.db")] (get-in moved [:grid :cells 1 :tabs])))
        (is (= 1 (get-in moved [:grid :cells 1 :active])))))
    (testing "a cell's last tab carried away takes the cell along, and the target moves up"
      (let [moved (after tabbed [:move-grid-tab 1 0 0])]
        (is (= 1 (count (get-in moved [:grid :cells]))))
        (is (= (page "app.ui") (windows-state/active-item (get-in moved [:grid :cells 0]))))))
    (testing "a tab with company moves to a cell of its own while the grid has room"
      (let [split (after tabbed [:move-grid-tab 0 0 :new])]
        (is (= [(cell (page "app.db") (page "app.util")) (cell (page "app.ui")) (cell (page "app.core"))]
               (map #(assoc % :active 0) (get-in split [:grid :cells]))))
        (is (= 2 (get-in split [:grid :focused])))
        (is (= (:grid split) (:grid (after split [:move-grid-tab 1 0 :new]))) "a cell's only tab stays")))
    (testing "the cell last clicked follows a cell that trades places"
      (is (= 1 (get-in (after tabbed [:focus-grid-cell 0] [:move-cell 0 1]) [:grid :focused]))))))

(deftest each-cell-zooms-alone
  (let [pinned (after ui-state/initial-state [:pin (page "app.core")] [:pin (page "app.ui")])
        {zoomed :state effects :effects} (ui-state/handle pinned [:step-cell-zoom 1 3])]
    (is (= [1.0 1.3] (map :zoom (get-in zoomed [:grid :cells]))))
    (is (= [:grid] (map #(get-in % [1 :key]) (sent effects :view/save-preference))))
    (is (= 1.2 (get-in (after zoomed [:step-cell-zoom 1 -1]) [:grid :cells 1 :zoom])) "steps go by tenths")
    (is (= 3.0 (get-in (after zoomed [:step-cell-zoom 1 99]) [:grid :cells 1 :zoom])) "up to three times")
    (is (= 0.5 (get-in (after zoomed [:set-cell-zoom 1 0.1]) [:grid :cells 1 :zoom])) "and down to half")
    (is (= 1.0 (get-in (after zoomed [:set-cell-zoom 1 1]) [:grid :cells 1 :zoom])) "a zoom typed in sets it")
    (let [{slid :state slid-effects :effects} (ui-state/handle zoomed [:slide-cell-zoom 1 2.25])]
      (is (= 2.25 (get-in slid [:grid :cells 1 :zoom])) "the slider shows a zoom as it moves")
      (is (empty? slid-effects) "and the host keeps it once the slider lets go"))
    (is (= (:grid zoomed) (:grid (after zoomed [:step-cell-zoom 7 1]))) "a cell past the last stays put")
    (is (= 0.7 (windows-state/stepped-zoom 1 -3)))
    (is (= 1.1 (windows-state/stepped-zoom 1.04 1)) "a zoom off the tenths steps to one")))

(deftest cells-fill-the-area-as-editor-groups-do
  (let [area {:left 0 :top 0 :width 250 :height 130}
        rectangles (fn [cell-count] (in-doubles (windows-state/cell-rectangles cell-count area 10 windows-state/even-splits)))]
    (is (= [] (rectangles 0)))
    (is (= (in-doubles [area]) (rectangles 1)))
    (is (= (in-doubles [{:left 0 :top 0 :width 120 :height 130} {:left 130 :top 0 :width 120 :height 130}])
           (rectangles 2)))
    (is (= (in-doubles [{:left 0 :top 0 :width 120 :height 130}
                        {:left 130 :top 0 :width 120 :height 60}
                        {:left 130 :top 70 :width 120 :height 60}])
           (rectangles 3)))
    (is (= (in-doubles [{:left 0 :top 0 :width 120 :height 60} {:left 130 :top 0 :width 120 :height 60}
                        {:left 0 :top 70 :width 120 :height 60} {:left 130 :top 70 :width 120 :height 60}])
           (rectangles 4)))))

(deftest borders-move-and-cells-trade-places
  (let [area {:left 0 :top 0 :width 250 :height 130}
        splits {:column 0.25 :rows [0.4 0.75]}]
    (testing "moved borders share the area unevenly"
      (is (= (in-doubles [{:left 0 :top 0 :width 60 :height 130}
                          {:left 70 :top 0 :width 180 :height 90}
                          {:left 70 :top 100 :width 180 :height 30}])
             (in-doubles (windows-state/cell-rectangles 3 area 10 splits)))))
    (testing "each column divides its height alone"
      (is (= (in-doubles [{:left 0 :top 0 :width 60 :height 48} {:left 70 :top 0 :width 180 :height 90}
                          {:left 0 :top 58 :width 60 :height 72} {:left 70 :top 100 :width 180 :height 30}])
             (in-doubles (windows-state/cell-rectangles 4 area 10 splits)))))
    (testing "the gaps between cells are the borders that move, each between rows spanning its column"
      (is (= [] (windows-state/borders 1 area 10 splits)))
      (is (= (in-doubles [{:axis :column :left 60 :top 0 :width 10 :height 130}
                          {:axis :row :column-index 1 :left 70 :top 90 :width 180 :height 10}])
             (in-doubles (windows-state/borders 3 area 10 splits))))
      (is (= (in-doubles [{:axis :column :left 60 :top 0 :width 10 :height 130}
                          {:axis :row :column-index 0 :left 0 :top 48 :width 60 :height 10}
                          {:axis :row :column-index 1 :left 70 :top 90 :width 180 :height 10}])
             (in-doubles (windows-state/borders 4 area 10 splits)))))
    (testing "a border follows the pointer, kept a fifth from either side"
      (is (= 0.5 (windows-state/share-at :column area 10 [125 40])))
      (is (= 0.8 (windows-state/share-at :row area 10 [40 129])))
      (is (= 0.2 (windows-state/share-at :column area 10 [3 40]))))
    (testing "moving a border between rows moves only its column's"
      (is (= {:column 0.25 :rows [0.4 0.3]} (windows-state/moved-splits splits {:axis :row :column-index 1} 0.3)))
      (is (= {:column 0.6 :rows [0.4 0.75]} (windows-state/moved-splits splits {:axis :column} 0.6)))))
  (let [pinned (after ui-state/initial-state [:pin (page "app.core")] [:pin (page "app.util")])
        {resized :state effects :effects} (ui-state/handle pinned [:set-grid-splits {:column 0.3}])
        traded (after resized [:move-cell 0 1])]
    (testing "a moved border stays, and the grid remembers it"
      (is (= {:column 0.3 :rows [0.5 0.5]} (get-in resized [:grid :splits])))
      (is (= [:grid] (map #(get-in % [1 :key]) (sent effects :view/save-preference))))
      (is (= {:column 0.8 :rows [0.5 0.5]} (get-in (after pinned [:preview-grid-splits {:column 2}]) [:grid :splits])))
      (is (= {:column 0.5 :rows [0.5 0.7]} (get-in (after pinned [:set-grid-splits {:rows [0.5 0.7]}]) [:grid :splits]))))
    (testing "a cell dropped on another trades places with it"
      (is (= ["app.util" "app.core"] (map (comp :id windows-state/active-item) (get-in traded [:grid :cells]))))
      (is (= (:grid traded) (:grid (after traded [:move-cell 0 5]))) "a cell past the last stays put"))))

(deftest windows-float-in-a-row-beside-the-cloud
  (let [homes (windows-state/home-positions [{:id "window-1" :kind :web} {:id "window-2" :kind :markdown}]
                                            [[-50 -20 -10] [50 20 10]] 0.25 40)
        same? (fn [expected actual] (and (= (count expected) (count actual)) (every? true? (map == expected actual))))]
    (is (same? [(+ 50 40 160) 0 0] (get homes "window-1")) "the first stands half its width past the gap")
    (is (same? [(+ 50 40 320 40 107.5) 0 0] (get homes "window-2")))))

(deftest remembered-windows-and-grids-come-back-whole
  (let [remembered-windows [{:id "window-1" :kind :pdf :source "paper.pdf" :offset [1 2 3]}
                            {:id "window-1" :kind :web :source "http://localhost:1"}
                            {:id "window-2" :kind :video :source "film.mp4"}
                            {:id "window-3" :kind :image :source "plot.png" :offset "far"}]
        windows (windows-state/valid-windows remembered-windows)]
    (is (= [{:id "window-1" :kind :pdf :source "paper.pdf" :offset [1 2 3]} {:id "window-3" :kind :image :source "plot.png"}]
           windows))
    (is (= {:cells [(cell {:kind :window :id "window-1"}) (cell (page "app.core"))]
            :shown? true :splits {:column 0.5 :rows [0.5 0.5]}}
           (windows-state/valid-grid {:cells [{:kind :window :id "window-1"} {:kind :window :id "window-9"}
                                              {:kind :page :id "app.core"} {:kind :page :id "app.core"}]
                                      :shown? true}
                                     windows))
        "cells remembered before they held tabs come back as cells of one tab")
    (is (= {:column 0.2 :rows [0.6 0.6]} (:splits (windows-state/valid-grid {:cells [] :splits {:column 0.05 :row 0.6}} windows)))
        "one border between rows becomes a border in each column")
    (is (= {:column 0.5 :rows [0.3 0.5]} (:splits (windows-state/valid-grid {:cells [] :splits {:rows [0.3 "x"]}} windows))))
    (is (= [{:tabs [(page "app.core") {:kind :repl :id "tab-2" :session :shell}] :active 1 :zoom 3.0}
            {:tabs [{:kind :window :id "window-1"}] :active 0 :zoom 1.0}]
           (:cells (windows-state/valid-grid {:cells [{:tabs [(page "app.core") {:kind :window :id "window-9"}
                                                              {:kind :repl :id "tab-2" :session :shell}]
                                                       :active 7 :zoom 9}
                                                      {:tabs [(page "app.core") {:kind :window :id "window-1"}] :active 1 :zoom "big"}
                                                      {:tabs [] :active 0}
                                                      {:tabs "nothing"}]}
                                             windows)))
        "a remembered cell keeps its valid tabs once, its shown tab and zoom in range, and an empty cell goes")
    (testing "the host's first settings ask for every window, and settings sent again ask for none already loaded"
      (let [{first-state :state first-effects :effects} (ui-state/handle ui-state/initial-state
                                                                         [:host {:type :host/init :windows remembered-windows}])
            loaded (after first-state [:host {:type :host/window :id "window-1" :version 1 :url "paper-address"}])
            {again-effects :effects} (ui-state/handle loaded [:host {:type :host/init :windows remembered-windows}])]
        (is (= ["window-1" "window-3"] (map #(get-in % [1 :id]) (sent first-effects :view/window-open))))
        (is (= {:version 1 :url "paper-address"} (get-in loaded [:window-contents "window-1"])))
        (is (= ["window-3"] (map #(get-in % [1 :id]) (sent again-effects :view/window-open))))))
    (testing "content for a window that is gone is let go"
      (is (= {} (:window-contents (after ui-state/initial-state [:host {:type :host/window :id "window-7" :version 1 :url "x"}])))))))

(defn- with-models [state & models]
  (ui-state/handle state [:host {:type :host/views :models models}]))

(deftest models-come-and-go-with-the-cloud-file
  (let [{listed :state effects :effects} (with-models ui-state/initial-state {:file "scene.py" :scale 20} {:file "boat.glb"})
        ids (mapv :id (:windows listed))]
    (is (= [[:model "scene.py"] [:model "boat.glb"]] (map (juxt :kind :source) (:windows listed))))
    (is (= ids (map #(get-in % [1 :id]) (sent effects :view/window-open))))
    (is (some #{[:frame-with-next-model]} effects))
    (is (= 20 (get-in listed [:listed-models "scene.py" :scale])))
    (testing "the same list again changes nothing"
      (let [{again :state again-effects :effects} (with-models listed {:file "scene.py" :scale 20} {:file "boat.glb"})]
        (is (= (:windows listed) (:windows again)))
        (is (empty? again-effects))))
    (testing "one taken off the list goes, and one the viewer opened stays"
      (let [opened (after listed [:open-window {:kind :model :source "own.glb"}])
            {fewer :state fewer-effects :effects} (with-models opened {:file "boat.glb"})]
        (is (= ["boat.glb" "own.glb"] (map :source (:windows fewer))))
        (is (= [(first ids)] (map #(get-in % [1 :id]) (sent fewer-effects :view/window-close))))))))

(deftest another-program-builds-a-model-again
  (let [run ["node" "build.mjs"]
        listed (:state (with-models ui-state/initial-state {:file "scene.mjs"} {:file "boat.glb"}))
        opened (fn [state & models] (map #(get-in % [1 :source]) (sent (:effects (apply with-models state models)) :view/window-open)))]
    (is (= ["scene.mjs"] (opened listed {:file "scene.mjs" :run run} {:file "boat.glb"})))
    (is (empty? (opened listed {:file "scene.mjs" :scale 5} {:file "boat.glb" :around? true})) "its size changes nothing of it")
    (is (empty? (opened (after listed [:toggle-window-shown (:id (first (:windows listed)))])
                        {:file "scene.mjs" :run run} {:file "boat.glb"}))
        "nor does a hidden one build")))

(deftest a-hidden-model-is-let-go
  (let [listed (:state (with-models ui-state/initial-state {:file "scene.py"}))
        model-id (:id (first (:windows listed)))
        {hidden :state hide-effects :effects} (ui-state/handle listed [:toggle-window-shown model-id])
        {show-effects :effects} (ui-state/handle hidden [:toggle-window-shown model-id])
        remembered (get-in (last (sent hide-effects :view/save-preference)) [1 :value])]
    (is (= [model-id] (map #(get-in % [1 :id]) (sent hide-effects :view/window-close))))
    (is (= [model-id] (map #(get-in % [1 :id]) (sent show-effects :view/window-open))))
    (testing "and stays hidden when the cloud opens again"
      (let [{reopened :state reopen-effects :effects} (ui-state/handle ui-state/initial-state [:host {:type :host/init :windows remembered}])
            {relisted :state relist-effects :effects} (with-models reopened {:file "scene.py"})]
        (is (= [true] (map :hidden? (:windows relisted))))
        (is (empty? (mapcat #(sent % :view/window-open) [reopen-effects relist-effects])))))))

(deftest a-models-error-is-a-notice
  (let [listed (:state (with-models ui-state/initial-state {:file "src/scene.py"}))
        model-id (:id (first (:windows listed)))
        failed (after listed [:host {:type :host/window :id model-id :version 1 :error "NameError (tower.py, line 7)"}])]
    (is (= ["scene.py: NameError (tower.py, line 7)"] (:notices failed)))
    (is (= ["scene.py: SyntaxError"] (:notices (after failed [:host {:type :host/window :id model-id :version 2 :error "SyntaxError"}]))))
    (is (empty? (:notices (after failed [:host {:type :host/window :id model-id :version 2 :url "model.glb"}]))) "until the model is mended")))

(deftest pinned-pages-read-as-one-column
  (let [files [{:path "src/app/long.clj" :line-count 300 :longest-line 60}]
        visual {:files files :geometry (page/geometry files 0.6)}
        shaped (scene/pinned-shapes {"app.long" visual "app.other" visual} #{"app.long" "app.gone"} 0.6)]
    (is (< 1 (get-in visual [:geometry :columns])) "the page wraps into columns in the cloud")
    (is (= 1 (get-in shaped ["app.long" :geometry :columns])))
    (is (true? (get-in shaped ["app.long" :pinned?])))
    (is (= visual (get shaped "app.other")) "pages outside the grid keep their shape")
    (is (not (contains? shaped "app.gone")))))
