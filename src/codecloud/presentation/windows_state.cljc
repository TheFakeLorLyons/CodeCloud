(ns codecloud.presentation.windows-state
  "Windows beside the cloud, and the grid: up to four cells on screen, each
  with tabs and its own zoom. A model is a window without a frame, which
  stands among the pages."
  (:require [clojure.string :as string]
            [codecloud.collections :as collections]
            [codecloud.model.source :as source]
            [codecloud.presentation.handling :refer [changed send-effect unchanged with-notice]]
            [codecloud.presentation.zoom :as zoom-math]))

;; Windows

(def window-sizes
  "[width height] in CSS pixels, one to one when code shows at the editor's size."
  {:web [1280 800]
   :html [1280 800]
   :markdown [860 1040]
   :notebook [860 1040]
   :pdf [860 1080]
   :image [960 720]})

(def ^:private kinds-by-extension
  {"html" :html "htm" :html
   "md" :markdown "markdown" :markdown
   "ipynb" :notebook
   "pdf" :pdf
   "glb" :model "gltf" :model
   "png" :image "jpg" :image "jpeg" :image "gif" :image "webp" :image "svg" :image "avif" :image "bmp" :image})

(def file-extensions (sort (keys kinds-by-extension)))

(defn file-kind
  "nil when no window shows such files."
  [file-path]
  (some->> file-path source/forward-slashes source/file-extension (get kinds-by-extension)))

(defn model? [window]
  (= :model (:kind window)))

(defn- window-kind? [value]
  (or (= :model value) (contains? window-sizes value)))

(defn web-address
  "Takes localhost:1971, 1971, or :1971/path as well as whole addresses.
  nil for anything else."
  [text]
  (let [trimmed (string/trim (or text ""))
        [_ port-digits path] (re-matches #":?(\d{1,5})(/\S*)?" trimmed)
        most-port 65535]
    (cond
      (re-matches #"(?i)https?://\S+" trimmed) trimmed
      port-digits (let [port (parse-long port-digits)]
                    (when (<= 1 port most-port)
                      (str "http://localhost:" port path)))
      (re-matches #"[\w.\-]+(:\d+)?(/\S*)?" trimmed) (str "http://" trimmed))))

(defn window-title [{:keys [kind source]}]
  (if (= :web kind)
    (string/replace (or source "") #"(?i)^https?://" "")
    (source/file-name (or source ""))))

(defn window-label
  "Short, to stand among the page labels."
  [{:keys [kind] :as window}]
  (cond-> (window-title window)
    (= :web kind) (-> (string/split #"[/?#]") first)))

(defn- next-window-id [windows]
  (let [numbers (keep #(some-> (re-matches #"window-(\d+)" (str (:id %))) second parse-long) windows)]
    (str "window-" (inc (reduce max 0 numbers)))))

(defn- offset? [value]
  (and (vector? value) (= 3 (count value)) (every? number? value)))

(defn valid-windows [remembered]
  (if (sequential? remembered)
    (->> remembered
         (filter (fn [{:keys [id kind source]}]
                   (and (string? id) (window-kind? kind) (string? source) (not (string/blank? source)))))
         (map (fn [{:keys [offset hidden? listed?] :as window}]
                (cond-> (select-keys window [:id :kind :source])
                  (offset? offset) (assoc :offset offset)
                  (true? listed?) (assoc :listed? true)
                  (true? hidden?) (assoc :hidden? true))))
         (reduce (fn [kept window] (if (some #(= (:id window) (:id %)) kept) kept (conj kept window))) []))
    []))

(defn window-of [state window-id]
  (some #(when (= window-id (:id %)) %) (:windows state)))

(defn home-positions
  "Least and most corners, in a row right of the cloud."
  [windows [[_least-x least-y least-z] [most-x most-y most-z]] units-per-pixel gap]
  (let [middle-y (* 0.5 (+ least-y most-y))
        middle-z (* 0.5 (+ least-z most-z))]
    (first (reduce (fn [[positions left] {:keys [id kind]}]
                     (let [width (* units-per-pixel (first (get window-sizes kind)))]
                       [(assoc positions id [(+ left (* 0.5 width)) middle-y middle-z]) (+ left width gap)]))
                   [{} (+ most-x gap)]
                   windows))))

;; The grid

(def grid-limit
  "Cells, not tabs."
  4)

(def ^:private zoom-limits
  "1 is the editor's size."
  (let [{:keys [least most]} zoom-math/magnification-percents]
    [(/ least 100.0) (/ most 100.0)]))

(def even-splits
  ":column is a share of the width, :rows of each column's height."
  {:column 0.5 :rows [0.5 0.5]})

(defn- valid-share [share fallback]
  (let [least 0.2
        most 0.8]
    (if (number? share) (collections/clamp least most share) fallback)))

(defn valid-splits
  "Older clouds remembered one :row share for both columns."
  [splits]
  (let [splits (if (map? splits) splits {})
        rows (when (sequential? (:rows splits)) (vec (:rows splits)))
        row-share (fn [index]
                    (valid-share (if (number? (get rows index)) (get rows index) (:row splits))
                                 (get-in even-splits [:rows index])))]
    {:column (valid-share (:column splits) (:column even-splits))
     :rows [(row-share 0) (row-share 1)]}))

(defn- valid-zoom [zoom]
  (let [[least most] zoom-limits]
    (double (if (number? zoom) (collections/clamp least most zoom) 1))))

(defn stepped-zoom
  "Lands on a multiple of a step."
  [zoom steps]
  (let [steps-per-unit (/ 100 (:step zoom-math/magnification-percents))]
    (valid-zoom (/ (+ (Math/round (double (* steps-per-unit (valid-zoom zoom)))) steps) (double steps-per-unit)))))

(defn- item-key
  "Tells one tab's contents from another's."
  [item]
  [(:kind item) (:id item)])

(defn- grid-item
  "A session keeps whether it is a shell, so a new one can replace it."
  [{:keys [kind id session]}]
  (cond-> {:kind kind :id id}
    (= :repl kind) (assoc :session (if (= :shell session) :shell :repl))))

(defn- valid-tab [tab window-ids]
  (let [{:keys [kind id]} (when (map? tab) tab)]
    (when (and (string? id)
               (case kind
                 (:page :repl) true
                 :window (contains? window-ids id)
                 false))
      (grid-item tab))))

(defn- valid-cell
  "A cell from before tabs held one page or window."
  [cell window-ids seen]
  (when (map? cell)
    (let [remembered-tabs (if (contains? cell :tabs) (:tabs cell) [cell])
          tabs (reduce (fn [kept tab]
                         (if (or (contains? seen (item-key tab)) (some #(= (item-key tab) (item-key %)) kept))
                           kept
                           (conj kept tab)))
                       []
                       (keep #(valid-tab % window-ids) (if (sequential? remembered-tabs) remembered-tabs [])))
          active (:active cell)]
      (when (seq tabs)
        {:tabs tabs
         :active (if (integer? active) (min (dec (count tabs)) (max 0 active)) 0)
         :zoom (valid-zoom (:zoom cell))}))))

(defn valid-grid
  "`remembered` with each thing in one cell only."
  [remembered windows]
  (let [window-ids (set (map :id windows))
        remembered-cells (when (map? remembered) (:cells remembered))
        kept (:cells (reduce (fn [{:keys [cells seen] :as so-far} cell]
                               (if-let [kept-cell (when (< (count cells) grid-limit) (valid-cell cell window-ids seen))]
                                 {:cells (conj cells kept-cell) :seen (into seen (map item-key) (:tabs kept-cell))}
                                 so-far))
                             {:cells [] :seen #{}}
                             (if (sequential? remembered-cells) remembered-cells [])))]
    {:cells kept
     :shown? (boolean (and (seq kept) (true? (:shown? remembered))))
     :splits (valid-splits (when (map? remembered) (:splits remembered)))}))

(defn active-item
  [{:keys [tabs active]}]
  (get tabs active))

(defn shown-cells [{:keys [grid]}]
  (if (:shown? grid) (:cells grid) []))

(defn- shown-ids [state kind]
  (into #{} (keep (fn [cell] (let [{item-kind :kind :keys [id]} (active-item cell)] (when (= kind item-kind) id))))
        (shown-cells state)))

(defn pinned-page-ids
  "These leave the cloud. A page on a tab not shown stays in it."
  [state]
  (shown-ids state :page))

(defn shown-session-ids
  [state]
  (shown-ids state :repl))

(defn- cell-holding [state item]
  (first (keep-indexed (fn [index {:keys [tabs]}] (when (some #(= (item-key item) (item-key %)) tabs) index))
                       (get-in state [:grid :cells]))))

(defn pinned? [state item]
  (some? (cell-holding state item)))

(defn- tab-index-of [cell item]
  (first (keep-indexed (fn [index tab] (when (= (item-key item) (item-key tab)) index)) (:tabs cell))))

(defn- split-sizes
  "[column-widths row-heights-by-column]."
  [{:keys [width height]} gap {:keys [column rows]}]
  (let [left-width (* column (- width gap))
        [left-upper right-upper] (map #(* % (- height gap)) rows)]
    {:left-width left-width
     :right-width (- width gap left-width)
     :left-heights [left-upper (- height gap left-upper)]
     :right-heights [right-upper (- height gap right-upper)]}))

(defn cell-rectangles
  "One cell, two side by side, one beside two stacked, or two by two."
  [cell-count {:keys [left top width height] :as area} gap splits]
  (let [{:keys [left-width right-width left-heights right-heights]} (split-sizes area gap splits)
        right-left (+ left left-width gap)
        [left-upper left-lower] left-heights
        [right-upper right-lower] right-heights]
    (case cell-count
      0 []
      1 [{:left left :top top :width width :height height}]
      2 [{:left left :top top :width left-width :height height}
         {:left right-left :top top :width right-width :height height}]
      3 [{:left left :top top :width left-width :height height}
         {:left right-left :top top :width right-width :height right-upper}
         {:left right-left :top (+ top right-upper gap) :width right-width :height right-lower}]
      [{:left left :top top :width left-width :height left-upper}
       {:left right-left :top top :width right-width :height right-upper}
       {:left left :top (+ top left-upper gap) :width left-width :height left-lower}
       {:left right-left :top (+ top right-upper gap) :width right-width :height right-lower}])))

(defn borders
  "[{:axis :left :top :width :height}], a :row one with its :column-index."
  [cell-count {:keys [left top height] :as area} gap splits]
  (let [{:keys [left-width right-width left-heights right-heights]} (split-sizes area gap splits)
        row-border (fn [column-index border-left border-width upper-height]
                     {:axis :row :column-index column-index
                      :left border-left :top (+ top upper-height) :width border-width :height gap})]
    (cond-> []
      (>= cell-count 2) (conj {:axis :column :left (+ left left-width) :top top :width gap :height height})
      (= cell-count 4) (conj (row-border 0 left left-width (first left-heights)))
      (>= cell-count 3) (conj (row-border 1 (+ left left-width gap) right-width (first right-heights))))))

(defn share-at
  "Where a point puts a border, from 0 to 1."
  [axis {:keys [left top width height]} gap [x y]]
  (valid-share (if (= :column axis)
                 (/ (- x left (* 0.5 gap)) (- width gap))
                 (/ (- y top (* 0.5 gap)) (- height gap)))
               0.5))

(defn moved-splits [splits {:keys [axis column-index]} share]
  (let [current (valid-splits splits)]
    (valid-splits (if (= :column axis)
                    (assoc current :column share)
                    (assoc-in current [:rows column-index] share)))))

;; Changes

(defn- remember-windows [state]
  (send-effect :view/save-preference {:key :windows :value (mapv #(select-keys % [:id :kind :source :offset :listed? :hidden?])
                                                                (:windows state))}))

(defn- with-window-hidden
  "It stays open, and in the grid."
  [state window-id hidden?]
  (update state :windows (fn [windows]
                           (mapv #(cond
                                    (not= window-id (:id %)) %
                                    hidden? (assoc % :hidden? true)
                                    :else (dissoc % :hidden?))
                                 windows))))

(defn remember-grid
  "Without the cell last clicked."
  [state]
  (send-effect :view/save-preference {:key :grid :value (dissoc (:grid state) :focused)}))

(defn- load-request [{:keys [id kind source]}]
  (send-effect :view/window-open {:id id :kind kind :source source}))

(defn- hiding-request
  "A model costs the computer nothing while hidden."
  [{:keys [id hidden?] :as window}]
  (when (model? window)
    (if hidden?
      (send-effect :view/window-close {:id id})
      (load-request window))))

(defn restored
  "Windows already loaded stay as they are."
  [state {:keys [windows grid]}]
  (let [kept-windows (valid-windows windows)
        kept-grid (valid-grid grid kept-windows)
        focused (get-in state [:grid :focused])
        restored-state (assoc state :windows kept-windows
                              :grid (cond-> kept-grid
                                      (and focused (< focused (count (:cells kept-grid)))) (assoc :focused focused)))]
    (apply changed restored-state (map load-request (remove #(or (contains? (:window-contents state) (:id %))
                                                                 (and (model? %) (:hidden? %)))
                                                            kept-windows)))))

(defn open-window
  "Flies to the window when `source` already has one."
  [state {:keys [kind source]}]
  (let [shown-source (if (= :web kind) (web-address source) source)
        existing (some #(when (and (= kind (:kind %)) (= shown-source (:source %))) %) (:windows state))]
    (cond
      (or (not (window-kind? kind)) (string/blank? shown-source))
      (unchanged (with-notice state (str "CodeCloud cannot show " (pr-str (or source "")) " in a window.")))

      existing (let [shown (-> state (assoc :windows-menu-open? false) (with-window-hidden (:id existing) false))]
                 (if (:hidden? existing)
                   (changed shown (remember-windows shown) (hiding-request (window-of shown (:id existing)))
                            [:fly-to-window (:id existing)])
                   (changed shown [:fly-to-window (:id existing)])))

      :else (let [window {:id (next-window-id (:windows state)) :kind kind :source shown-source}
                  opened (-> state (update :windows conj window) (assoc :windows-menu-open? false))]
              (changed opened (remember-windows opened) (load-request window) [:fly-to-window (:id window)])))))

(defn with-listed-models
  "Models come and go with their entries in the cloud file, `models`, each
  {:file :run :scale :around?}. The viewer can still hide one."
  [state models]
  (let [by-file (into {} (map (juxt :file identity)) models)
        gone? (fn [{:keys [source listed?]}] (and listed? (not (contains? by-file source))))
        built-otherwise? (fn [{:keys [source]}]
                           (when-let [before (get-in state [:listed-models source])]
                             (not= (:run before) (:run (get by-file source)))))
        windows (:windows state)
        kept (into [] (remove gone?) windows)
        showing (into #{} (comp (filter model?) (map :source)) kept)
        placed (reduce (fn [so-far file]
                         (conj so-far {:id (next-window-id (into windows so-far)) :kind :model :source file :listed? true}))
                       kept
                       (remove showing (distinct (map :file models))))
        updated (-> (reduce #(update %1 :window-contents dissoc (:id %2)) state (filter gone? windows))
                    (assoc :windows placed :listed-models by-file))]
    (apply changed updated
           (concat (when (not= windows placed) [(remember-windows updated)])
                   (map #(send-effect :view/window-close {:id (:id %)}) (filter gone? windows))
                   (when (> (count placed) (count kept)) [[:frame-with-next-model]])
                   (map load-request (concat (filter (every-pred model? (complement :hidden?) built-otherwise?) kept)
                                             (subvec placed (count kept))))))))

(defn- without-tab
  "A cell without tabs goes, and the grid hides with the last."
  [grid cell-index tab-index]
  (let [{:keys [tabs active] :as cell} (get-in grid [:cells cell-index])
        remaining (into (subvec tabs 0 tab-index) (subvec tabs (inc tab-index)))]
    (if (seq remaining)
      (assoc-in grid [:cells cell-index] (assoc cell
                                                :tabs remaining
                                                :active (if (< tab-index active) (dec active) (min active (dec (count remaining))))))
      (let [cells (:cells grid)
            kept (into (subvec cells 0 cell-index) (subvec cells (inc cell-index)))
            focused (:focused grid)]
        (cond-> (assoc grid :cells kept :shown? (boolean (and (:shown? grid) (seq kept))))
          (= focused cell-index) (dissoc :focused)
          (and focused (> focused cell-index)) (assoc :focused (dec focused)))))))

(defn- without-item [grid item]
  (if-let [cell-index (first (keep-indexed (fn [index cell] (when (tab-index-of cell item) index)) (:cells grid)))]
    (without-tab grid cell-index (tab-index-of (get-in grid [:cells cell-index]) item))
    grid))

(defn forget-item [state item]
  (update state :grid without-item item))

(defn replace-item [state item replacement]
  (update-in state [:grid :cells]
             (fn [cells]
               (mapv (fn [cell] (update cell :tabs (fn [tabs] (mapv #(if (= (item-key item) (item-key %)) (grid-item replacement) %) tabs))))
                     cells))))

(defn- with-new-cell [grid item]
  (update grid :cells (fnil conj []) {:tabs [item] :active 0 :zoom 1.0}))

(defn- with-tab-in [grid cell-index item]
  (-> grid
      (update-in [:cells cell-index] (fn [{:keys [tabs] :as cell}] (assoc cell :tabs (conj tabs item) :active (count tabs))))
      (assoc :focused cell-index)))

(defn- released
  "A page edited in the grid takes its columns in the cloud back."
  [state item]
  (cond-> state
    (and (= :page (:kind item)) (= (:id item) (get-in state [:editing :namespace-id])))
    (assoc-in [:editing :columns] nil)))

(defn- close-window [state window-id]
  (let [closed (-> state
                   (update :windows (fn [windows] (filterv #(not= window-id (:id %)) windows)))
                   (update :window-contents dissoc window-id)
                   (update :grid without-item {:kind :window :id window-id})
                   (assoc :menu nil))]
    (changed closed (remember-windows closed) (remember-grid closed) (send-effect :view/window-close {:id window-id}))))

(defn- move-window [state window-id offset]
  (let [moved (update state :windows (fn [windows]
                                        (mapv #(if (= window-id (:id %)) (assoc % :offset offset) %) windows)))]
    (changed moved (remember-windows moved))))

(defn- set-window-address [state window-id text]
  (if-let [address (web-address text)]
    (let [readdressed (update state :windows (fn [windows]
                                                (mapv #(if (= window-id (:id %)) (assoc % :source address) %) windows)))]
      (changed readdressed (remember-windows readdressed) (load-request (window-of readdressed window-id))))
    (unchanged (with-notice state (str (pr-str text) " is not a web address.")))))

(defn- reload-window [state window-id]
  (if-let [window (window-of state window-id)]
    (changed (assoc state :menu nil) (load-request window))
    (unchanged state)))

(defn- toggle-window-shown [state window-id]
  (if-let [{:keys [hidden?]} (window-of state window-id)]
    (let [toggled (with-window-hidden state window-id (not hidden?))]
      (changed toggled (remember-windows toggled) (hiding-request (window-of toggled window-id))))
    (unchanged state)))

(defn- fly-to-window [state window-id]
  (let [closed (assoc state :windows-menu-open? false :menu nil)]
    (if (:hidden? (window-of state window-id))
      (let [shown (with-window-hidden closed window-id false)]
        (changed shown (remember-windows shown) (hiding-request (window-of shown window-id)) [:fly-to-window window-id]))
      (changed closed [:fly-to-window window-id]))))

(defn show-web-page
  "Reloads a window already on the address."
  [state address]
  (if-let [{:keys [id]} (some #(when (and (= :web (:kind %)) (= address (:source %))) %) (:windows state))]
    (let [{reloaded :state reload-effects :effects} (reload-window state id)]
      (update (fly-to-window reloaded id) :effects #(into reload-effects %)))
    (open-window state {:kind :web :source address})))

(defn- reveal-window [state window-id]
  (if-let [{:keys [kind source]} (window-of state window-id)]
    (changed (assoc state :menu nil) (send-effect :view/window-reveal {:kind kind :source source}))
    (unchanged state)))

(defn- brought-forward [state cell-index item]
  (let [cell (get-in state [:grid :cells cell-index])
        previous (active-item cell)]
    (-> state
        (assoc-in [:grid :cells cell-index :active] (tab-index-of cell item))
        (update :grid assoc :shown? true :focused cell-index)
        (assoc :menu nil)
        (cond-> (not= (item-key previous) (item-key item)) (released previous)))))

(defn pin
  "Joins `cell-index` as a tab. Otherwise takes a new cell while there is
  room, else joins the last one clicked."
  ([state item] (pin state item nil))
  ([state item cell-index]
   (let [item (grid-item item)
         {:keys [cells focused] :as grid} (:grid state)
         holding (cell-holding state item)]
     (if holding
       (let [shown (brought-forward state holding item)]
         (changed shown (remember-grid shown)))
       (let [placed (cond
                      (and cell-index (contains? cells cell-index)) (with-tab-in grid cell-index item)
                      (< (count cells) grid-limit) (with-new-cell grid item)
                      :else (with-tab-in grid (if (contains? cells focused) focused (dec (count cells))) item))
             pinned-state (-> state
                              (assoc :grid (assoc placed :shown? true))
                              (assoc :menu nil))]
         (changed pinned-state (remember-grid pinned-state)))))))

(defn- side-by-side
  "Puts both in the first two cells, which always sit side by side."
  [grid left-item right-item]
  (let [holding-index (fn [cells item]
                        (first (keep-indexed (fn [index cell] (when (tab-index-of cell item) index)) cells)))
        without-cell (fn [cells index] (into (subvec cells 0 index) (subvec cells (inc index))))
        ;; When both share a cell, the right one leaves it.
        shared (holding-index (:cells grid) left-item)
        cells (if (and shared (tab-index-of (get-in grid [:cells shared]) right-item))
                (:cells (without-tab grid shared (tab-index-of (get-in grid [:cells shared]) right-item)))
                (vec (:cells grid)))
        taken (fn [cells item room?]
                (if-let [index (holding-index cells item)]
                  [(assoc (cells index) :active (tab-index-of (cells index) item)) (without-cell cells index)]
                  (if (or room? (empty? cells))
                    [{:tabs [item] :active 0 :zoom 1.0} cells]
                    (let [{:keys [tabs] :as joined} (first cells)]
                      [(assoc joined :tabs (conj tabs item) :active (count tabs)) (subvec cells 1)]))))
        [left-cell others] (taken cells left-item (< (count cells) grid-limit))
        [right-cell rest-cells] (taken others right-item (<= (+ 2 (count others)) grid-limit))]
    (assoc grid :cells (into [left-cell right-cell] rest-cells) :focused 1 :shown? true)))

(defn- pin-side-by-side [state left-item right-item]
  (let [pinned (-> state
                   (update :grid side-by-side (grid-item left-item) (grid-item right-item))
                   (assoc :menu nil))]
    (changed pinned (remember-grid pinned))))

(defn- pin-beside-preview [state namespace-id {:keys [kind source] :as preview}]
  (let [{opened :state opening :effects} (open-window state preview)
        window (some #(when (and (= kind (:kind %)) (= source (:source %))) %) (:windows opened))]
    (if window
      (let [{pinned :state pinning :effects} (pin-side-by-side opened {:kind :page :id namespace-id} {:kind :window :id (:id window)})]
        {:state pinned
         :effects (into (vec (remove #(= :fly-to-window (first %)) opening)) pinning)})
      {:state opened :effects opening})))

(defn- unpin [state item]
  (let [unpinned (cond-> (-> state
                             (update :grid without-item item)
                             (assoc :menu nil)
                             (released item))
                   (= :repl (:kind item)) (update :repl assoc :open? true :active (:id item) :menu-open? false))]
    (changed unpinned (remember-grid unpinned))))

(defn- select-grid-tab [state cell-index tab-index]
  (let [{:keys [tabs]} (get-in state [:grid :cells cell-index])]
    (if-let [item (get tabs tab-index)]
      (let [selected (brought-forward state cell-index item)]
        (changed selected (remember-grid selected)))
      (unchanged state))))

(defn- close-grid-tab [state cell-index tab-index]
  (if-let [item (get-in state [:grid :cells cell-index :tabs tab-index])]
    (unpin state item)
    (unchanged state)))

(defn- move-grid-tab
  "`to` is a cell's index, or :new."
  [state from tab-index to]
  (let [grid (:grid state)
        cells (:cells grid)
        item (get-in cells [from :tabs tab-index])
        alone? (= 1 (count (get-in cells [from :tabs])))
        moved-grid (cond
                     (nil? item) nil
                     (= :new to) (when (and (< (count cells) grid-limit) (not alone?))
                                   (-> grid (without-tab from tab-index) (with-new-cell item)
                                       (assoc :focused (count cells))))
                     (or (= from to) (not (contains? cells to))) nil
                     :else (let [removed (without-tab grid from tab-index)
                                 ;; An empty cell goes, so later cells move up
                                 ;; one.
                                 target (if (and alone? (> to from)) (dec to) to)]
                             (with-tab-in removed target item)))]
    (if moved-grid
      (let [moved (assoc state :grid moved-grid :menu nil)]
        (changed moved (remember-grid moved)))
      (unchanged (assoc state :menu nil)))))

(defn- focus-grid-cell [state cell-index]
  (if (and (contains? (get-in state [:grid :cells]) cell-index) (not= cell-index (get-in state [:grid :focused])))
    (unchanged (assoc-in state [:grid :focused] cell-index))
    (unchanged state)))

(defn- set-cell-zoom [state cell-index zoom]
  (if (and (get-in state [:grid :cells cell-index]) (number? zoom))
    (let [zoomed (assoc-in state [:grid :cells cell-index :zoom] (valid-zoom zoom))]
      (changed zoomed (remember-grid zoomed)))
    (unchanged state)))

(defn- slide-cell-zoom
  "Remembered once the slider lets go."
  [state cell-index zoom]
  (if (and (get-in state [:grid :cells cell-index]) (number? zoom))
    (unchanged (assoc-in state [:grid :cells cell-index :zoom] (valid-zoom zoom)))
    (unchanged state)))

(defn- step-cell-zoom [state cell-index steps]
  (if-let [{:keys [zoom]} (get-in state [:grid :cells cell-index])]
    (set-cell-zoom state cell-index (stepped-zoom zoom steps))
    (unchanged state)))

(defn- resized-grid [state splits]
  (update-in state [:grid :splits] #(valid-splits (merge (valid-splits %) (select-keys splits [:column :rows])))))

(defn- resize-grid [state splits]
  (let [resized (resized-grid state splits)]
    (changed resized (remember-grid resized))))

(defn- move-cell [state from to]
  (let [cells (vec (get-in state [:grid :cells]))
        focused (get-in state [:grid :focused])]
    (if (and (contains? cells from) (contains? cells to) (not= from to))
      (let [moved (-> state
                      (assoc-in [:grid :cells] (assoc cells from (get cells to) to (get cells from)))
                      (assoc-in [:grid :focused] (condp = focused from to to from focused)))]
        (changed moved (remember-grid moved)))
      (unchanged state))))

(defn- toggle-grid [state]
  (if (seq (get-in state [:grid :cells]))
    (let [toggled (update-in state [:grid :shown?] not)]
      (changed toggled (remember-grid toggled)))
    (unchanged (with-notice state "Pin a page, a window, or a REPL or shell to the grid from its right-click menu or its pin button."))))

(def handlers
  {:open-window open-window
   :close-window close-window
   :move-window move-window
   :set-window-address set-window-address
   :reload-window reload-window
   :reveal-window reveal-window
   :fly-to-window fly-to-window
   :toggle-window-shown toggle-window-shown
   :pick-window-file (fn [state] (changed (assoc state :windows-menu-open? false) (send-effect :view/window-pick-file {})))
   :toggle-windows-menu (fn [state] (unchanged (update state :windows-menu-open? not)))
   :pin pin
   :pin-side-by-side pin-side-by-side
   :pin-beside-preview pin-beside-preview
   :unpin unpin
   :toggle-grid toggle-grid
   :preview-grid-splits (fn [state splits] (unchanged (resized-grid state splits)))
   :set-grid-splits resize-grid
   :move-cell move-cell
   :select-grid-tab select-grid-tab
   :close-grid-tab close-grid-tab
   :move-grid-tab move-grid-tab
   :focus-grid-cell focus-grid-cell
   :set-cell-zoom set-cell-zoom
   :slide-cell-zoom slide-cell-zoom
   :step-cell-zoom step-cell-zoom})

(defn- take-content
  "A model has no frame to say what went wrong in, so a notice does, until
  the next one comes."
  [state {:keys [id error] :as message}]
  (let [window (window-of state id)
        notice #(str (window-title window) ": " %)
        earlier-error (get-in state [:window-contents id :error])
        shown (cond-> state
                window (assoc-in [:window-contents id] (dissoc message :type :id :protocol/version)))]
    (unchanged (cond-> shown
                 (and earlier-error (model? window)) (update :notices #(vec (remove #{(notice earlier-error)} %)))
                 (and error (model? window)) (with-notice (notice error))))))

(def message-handlers
  {:host/window take-content
   :host/open-window open-window})
