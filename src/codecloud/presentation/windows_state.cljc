(ns codecloud.presentation.windows-state
  "Windows beside the cloud, and the grid pinning pages, windows, and
  sessions to the screen in up to four cells laid out like VS Code's editor
  groups, each with tabs and a zoom of its own."
  (:require [clojure.string :as string]
            [codecloud.presentation.handling :refer [changed send-effect unchanged with-notice]]
            [codecloud.presentation.zoom :as zoom-math]))

;; Windows

(def window-sizes
  "Each kind of window's size in CSS pixels, [width height], shown one to
  one when the cloud's code shows at the editor's size."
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
   "png" :image "jpg" :image "jpeg" :image "gif" :image "webp" :image "svg" :image "avif" :image "bmp" :image})

(def file-extensions
  "Extensions of the files a window shows."
  (sort (keys kinds-by-extension)))

(defn file-kind
  "The kind of window that shows `file-path`, by its extension, or nil
  when no window shows such files."
  [file-path]
  (let [file-name (last (string/split (or file-path "") #"[/\\]"))
        dot (string/last-index-of file-name ".")]
    (when (and dot (pos? dot))
      (get kinds-by-extension (string/lower-case (subs file-name (inc dot)))))))

(defn- parse-number [digits]
  #?(:clj (Long/parseLong digits) :cljs (js/parseInt digits 10)))

(defn web-address
  "`text` as a web address, adding http:// to a bare host and port such as
  localhost:1971, and reading a port alone, such as 1971 or :1971 and any
  path after it, as this computer's, or nil when it names no web page."
  [text]
  (let [trimmed (string/trim (or text ""))
        [_ port-digits path] (re-matches #":?(\d{1,5})(/\S*)?" trimmed)
        most-port 65535]
    (cond
      (re-matches #"(?i)https?://\S+" trimmed) trimmed
      port-digits (let [port (parse-number port-digits)]
                    (when (<= 1 port most-port)
                      (str "http://localhost:" port path)))
      (re-matches #"[\w.\-]+(:\d+)?(/\S*)?" trimmed) (str "http://" trimmed)
      :else nil)))

(defn window-title [{:keys [kind source]}]
  (if (= :web kind)
    (string/replace (or source "") #"(?i)^https?://" "")
    (last (string/split (or source "") #"/"))))

(defn window-label
  "A window's name in a label from afar, a web page's host or a file's
  name, short enough to stand among the labels of pages."
  [{:keys [kind] :as window}]
  (cond-> (window-title window)
    (= :web kind) (-> (string/split #"[/?#]") first)))

(defn- next-window-id [windows]
  (let [numbers (keep #(some-> (re-matches #"window-(\d+)" (str (:id %))) second parse-number) windows)]
    (str "window-" (inc (reduce max 0 numbers)))))

(defn- offset? [value]
  (and (vector? value) (= 3 (count value)) (every? number? value)))

(defn valid-windows
  "The windows a host remembered, keeping each one well formed and the
  first of any id, else none."
  [remembered]
  (if (sequential? remembered)
    (->> remembered
         (filter (fn [{:keys [id kind source]}]
                   (and (string? id) (contains? window-sizes kind) (string? source) (not (string/blank? source)))))
         (map (fn [{:keys [offset hidden?] :as window}]
                (cond-> (select-keys window [:id :kind :source])
                  (offset? offset) (assoc :offset offset)
                  (true? hidden?) (assoc :hidden? true))))
         (reduce (fn [kept window] (if (some #(= (:id window) (:id %)) kept) kept (conj kept window))) []))
    []))

(defn window-of [state window-id]
  (some #(when (= window-id (:id %)) %) (:windows state)))

(defn home-positions
  "Where each window floats until moved, as least and most corners, in a row
  from the right of the cloud's box at its middle height and depth,
  `units-per-pixel` world units per CSS pixel and `gap` apart."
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
  "Most cells the grid holds. A cell holds any number of tabs and shows
  one of them."
  4)

(def zoom-limits
  "The least and the most a cell magnifies what it shows, where 1 shows it
  at the editor's size."
  (let [{:keys [least most]} zoom-math/magnification-percents]
    [(/ least 100.0) (/ most 100.0)]))

(def even-splits
  "Where the borders between cells stand until moved: the column border as a
  share of the grid's width, and each column's row border as a share of its
  height."
  {:column 0.5 :rows [0.5 0.5]})

(defn- valid-share
  "`share` kept between a fifth and four fifths, so no cell shrinks past
  use, or `fallback` when `share` is no number."
  [share fallback]
  (let [least 0.2
        most 0.8]
    (if (number? share) (min most (max least share)) fallback)))

(defn valid-splits
  "`splits` kept within bounds. Splits remembered from before each column
  had a border of its own carry one :row share, which both columns take."
  [splits]
  (let [splits (if (map? splits) splits {})
        rows (when (sequential? (:rows splits)) (vec (:rows splits)))
        row-share (fn [index]
                    (valid-share (if (number? (get rows index)) (get rows index) (:row splits))
                                 (get-in even-splits [:rows index])))]
    {:column (valid-share (:column splits) (:column even-splits))
     :rows [(row-share 0) (row-share 1)]}))

(defn valid-zoom
  "`zoom` kept within zoom-limits, or 1 when it is no number."
  [zoom]
  (let [[least most] zoom-limits]
    (double (if (number? zoom) (min most (max least zoom)) 1))))

(defn stepped-zoom
  "The zoom `steps` steps of a cell's buttons above `zoom`, or below for
  negative steps, on a multiple of a step and kept within zoom-limits."
  [zoom steps]
  (let [steps-per-unit (/ 100 (:step zoom-math/magnification-percents))]
    (valid-zoom (/ (+ (Math/round (double (* steps-per-unit (valid-zoom zoom)))) steps) (double steps-per-unit)))))

(defn- item-key
  "What tells one thing in the grid from another, its kind and id."
  [item]
  [(:kind item) (:id item)])

(defn grid-item
  "A page, window, or session as a grid tab holds it. A session's tab keeps
  whether it is a shell, so a new one can take its place."
  [{:keys [kind id session]}]
  (cond-> {:kind kind :id id}
    (= :repl kind) (assoc :session (if (= :shell session) :shell :repl))))

(defn- valid-tab
  "`tab` as the grid holds it when it names a page, a window among
  `window-ids`, or a session, else nil."
  [tab window-ids]
  (let [{:keys [kind id]} (when (map? tab) tab)]
    (when (and (string? id)
               (case kind
                 (:page :repl) true
                 :window (contains? window-ids id)
                 false))
      (grid-item tab))))

(defn- valid-cell
  "A remembered cell made well formed: its valid tabs not among `seen`, its
  active tab and zoom in range, or nil when no tab is left. A cell from
  before tabs, holding one page or window, becomes a cell of one tab."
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
  "The grid a host remembered, keeping cells of pages, of `windows`, and of
  sessions, each thing in one cell only and at most `grid-limit` cells,
  and where its borders stood."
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

(defn shown-cells
  "The grid's cells while it shows, else none."
  [{:keys [grid]}]
  (if (:shown? grid) (:cells grid) []))

(defn- shown-ids
  "Ids of the things of `kind` the shown grid shows, each cell's active
  tab."
  [state kind]
  (into #{} (keep (fn [cell] (let [{item-kind :kind :keys [id]} (active-item cell)] (when (= kind item-kind) id))))
        (shown-cells state)))

(defn pinned-page-ids
  "Ids of the pages the shown grid shows, which leave the cloud while they
  show there. A page on a tab not shown stays in the cloud."
  [state]
  (shown-ids state :page))

(defn shown-session-ids
  [state]
  (shown-ids state :repl))

(defn cell-holding
  "Index of the cell holding `item` among its tabs, or nil."
  [state item]
  (first (keep-indexed (fn [index {:keys [tabs]}] (when (some #(= (item-key item) (item-key %)) tabs) index))
                       (get-in state [:grid :cells]))))

(defn pinned? [state item]
  (some? (cell-holding state item)))

(defn- tab-index-of [cell item]
  (first (keep-indexed (fn [index tab] (when (= (item-key item) (item-key tab)) index)) (:tabs cell))))

(defn- split-sizes
  "The widths of the two columns of `area` and the heights of each column's
  cells, `gap` pixels apart, with the borders at the shares :column and
  :rows give."
  [{:keys [width height]} gap {:keys [column rows]}]
  (let [left-width (* column (- width gap))
        [left-upper right-upper] (map #(* % (- height gap)) rows)]
    {:left-width left-width
     :right-width (- width gap left-width)
     :left-heights [left-upper (- height gap left-upper)]
     :right-heights [right-upper (- height gap right-upper)]}))

(defn cell-rectangles
  "Screen rectangles {:left :top :width :height} of `cell-count` cells
  filling `area`, `gap` pixels apart and split where `splits` says: one
  cell, two side by side, one beside two stacked, or two columns of two."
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
  "The gaps between cells laid out as cell-rectangles lays them, each {:axis
  :left :top :width :height}: :column for the gap between columns, and :row
  for a gap within one column, with its :column-index."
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
  "The share of `area` that screen point [x y] puts a border on `axis` at,
  across the width for :column and down the height for :row."
  [axis {:keys [left top width height]} gap [x y]]
  (valid-share (if (= :column axis)
                 (/ (- x left (* 0.5 gap)) (- width gap))
                 (/ (- y top (* 0.5 gap)) (- height gap)))
               0.5))

(defn moved-splits
  "The splits after the border `border` names moved to `share`: the
  border between columns, or the one between the rows of its column."
  [splits {:keys [axis column-index]} share]
  (let [current (valid-splits splits)]
    (valid-splits (if (= :column axis)
                    (assoc current :column share)
                    (assoc-in current [:rows column-index] share)))))

;; Changes

(defn- remember-windows [state]
  (send-effect :view/save-preference {:key :windows :value (mapv #(select-keys % [:id :kind :source :offset :hidden?])
                                                                (:windows state))}))

(defn- with-window-hidden
  "The state with window `window-id` hidden from the cloud, or shown in it
  again, as `hidden?` says. A hidden window stays open, and in the grid
  when pinned there."
  [state window-id hidden?]
  (update state :windows (fn [windows]
                           (mapv #(cond
                                    (not= window-id (:id %)) %
                                    hidden? (assoc % :hidden? true)
                                    :else (dissoc % :hidden?))
                                 windows))))

(defn remember-grid
  "Has the host remember the grid, without the cell last clicked, which
  matters only while the view stays open."
  [state]
  (send-effect :view/save-preference {:key :grid :value (dissoc (:grid state) :focused)}))

(defn- load-request [{:keys [id kind source]}]
  (send-effect :view/window-open {:id id :kind kind :source source}))

(defn restored
  "The state with the windows and grid the host remembered, and requests
  for what the windows without content show. Settings sent again leave
  loaded windows as they are."
  [state {:keys [windows grid]}]
  (let [kept-windows (valid-windows windows)
        kept-grid (valid-grid grid kept-windows)
        focused (get-in state [:grid :focused])
        restored-state (assoc state :windows kept-windows
                              :grid (cond-> kept-grid
                                      (and focused (< focused (count (:cells kept-grid)))) (assoc :focused focused)))]
    (apply changed restored-state (map load-request (remove #(contains? (:window-contents state) (:id %)) kept-windows)))))

(defn open-window
  "Opens a window on `source` of `kind`, a path relative to the cloud's
  folder or a web address, and flies to it, or flies to the window
  already showing it."
  [state {:keys [kind source]}]
  (let [shown-source (if (= :web kind) (web-address source) source)
        existing (some #(when (and (= kind (:kind %)) (= shown-source (:source %))) %) (:windows state))]
    (cond
      (or (not (contains? window-sizes kind)) (string/blank? shown-source))
      (unchanged (with-notice state (str "CodeCloud cannot show " (pr-str (or source "")) " in a window.")))

      existing (let [shown (-> state (assoc :windows-menu-open? false) (with-window-hidden (:id existing) false))]
                 (changed shown (when (:hidden? existing) (remember-windows shown)) [:fly-to-window (:id existing)]))

      :else (let [window {:id (next-window-id (:windows state)) :kind kind :source shown-source}
                  opened (-> state (update :windows conj window) (assoc :windows-menu-open? false))]
              (changed opened (remember-windows opened) (load-request window) [:fly-to-window (:id window)])))))

(defn- without-tab
  "`grid` without the tab at `tab-index` of the cell at `cell-index`,
  showing the tab that takes its place. A cell left with no tab goes, and
  the grid hides once no cell is left."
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

(defn- without-item
  "`grid` without `item`'s tab, wherever it is."
  [grid item]
  (if-let [cell-index (first (keep-indexed (fn [index cell] (when (tab-index-of cell item) index)) (:cells grid)))]
    (without-tab grid cell-index (tab-index-of (get-in grid [:cells cell-index]) item))
    grid))

(defn forget-item
  "The state without `item` in the grid, as when the session a tab shows
  closed."
  [state item]
  (update state :grid without-item item))

(defn replace-item
  "The state with `replacement` in the grid's tab that holds `item`, as
  when a new session takes the place of one that ended with VS Code."
  [state item replacement]
  (update-in state [:grid :cells]
             (fn [cells]
               (mapv (fn [cell] (update cell :tabs (fn [tabs] (mapv #(if (= (item-key item) (item-key %)) (grid-item replacement) %) tabs))))
                     cells))))

(defn- with-new-cell [grid item]
  (update grid :cells (fnil conj []) {:tabs [item] :active 0 :zoom 1.0}))

(defn- with-tab-in
  "`grid` with `item` added as the shown tab of the cell at `cell-index`,
  which becomes the cell last clicked."
  [grid cell-index item]
  (-> grid
      (update-in [:cells cell-index] (fn [{:keys [tabs] :as cell}] (assoc cell :tabs (conj tabs item) :active (count tabs))))
      (assoc :focused cell-index)))

(defn- released
  "The state once `item` no longer shows in the grid: a page edited there
  takes its columns in the cloud back."
  [state item]
  (cond-> state
    (and (= :page (:kind item)) (= (:id item) (get-in state [:editing :namespace-id])))
    (assoc-in [:editing :columns] nil)))

(defn close-window [state window-id]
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

(defn show-web-page
  "Opens a window on web address `address` and flies to it, or loads the
  page again in the window already showing it, so a server started again
  shows afresh."
  [state address]
  (if-let [{:keys [id]} (some #(when (and (= :web (:kind %)) (= address (:source %))) %) (:windows state))]
    (let [{reloaded :state reload-effects :effects} (reload-window state id)]
      (apply changed reloaded (conj reload-effects [:fly-to-window id])))
    (open-window state {:kind :web :source address})))

(defn- toggle-window-shown [state window-id]
  (if-let [{:keys [hidden?]} (window-of state window-id)]
    (let [toggled (with-window-hidden state window-id (not hidden?))]
      (changed toggled (remember-windows toggled)))
    (unchanged state)))

(defn- fly-to-window
  "Flies to window `window-id`, showing it in the cloud first when it was
  hidden there."
  [state window-id]
  (let [closed (assoc state :windows-menu-open? false :menu nil)]
    (if (:hidden? (window-of state window-id))
      (let [shown (with-window-hidden closed window-id false)]
        (changed shown (remember-windows shown) [:fly-to-window window-id]))
      (changed closed [:fly-to-window window-id]))))

(defn- reveal-window [state window-id]
  (if-let [{:keys [kind source]} (window-of state window-id)]
    (changed (assoc state :menu nil) (send-effect :view/window-reveal {:kind kind :source source}))
    (unchanged state)))

(defn- brought-forward
  "The state showing the grid with `item`, held by the cell at
  `cell-index`, as that cell's shown tab."
  [state cell-index item]
  (let [cell (get-in state [:grid :cells cell-index])
        previous (active-item cell)]
    (-> state
        (assoc-in [:grid :cells cell-index :active] (tab-index-of cell item))
        (update :grid assoc :shown? true :focused cell-index)
        (assoc :menu nil)
        (cond-> (not= (item-key previous) (item-key item)) (released previous)))))

(defn pin
  "Pins a page, window, or session to the grid and shows it. With
  `cell-index` it joins that cell as a tab; otherwise it takes a new cell
  while room lasts, else a tab of the cell last clicked or the last cell."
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
  "`grid` with `left-item` and `right-item` shown in its first two cells,
  which sit side by side however many cells there are. Each stays in the
  cell holding it, else takes a cell of its own while the grid has room,
  else joins the first other cell as its shown tab. The other cells follow
  in their order."
  [grid left-item right-item]
  (let [holding-index (fn [cells item]
                        (first (keep-indexed (fn [index cell] (when (tab-index-of cell item) index)) cells)))
        without-cell (fn [cells index] (into (subvec cells 0 index) (subvec cells (inc index))))
        ;; Two items sharing a cell part, the right one leaving it.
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

(defn- pin-side-by-side
  "Pins `left-item` and `right-item` side by side in the grid, such as a
  file and its preview."
  [state left-item right-item]
  (let [pinned (-> state
                   (update :grid side-by-side (grid-item left-item) (grid-item right-item))
                   (assoc :menu nil))]
    (changed pinned (remember-grid pinned))))

(defn- pin-beside-preview
  "Pins page `namespace-id` beside the preview of its file, opening the
  preview first when no window shows it."
  [state namespace-id {:keys [kind source] :as preview}]
  (let [{opened :state opening :effects} (open-window state preview)
        window (some #(when (and (= kind (:kind %)) (= source (:source %))) %) (:windows opened))]
    (if window
      (let [{pinned :state pinning :effects} (pin-side-by-side opened {:kind :page :id namespace-id} {:kind :window :id (:id window)})]
        {:state pinned
         :effects (into (vec (remove #(= :fly-to-window (first %)) opening)) pinning)})
      {:state opened :effects opening})))

(defn unpin
  "Takes a page, window, or session out of the grid. A page edited there
  keeps its caret and takes its columns in the cloud back, and a session
  shows in the REPL pane again."
  [state item]
  (let [unpinned (cond-> (-> state
                             (update :grid without-item item)
                             (assoc :menu nil)
                             (released item))
                   (= :repl (:kind item)) (update :repl assoc :open? true :active (:id item) :menu-open? false))]
    (changed unpinned (remember-grid unpinned))))

(defn- select-grid-tab
  "Shows the tab at `tab-index` in the cell at `cell-index`, which becomes
  the cell last clicked."
  [state cell-index tab-index]
  (let [{:keys [tabs]} (get-in state [:grid :cells cell-index])]
    (if-let [item (get tabs tab-index)]
      (let [selected (brought-forward state cell-index item)]
        (changed selected (remember-grid selected)))
      (unchanged state))))

(defn- close-grid-tab
  "Takes the tab at `tab-index` of the cell at `cell-index` out of the
  grid, sending what it showed back to the cloud or to the REPL pane."
  [state cell-index tab-index]
  (if-let [item (get-in state [:grid :cells cell-index :tabs tab-index])]
    (unpin state item)
    (unchanged state)))

(defn- move-grid-tab
  "Moves the tab at `tab-index` of the cell at `from` to the cell at `to`,
  where it shows, or with `to` :new to a cell of its own while the grid
  has room and the tab has company in its cell."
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
                                 ;; A cell left empty goes, so a later cell moves up one.
                                 target (if (and alone? (> to from)) (dec to) to)]
                             (with-tab-in removed target item)))]
    (if moved-grid
      (let [moved (assoc state :grid moved-grid :menu nil)]
        (changed moved (remember-grid moved)))
      (unchanged (assoc state :menu nil)))))

(defn- focus-grid-cell
  "Marks the cell at `cell-index` as the one last clicked, where pins go
  once the grid is full."
  [state cell-index]
  (if (and (contains? (get-in state [:grid :cells]) cell-index) (not= cell-index (get-in state [:grid :focused])))
    (unchanged (assoc-in state [:grid :focused] cell-index))
    (unchanged state)))

(defn- set-cell-zoom
  "Sets how much the cell at `cell-index` magnifies what it shows, kept
  within zoom-limits."
  [state cell-index zoom]
  (if (and (get-in state [:grid :cells cell-index]) (number? zoom))
    (let [zoomed (assoc-in state [:grid :cells cell-index :zoom] (valid-zoom zoom))]
      (changed zoomed (remember-grid zoomed)))
    (unchanged state)))

(defn- slide-cell-zoom
  "Shows the cell at `cell-index` at `zoom` while a slider moves, kept
  within zoom-limits and remembered once the slider lets go."
  [state cell-index zoom]
  (if (and (get-in state [:grid :cells cell-index]) (number? zoom))
    (unchanged (assoc-in state [:grid :cells cell-index :zoom] (valid-zoom zoom)))
    (unchanged state)))

(defn- step-cell-zoom
  "Zooms the cell at `cell-index` in by `steps` tenths, or out for
  negative steps."
  [state cell-index steps]
  (if-let [{:keys [zoom]} (get-in state [:grid :cells cell-index])]
    (set-cell-zoom state cell-index (stepped-zoom zoom steps))
    (unchanged state)))

(defn- resized-grid
  "The state with the borders `splits` names moved, :column, :rows, or
  both."
  [state splits]
  (update-in state [:grid :splits] #(valid-splits (merge (valid-splits %) (select-keys splits [:column :rows])))))

(defn- resize-grid [state splits]
  (let [resized (resized-grid state splits)]
    (changed resized (remember-grid resized))))

(defn- move-cell
  "Trades the places of the cells at indices `from` and `to`, so a cell
  dragged onto another takes its place."
  [state from to]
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
   :close-windows-menu (fn [state] (unchanged (assoc state :windows-menu-open? false)))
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

(def message-handlers
  "Handlers of the host's window messages, by type."
  {:host/window (fn [state {:keys [id] :as message}]
                  (unchanged (if (window-of state id)
                               (assoc-in state [:window-contents id] (dissoc message :type :id :protocol/version))
                               state)))
   :host/open-window (fn [state message] (open-window state message))})
