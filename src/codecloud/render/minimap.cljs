(ns codecloud.render.minimap
  "Every page's minimap in one texture, so all pages draw in few calls. A
  row of code takes seventeen texels: its runs, its extent, and its change
  marks."
  (:require ["three" :as three]
            [codecloud.languages.runs :as runs]
            [codecloud.presentation.line-marks :as line-marks]
            [codecloud.presentation.table-rows :as table-rows]))

(def ^:private extent-slot runs/runs-per-row)

(def ^:private marks-slot (inc extent-slot))

(def slots-per-line
  "Texels for a row of code."
  (inc marks-slot))

(def lines-per-texture-row
  "As many as fit the width every graphics card takes."
  (quot 2048 slots-per-line))

(def ^:private table-width (* slots-per-line lines-per-texture-row))

(def ^:private bytes-per-texture-row (* 4 table-width))

;; The shared table

(defn- table-texture [bytes texture-rows on-upload]
  (let [^js texture (three/DataTexture. bytes table-width texture-rows three/RGBAFormat three/UnsignedByteType)]
    (set! (.-magFilter texture) three/NearestFilter)
    (set! (.-minFilter texture) three/NearestFilter)
    (set! (.-generateMipmaps texture) false)
    (set! (.-onUpdate texture) on-upload)
    (set! (.-needsUpdate texture) true)
    texture))

(defn- with-room-for! [{:keys [uniform room]} texture-rows]
  (let [{:keys [size]} @room
        bytes (js/Uint8Array. (* bytes-per-texture-row texture-rows))]
    (when-let [^js previous (.-value uniform)]
      (.set bytes (.. previous -image -data))
      (.dispose previous))
    (set! (.-value uniform) (table-texture bytes texture-rows #(swap! room assoc :uploaded? true)))
    (swap! room #(-> %
                     (assoc :uploaded? false :size texture-rows)
                     (update :free table-rows/given-back size (- texture-rows size))))))

(defn create-table
  "Grows up to `most-texture-rows`."
  [most-texture-rows]
  (let [first-texture-rows 256
        table {:uniform #js {:value nil}
               ;; :size and :free count texture rows. Parts can't be sent
               ;; until the card holds the whole texture.
               :room (atom {:size 0 :free (sorted-map) :uploaded? false :full? false})
               :most-texture-rows most-texture-rows}]
    (with-room-for! table first-texture-rows)
    table))

(defn- take-texture-rows!
  "The first row, or nil when the table can't grow for them."
  [{:keys [room most-texture-rows] :as table} wanted]
  (let [{:keys [free size]} @room]
    (if-let [[start remaining] (table-rows/taken free wanted)]
      (do (swap! room assoc :free remaining)
          start)
      (when (< size most-texture-rows)
        (with-room-for! table (min most-texture-rows (* 2 size)))
        (recur table wanted)))))

(defn full?
  "A page found no room."
  [{:keys [room]}]
  (:full? @room))

(defn made-room!
  "Lets pages without a minimap try again."
  [{:keys [room]}]
  (swap! room assoc :full? false))

(defn send-again!
  "The whole table, to a graphics card that lost it."
  [{:keys [uniform room]}]
  (swap! room assoc :uploaded? false)
  (.clearUpdateRanges ^js (.-value uniform)))

(defn release! [{:keys [room]} {:keys [first-row texture-rows]}]
  (when first-row
    (swap! room update :free table-rows/given-back first-row texture-rows)))

(defn- minimap-of
  "{:first-row :texture-rows}, empty when there is no room. `write!` fills
  the bytes it is given."
  [{:keys [uniform room] :as table} line-count write!]
  (let [texture-rows (js/Math.ceil (/ (max 1 line-count) lines-per-texture-row))]
    (if-let [first-row (take-texture-rows! table texture-rows)]
      (let [^js texture (.-value uniform)
            start (* bytes-per-texture-row first-row)
            bytes (.subarray (.. texture -image -data) start (+ start (* bytes-per-texture-row texture-rows)))]
        (.fill bytes 0)
        (write! bytes)
        (when (:uploaded? @room)
          (dotimes [texture-row texture-rows]
            (.addUpdateRange texture (+ start (* bytes-per-texture-row texture-row)) bytes-per-texture-row)))
        (set! (.-needsUpdate texture) true)
        {:first-row first-row :texture-rows texture-rows})
      (do (swap! room assoc :full? true)
          {}))))

;; Writing rows of code

(defn- write-texel!
  ([data index red green blue] (write-texel! data index red green blue 255))
  ([^js data index red green blue alpha]
   (let [byte-cap 255]
     (aset data index (min byte-cap red))
     (aset data (+ index 1) (min byte-cap green))
     (aset data (+ index 2) (min byte-cap blue))
     (aset data (+ index 3) (min byte-cap alpha)))))

(defn- slot-index [line-index slot]
  (* 4 (+ (* slots-per-line line-index) slot)))

(def ^:private kind-numbers
  (zipmap line-marks/kinds (iterate inc 1)))

(defn- write-line!
  "The runs, where the code starts and ends, then the marks."
  [data line-index line-runs {:keys [change change-span gap-before gap-after]}]
  (let [seam-kinds-apart 4]
    (doseq [[slot [start length kind-index]] (map-indexed vector line-runs)]
      (write-texel! data (slot-index line-index slot) start length kind-index))
    (when (seq line-runs)
      (let [[first-start] (first line-runs)
            [last-start last-length] (peek line-runs)]
        (write-texel! data (slot-index line-index extent-slot) first-start (+ last-start last-length) 0)))
    (when (or change gap-before gap-after)
      (let [[span-start span-end] change-span]
        (write-texel! data (slot-index line-index marks-slot)
                      (get kind-numbers change 0)
                      (+ (get kind-numbers gap-before 0) (* seam-kinds-apart (get kind-numbers gap-after 0)))
                      (or span-start 0)
                      (or span-end 0))))))

(defn of-lines
  "`line-count` covers the page, even past `lines`."
  [table lines line-count code-characters]
  (minimap-of table
              (max line-count (count lines))
              (fn [data]
                (doseq [[line-index {:keys [tokens] :as line}] (map-indexed vector lines)]
                  (write-line! data line-index (runs/row-runs tokens code-characters runs/runs-per-row) line)))))

(defn- write-host-rows!
  "Returns the row after the last."
  [data first-line rows-text]
  (let [text-length (count rows-text)]
    (loop [index 0
           line first-line]
      (if (>= index text-length)
        line
        (let [run-count (runs/number-at rows-text index)
              first-slot (slot-index line 0)
              runs-end (+ index 1 (* 3 run-count))]
          (loop [run-index (inc index)
                 texel first-slot]
            (when (< run-index runs-end)
              (write-texel! data texel
                            (runs/number-at rows-text run-index)
                            (runs/number-at rows-text (+ run-index 1))
                            (runs/number-at rows-text (+ run-index 2)))
              (recur (+ run-index 3) (+ texel 4))))
          (when (pos? run-count)
            (write-texel! data (slot-index line extent-slot)
                          (runs/number-at rows-text (inc index))
                          (+ (runs/number-at rows-text (- runs-end 3)) (runs/number-at rows-text (- runs-end 2)))
                          0))
          (recur runs-end (inc line)))))))

(defn of-host-rows
  "From the rows the host worked out. `heading-tokens` gives the line
  naming a file, on a page of several."
  [table files line-count code-characters heading-tokens]
  (let [headings? (> (count files) 1)]
    (minimap-of table
                line-count
                (fn [data]
                  (reduce (fn [line {:keys [minimap-rows] :as file}]
                            (when headings?
                              (write-line! data line (runs/row-runs (heading-tokens file) code-characters runs/runs-per-row) nil))
                            (write-host-rows! data (cond-> line headings? inc) minimap-rows))
                          0
                          files)))))
