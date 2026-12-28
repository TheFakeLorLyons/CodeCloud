(ns codecloud.render.labels
  "Names of distant pages and folders, at a fixed size on screen. Important
  ones place first, and any that overlap wait."
  (:require [codecloud.render.dom :as dom]))

(defn create-labels [^js container]
  (let [root (dom/element [:div.label-layer {:aria-hidden "true"}])]
    (.prepend container root)
    {:root root
     :by-key (atom {})
     :free (atom [])}))

(defn- estimated-size
  "From its length, since measuring would force a layout."
  [{:keys [badge prefix leaf kind]}]
  (let [[character-pixels height] (if (= :folder kind) [7.6 21] [6.9 18])
        side-padding 12
        badge-padding 10]
    [(+ side-padding
        (* character-pixels (+ (count badge) (count prefix) (count leaf)))
        (if badge badge-padding 0))
     height]))

(def ^:private label-limit 90)

(defn- overlaps-any?
  "`boxes` holds four numbers for each."
  [^js/Float64Array boxes box-count left right top bottom]
  (loop [index 0]
    (cond
      (>= index (* 4 box-count)) false
      (and (< left (aget boxes (+ index 1))) (< (aget boxes index) right)
           (< top (aget boxes (+ index 3))) (< (aget boxes (+ index 2)) bottom)) true
      :else (recur (+ index 4)))))

(defn- most-important-first
  "Labels already shown get a head start, against flicker."
  [candidates shown]
  (let [keep-bonus 1.6
        weighed (into-array (map (fn [{{label-key :key} :label :keys [priority] :as candidate}]
                                   #js {:candidate candidate
                                        :weight (* priority (if (contains? shown label-key) keep-bonus 1))})
                                 candidates))]
    (.sort weighed (fn [^js first-label ^js second-label] (- (.-weight second-label) (.-weight first-label))))
    weighed))

(defn- place [candidates clear? shown]
  (let [^js ordered (most-important-first candidates shown)
        boxes (js/Float64Array. (* 4 label-limit))]
    (loop [index 0
           placed []]
      (if (or (>= index (.-length ordered)) (>= (count placed) label-limit))
        placed
        (let [{:keys [label x y] :as candidate} (.-candidate ^js (aget ordered index))
              [width height] (estimated-size label)
              left (- x (/ width 2))
              right (+ x (/ width 2))
              top (- y height)]
          (if (or (overlaps-any? boxes (count placed) left right top y) (not (clear? candidate)))
            (recur (inc index) placed)
            (do (.set boxes #js [left right top y] (* 4 (count placed)))
                (recur (inc index) (conj placed candidate)))))))))

(defn- label-element []
  (dom/element [:span.cloud-label [:span.label-badge ""] [:span.label-prefix ""] [:span.label-leaf ""]]))

(defn- show-content! [^js element {:keys [kind badge prefix leaf]}]
  (dom/set-text! (dom/find-in element ".label-badge") (or badge ""))
  (dom/set-text! (dom/find-in element ".label-prefix") prefix)
  (dom/set-text! (dom/find-in element ".label-leaf") leaf)
  (.setAttribute element "class" (str "cloud-label is-" (name kind))))

(defn update-labels!
  "`candidates` are {:label :x :y :depth :priority}, a label being {:key
  :kind :badge :prefix :leaf :classes}."
  [{:keys [^js root by-key free]} {:keys [candidates clear?]}]
  (let [shown @by-key
        placed (place candidates clear? shown)
        placed-keys (set (map (comp :key :label) placed))
        assigned (reduce (fn [assigned {:keys [x y] {label-key :key :keys [classes] :as label} :label}]
                           (let [{existing :element shown-label :label} (get shown label-key)
                                 ^js element (or existing
                                                 (let [reused (peek @free)]
                                                   (when reused (swap! free pop))
                                                   reused)
                                                 (let [created (label-element)]
                                                   (.appendChild root created)
                                                   created))]
                             (when (not= label shown-label)
                               (show-content! element label))
                             (when-not existing
                               (set! (.. element -style -display) ""))
                             (doseq [[class-name present?] classes]
                               (dom/toggle-class! element class-name present?))
                             (set! (.. element -style -transform) (dom/translation x y))
                             (assoc assigned label-key {:element element :label label})))
                         {}
                         placed)]
    (doseq [[label-key {:keys [^js element]}] shown
            :when (not (contains? placed-keys label-key))]
      (set! (.. element -style -display) "none")
      (swap! free conj element))
    (reset! by-key assigned)))
