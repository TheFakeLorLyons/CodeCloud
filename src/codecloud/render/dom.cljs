(ns codecloud.render.dom
  "Builds DOM from hiccup. Panels build once and change in place, which
  keeps the focus."
  (:require [clojure.string :as string]))

(def ^:private svg-tags
  #{"svg" "path" "circle" "line" "polyline" "polygon" "rect" "g" "ellipse"})

(defn- parse-tag [tag]
  (let [[tag-name & qualifiers] (string/split (name tag) #"(?=[#.])")]
    {:tag-name tag-name
     :id (some #(when (string/starts-with? % "#") (subs % 1)) qualifiers)
     :classes (keep #(when (string/starts-with? % ".") (subs % 1)) qualifiers)}))

(defn- class-string [class-value]
  (if (sequential? class-value)
    (string/join " " (remove nil? class-value))
    (str class-value)))

(defn- set-attribute! [^js node attribute-key value]
  (let [attribute-name (name attribute-key)]
    (cond
      (or (nil? value) (false? value)) nil
      (= :style attribute-key) (doseq [[style-key style-value] value]
                                 (.setProperty (.-style node) (name style-key) (str style-value)))
      (= :class attribute-key) (.setAttribute node "class" (class-string value))
      (string/starts-with? attribute-name "on-") (.addEventListener node (subs attribute-name 3) value)
      (true? value) (.setAttribute node attribute-name "")
      :else (.setAttribute node attribute-name (str value)))))

(defn element
  "Sequences become fragments, and DOM nodes pass through."
  [hiccup]
  (cond
    (nil? hiccup) nil
    (string? hiccup) (js/document.createTextNode hiccup)
    (number? hiccup) (js/document.createTextNode (str hiccup))
    (instance? js/Node hiccup) hiccup
    (seq? hiccup) (let [fragment (js/document.createDocumentFragment)]
                    (doseq [child hiccup]
                      (when-let [child-node (element child)]
                        (.appendChild fragment child-node)))
                    fragment)
    :else (let [[tag & remaining] hiccup
                [attributes children] (if (map? (first remaining))
                                        [(first remaining) (rest remaining)]
                                        [{} remaining])
                {:keys [tag-name id classes]} (parse-tag tag)
                svg-namespace "http://www.w3.org/2000/svg"
                ^js node (if (contains? svg-tags tag-name)
                           (js/document.createElementNS svg-namespace tag-name)
                           (js/document.createElement tag-name))]
            (when id (.setAttribute node "id" id))
            (when (seq classes)
              (.setAttribute node "class" (string/join " " (concat classes (when (:class attributes)
                                                                            [(class-string (:class attributes))])))))
            (doseq [[attribute-key value] (if (seq classes) (dissoc attributes :class) attributes)]
              (set-attribute! node attribute-key value))
            (doseq [child children]
              (when-let [child-node (element child)]
                (.appendChild node child-node)))
            node)))

(defn pooled-element!
  "`pool` is an atom holding a vector. Builds from `hiccup` only when it
  holds too few."
  [^js parent pool index hiccup]
  (or (get @pool index)
      (let [^js node (element hiccup)]
        (.appendChild parent node)
        (swap! pool conj node)
        node)))

(defn fit-height! [^js text-area tallest-pixels]
  (set! (.. text-area -style -height) "auto")
  (let [text-height (.-scrollHeight text-area)]
    ;; There is none while the area isn't on screen, as when a tour opens.
    (when (pos? text-height)
      (set! (.. text-area -style -height) (str (min tallest-pixels text-height) "px")))))

(defn replace-children! [^js parent hiccup]
  (set! (.-textContent parent) "")
  (when-let [built (element hiccup)]
    (.appendChild parent built))
  parent)

(defn- focused-mark
  "The [attribute value] by which the control in use is found again once it
  is built anew: its first data- attribute."
  [^js root]
  (let [^js active (.-activeElement js/document)]
    (when (and active (.contains root active))
      (some (fn [^js attribute]
              (when (string/starts-with? (.-name attribute) "data-") [(.-name attribute) (.-value attribute)]))
            (array-seq (.-attributes active))))))

(defn- focus-marked! [^js root [attribute value]]
  (when attribute
    (some-> (some #(when (= value (.getAttribute ^js % attribute)) %)
                  (array-seq (.querySelectorAll root (str "[" attribute "]"))))
            .focus)))

(defn rebuild!
  "As replace-children!, and keeps the scroll and the focus, for controls
  with a data- attribute of their own. `fill!` runs before the focus goes
  back, for what is built apart."
  ([root hiccup] (rebuild! root hiccup (fn [])))
  ([^js root hiccup fill!]
   (let [scroll (.-scrollTop root)
         mark (focused-mark root)]
     (replace-children! root hiccup)
     (fill!)
     (set! (.-scrollTop root) scroll)
     (focus-marked! root mark))))

(defn at-end?
  "Scrolled to its end, or nearly."
  [^js scrolling]
  (let [slack-pixels 32]
    (< (- (.-scrollHeight scrolling) (.-scrollTop scrolling) (.-clientHeight scrolling)) slack-pixels)))

(defn scroll-to-end! [^js scrolling]
  (set! (.-scrollTop scrolling) (.-scrollHeight scrolling)))

(defn theme-key
  "Of the sky drawn now, :day or :night, which the overlay takes its colors
  from."
  []
  (if (= "day" (.getAttribute (.-documentElement js/document) "data-sky")) :day :night))

(defn set-text!
  "Only when it differs."
  [^js node text]
  (let [text (str text)]
    (when (not= text (.-textContent node))
      (set! (.-textContent node) text))))

(defn toggle-class! [^js node class-name present?]
  (.toggle (.-classList node) class-name (boolean present?)))

(defn on-change!
  "Calls `show!` when `value` isn't what the map in `shown` holds as `part`."
  [shown part value show!]
  (when (not= value (get @shown part))
    (swap! shown assoc part value)
    (show!)))

(defn translation [x y]
  (str "translate(" (js/Math.round x) "px, " (js/Math.round y) "px)"))

(defn find-in [^js parent selector]
  (.querySelector parent selector))

(defn box-of
  "Where an element is on the screen, as {:left :top :width :height}. nil
  for one that doesn't show."
  [^js element]
  (let [^js box (.getBoundingClientRect element)]
    (when (pos? (.-width box))
      {:left (.-left box) :top (.-top box) :width (.-width box) :height (.-height box)})))

(defn follow-drag!
  "`move!` takes how far the pointer has gone, across and down. The pressed
  element keeps the pointer, so windows it crosses can't take it."
  [^js event move! done!]
  (let [^js target (.-currentTarget event)
        start-x (.-clientX event)
        start-y (.-clientY event)
        on-move (fn [^js move-event] (move! (- (.-clientX move-event) start-x) (- (.-clientY move-event) start-y)))
        stop! (fn stop! [_]
                (.removeEventListener target "pointermove" on-move)
                (.removeEventListener target "lostpointercapture" stop!)
                (done!))]
    (.preventDefault event)
    (.setPointerCapture target (.-pointerId event))
    (.addEventListener target "pointermove" on-move)
    (.addEventListener target "lostpointercapture" stop!)))
