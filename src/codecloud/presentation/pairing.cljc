(ns codecloud.presentation.pairing
  "Pages set beside their companions, as a C header beside its source."
  (:require [codecloud.presentation.arrangement :as arrangement]))

(def header-modes
  "In menu order."
  [{:key :beside
    :label "Beside sources"
    :description "Each header or module interface next to the file it declares."}
   {:key :alone
    :label "On their own"
    :description "Headers placed like any other file."}
   {:key :hidden
    :label "Hidden"
    :description "Each header or module interface with a partner folds into it, and its lines follow."}])

(defn header-mode
  "Falls back to :beside."
  [mode-key]
  (if (some #(= mode-key (:key %)) header-modes) mode-key :beside))

(defn- file-role [page]
  (some :file-role (:files page)))

(defn- companion [page]
  (some :companion (:files page)))

(defn declaration?
  "A header, inline file, or module interface."
  [page]
  (contains? #{:header :inline :interface} (file-role page)))

(defn offers-header-modes? [snapshot]
  (boolean (some #(or (contains? #{:header :inline} (file-role %)) (companion %)) (vals (:namespaces snapshot)))))

(defn folding
  "{page partner}, for hidden headers. A page without a partner stays,
  since its code is nowhere else."
  [snapshot]
  (let [namespaces (:namespaces snapshot)]
    (into {}
          (keep (fn [[id node]]
                  (let [partner (companion node)]
                    (when (contains? namespaces partner) [id partner]))))
          namespaces)))

(defn reached-through-partners
  "#{[from partner]}: including a header reaches the source beside it,
  which draws as one line."
  [edges namespaces]
  (into #{}
        (keep (fn [{:keys [from to]}]
                (when-let [partner (companion (get namespaces to))]
                  [from partner])))
        edges))

(defn pairs?
  "Ranked walls rank every page alone."
  [arrangement-key chosen-mode]
  (and (= :beside chosen-mode) (not (arrangement/ranked? arrangement-key))))

;; Rows

(def ^:private row-gap 4.0)

(def ^:private row-order
  "Declarations, then inline definitions, then the source."
  {:header 0 :interface 0 :inline 1 :source 2 :implementation 2})

(defn row-geometry [geometries]
  (let [width (+ (reduce + 0 (map :width geometries)) (* row-gap (max 0 (dec (count geometries)))))
        height (reduce max 0 (map :height geometries))]
    {:width width
     :height height
     :radius (* 0.5 (Math/sqrt (+ (* width width) (* height height))))}))

(defn- row-corner [geometries]
  (let [{:keys [width height]} (row-geometry geometries)]
    [(* -0.5 width) (* 0.5 height)]))

(defn- row-shifts [[corner-x corner-y] geometries]
  (first (reduce (fn [[shifts left] {:keys [width height]}]
                   [(conj shifts [(+ left (* 0.5 width)) (- corner-y (* 0.5 height))])
                    (+ left width row-gap)])
                 [[] corner-x]
                 geometries)))

(defn paired
  "Marks pages with :pair-root and :pair-shift. A header in another folder
  stays there."
  [page-bases]
  (let [root-of (fn [[id base]]
                  (let [root (companion base)
                        root-base (get page-bases root)]
                    (when (and root-base
                               (not= root id)
                               (nil? (companion root-base))
                               (= (:directory base) (:directory root-base)))
                      root)))
        root-by-satellite (into {} (keep (fn [entry] (when-let [root (root-of entry)] [(key entry) root]))) page-bases)
        satellites-by-root (group-by root-by-satellite (keys root-by-satellite))]
    (reduce-kv (fn [result root satellites]
                 (let [members (vec (sort-by (fn [id] [(get row-order (file-role (get page-bases id)) 2) id])
                                             (cons root satellites)))
                       geometries (map #(get-in page-bases [% :geometry]) members)
                       corner (row-corner geometries)]
                   (reduce (fn [result [id shift]]
                             (update result id assoc :pair-root root :pair-shift shift))
                           (update result root assoc :pair-members members :row-corner corner)
                           (map vector members (row-shifts corner geometries)))))
               page-bases
               satellites-by-root)))

(defn reshaped
  "Lays a row out again after an edit, from its top left corner."
  [visuals]
  (reduce-kv (fn [result _id {:keys [pair-members] corner :row-corner}]
               (if (and pair-members (some #(get-in visuals [% :base-size]) pair-members))
                 (reduce (fn [result [member shift]] (assoc-in result [member :pair-shift] shift))
                         result
                         (map vector pair-members (row-shifts corner (map #(get-in visuals [% :geometry]) pair-members))))
                 result))
             visuals
             visuals))

(defn layout-visuals
  "Each row as its root, with room for all of it."
  [visuals]
  (persistent!
   (reduce-kv (fn [placed id {:keys [pair-root pair-members] :as visual}]
                (cond
                  (and pair-root (not= id pair-root)) placed
                  pair-members (assoc! placed id (assoc visual :geometry (row-geometry (map #(get-in visuals [% :geometry])
                                                                                            pair-members))))
                  :else (assoc! placed id visual)))
              (transient {})
              visuals)))

(defn placed-links [links visuals]
  (let [placed-id (fn [id] (get-in visuals [id :pair-root] id))]
    (into []
          (comp (map (fn [{:keys [from to] :as link}] (assoc link :from (placed-id from) :to (placed-id to))))
                (remove #(= (:from %) (:to %)))
                (distinct))
          links)))

(defn pair-roots
  "{page root}, the root itself left out."
  [visuals]
  (into {}
        (keep (fn [[id {:keys [pair-root]}]] (when (and pair-root (not= id pair-root)) [id pair-root])))
        visuals))
