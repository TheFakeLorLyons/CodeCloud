(ns codecloud.presentation.jump-trail
  "Jumps, walked back and forward like a browser's history. Each has the
  place it left, :from, and reached, :to, and a place's :snapshot-id says
  when it was. A new jump drops those ahead of :at. A slide of a tour is a
  place too, as tour-state/place has it.")

(def initial
  {:jumps [] :at 0})

(defn- same-place?
  "Ignores the camera's view, unless the place is a view left on a page."
  [from to]
  (let [place-identity (fn [place] (select-keys place (cond-> [:snapshot-id :namespace-id :path :line :folder :camera
                                                                :tour :card :asides]
                                                         (not (:line place)) (conj :view))))]
    (= (place-identity from) (place-identity to))))

(defn jumped
  "A jump to the line it left isn't one."
  [{:keys [jumps at] :as trail} from to]
  (if (same-place? from to)
    trail
    (let [most-jumps 100
          kept (conj (subvec jumps 0 at) {:from from :to to})
          trimmed (if (> (count kept) most-jumps) (subvec kept (- (count kept) most-jumps)) kept)]
      {:jumps trimmed :at (count trimmed)})))

(defn back-place [{:keys [jumps at]}]
  (when (pos? at)
    (:from (nth jumps (dec at)))))

(defn forward-place [{:keys [jumps at]}]
  (when (< at (count jumps))
    (:to (nth jumps at))))

(defn stepped-back [{:keys [at] :as trail}]
  (cond-> trail (pos? at) (update :at dec)))

(defn stepped-forward [{:keys [jumps at] :as trail}]
  (cond-> trail (< at (count jumps)) (update :at inc)))

(defn walked
  "As `jumped`, but a step to the place just behind or ahead goes along the
  trail, so that walking to and fro leaves it as short as it was."
  [trail from to]
  (let [leads-there? #(and % (same-place? % to))]
    (cond
      (leads-there? (back-place trail)) (stepped-back trail)
      (leads-there? (forward-place trail)) (stepped-forward trail)
      :else (jumped trail from to))))
