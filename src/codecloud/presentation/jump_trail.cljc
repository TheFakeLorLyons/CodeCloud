(ns codecloud.presentation.jump-trail
  "The jumps from names to their definitions, walked back and forward like a
  browser's history. Each jump keeps the place it left, :from, and the
  definition it reached, :to. A new jump drops the jumps ahead of :at.")

(def initial
  {:jumps [] :at 0})

(defn- same-place? [from to]
  (= (select-keys from [:namespace-id :path :line]) (select-keys to [:namespace-id :path :line])))

(defn jumped
  "`trail` after a jump from place `from` to definition `to`, the jumps
  ahead dropped and the oldest let go once the trail is full. A jump to
  the line it left joins nothing."
  [{:keys [jumps at] :as trail} from to]
  (if (same-place? from to)
    trail
    (let [most-jumps 100
          kept (conj (subvec jumps 0 at) {:from from :to to})
          trimmed (if (> (count kept) most-jumps) (subvec kept (- (count kept) most-jumps)) kept)]
      {:jumps trimmed :at (count trimmed)})))

(defn back-place
  "Where a step back goes, the place the last jump behind left, or nil."
  [{:keys [jumps at]}]
  (when (pos? at)
    (:from (nth jumps (dec at)))))

(defn forward-place
  "Where a step forward goes, the definition the next jump ahead reached,
  or nil."
  [{:keys [jumps at]}]
  (when (< at (count jumps))
    (:to (nth jumps at))))

(defn stepped-back [{:keys [at] :as trail}]
  (cond-> trail (pos? at) (update :at dec)))

(defn stepped-forward [{:keys [jumps at] :as trail}]
  (cond-> trail (< at (count jumps)) (update :at inc)))
