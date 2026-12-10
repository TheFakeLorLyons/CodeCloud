(ns codecloud.presentation.jump-trail
  "The jumps from names to their definitions, and from the camera's view to
  the files and folders the Views pane goes to, walked back and forward
  like a browser's history. Each jump keeps the place it left, :from, and
  the place it reached, :to. A new jump drops the jumps ahead of :at.")

(def initial
  {:jumps [] :at 0})

(defn- same-place?
  "Whether `to` is the place `from` left. A line's place keeps the camera's
  view only to return to it, while a view left on a page is another place
  than the page a go-to frames."
  [from to]
  (let [place-identity (fn [place] (select-keys place (cond-> [:namespace-id :path :line :folder :camera]
                                                         (not (:line place)) (conj :view))))]
    (= (place-identity from) (place-identity to))))

(defn jumped
  "`trail` after a jump from place `from` to place `to`, the jumps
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
  "Where a step forward goes, the place the next jump ahead reached, or
  nil."
  [{:keys [jumps at]}]
  (when (< at (count jumps))
    (:to (nth jumps at))))

(defn stepped-back [{:keys [at] :as trail}]
  (cond-> trail (pos? at) (update :at dec)))

(defn stepped-forward [{:keys [jumps at] :as trail}]
  (cond-> trail (< at (count jumps)) (update :at inc)))
