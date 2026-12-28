(ns codecloud.render.lru
  "Caches that keep what was used most recently.")

(defn create []
  (atom {:entries {} :clock 0}))

(defn- touched [{:keys [clock] :as cache-state} cache-key]
  (-> cache-state
      (assoc-in [:entries cache-key :used] clock)
      (assoc :clock (inc clock))))

(defn recall
  "Marks it as just used."
  [cache cache-key]
  (when-let [entry (get-in @cache [:entries cache-key])]
    (swap! cache touched cache-key)
    (:value entry)))

(defn remember!
  "Returns `value`."
  [cache cache-key value capacity]
  (swap! cache (fn [cache-state]
                 (let [stored (touched (assoc-in cache-state [:entries cache-key :value] value) cache-key)
                       entries (:entries stored)]
                   (if (> (count entries) capacity)
                     (update stored :entries dissoc (key (apply min-key (comp :used val) entries)))
                     stored))))
  value)
