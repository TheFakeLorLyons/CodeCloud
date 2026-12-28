(ns codecloud.harness.windows
  "Stands in for the extension's windows."
  (:require [clojure.string :as string]
            [codecloud.harness.common :as common]))

(def ^:private window-files
  "Relative to the harness page."
  "../test-resources/windows/")

(defonce ^:private window-versions (atom {}))

(defn- deliver-window! [deliver! window-id fields]
  (let [version (get (swap! window-versions update window-id (fnil inc 0)) window-id)]
    (common/later! deliver! 30 (assoc fields :type :host/window :id window-id :version version))))

(defmethod common/answer! :view/window-open [_bundle {:keys [id kind source]} deliver!]
  (let [address (str window-files source)]
    (case kind
      :web (deliver-window! deliver! id {:url source})
      :markdown (-> (js/fetch address #js {:cache "no-store"})
                    (.then (fn [^js response]
                             (if (.-ok response)
                               (.then (.text response)
                                      (fn [text]
                                        (deliver-window! deliver! id {:text text
                                                                      :base-url (string/replace address #"/[^/]*$" "")})))
                               (deliver-window! deliver! id {:error (str "No file at " source)})))))
      ;; What Blender would have made of a script stands beside it.
      :model (deliver-window! deliver! id {:url (string/replace address #"\.py$" ".glb")})
      :notebook (deliver-window! deliver! id {:error "VS Code reads notebooks, so the harness shows none."})
      (deliver-window! deliver! id {:url address}))))

(defmethod common/answer! :view/window-close [_bundle _message _deliver!]
  nil)

(defmethod common/answer! :view/window-pick-file [_bundle _message deliver!]
  (common/show-toast! "The extension would ask for a file; the harness opens guide.md.")
  (common/later! deliver! 60 {:type :host/open-window :kind :markdown :source "guide.md"}))

(defmethod common/answer! :view/window-reveal [_bundle {:keys [source]} _deliver!]
  (common/show-toast! (str "The extension would open " source ".")))
