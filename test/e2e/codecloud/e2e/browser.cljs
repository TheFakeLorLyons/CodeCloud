(ns codecloud.e2e.browser
  "Chromium for the harness drivers."
  (:require ["path" :as path]
            ["playwright$default" :as playwright]
            [codecloud.e2e.check :as check]
            [codecloud.e2e.job :as job]
            [promesa.core :as p]))

(defn screenshot-on-failure! [page label]
  (check/on-finish!
   #(when (check/failed?)
      (.catch (.screenshot page #js {:path (path/join (job/shots-directory) (str label "-failure-" (js/Date.now) ".png"))})
              (constantly nil)))))

(defn launch! []
  (p/let [browser (.launch (.-chromium playwright)
                           (clj->js (merge {:headless (not (job/headed?))
                                            :args (if (job/gpu?)
                                                    (vec (job/gpu-switches))
                                                    ["--use-angle=swiftshader" "--enable-unsafe-swiftshader"
                                                     "--ignore-gpu-blocklist"])}
                                           ;; Chromium's new headless mode draws with the GPU.
                                           (when (job/gpu?) {:channel "chromium"}))))]
    (check/on-finish! #(.close browser))
    browser))
