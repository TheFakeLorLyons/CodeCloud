(ns codecloud.render.pdf-view
  "PDFs, drawn page by page as they scroll near. pdf.js loads on first use."
  (:require [codecloud.render.dom :as dom]))

(defonce ^:private library (atom nil))

(defn- run-module! [address]
  (js/Promise. (fn [fulfill reject]
                 (let [^js script (js/document.createElement "script")]
                   (set! (.-type script) "module")
                   (set! (.-src script) address)
                   (.addEventListener script "load" fulfill)
                   (.addEventListener script "error" #(reject (js/Error. "pdf.js could not be loaded")))
                   (.appendChild (.-head js/document) script)))))

(defn- load-library!
  "pdf.js sets itself on the global object. A webview only starts workers
  from its own origin, so the worker runs from a blob."
  []
  (or @library
      (reset! library
              (let [^js root (js/document.getElementById "codecloud")
                    worker-address (.getAttribute root "data-pdf-worker")]
                (-> (run-module! (.getAttribute root "data-pdf-module"))
                    (.then (fn [_] (js/fetch worker-address)))
                    (.then (fn [^js response] (.text response)))
                    (.then (fn [source]
                             (let [^js pdfjs (.-pdfjsLib js/globalThis)
                                   blob-address (js/URL.createObjectURL (js/Blob. #js [source] #js {:type "text/javascript"}))]
                               (set! (.. pdfjs -GlobalWorkerOptions -workerPort) (js/Worker. blob-address #js {:type "module"}))
                               pdfjs))))))))

(defn- draw-page!
  "A little sharper than the screen, for a closer view."
  [^js document number ^js slot]
  (let [sharpness (min 3 (* 1.5 (or js/window.devicePixelRatio 1)))]
    (-> (.getPage document number)
        (.then (fn [^js pdf-page]
                 (let [unscaled (.getViewport pdf-page #js {:scale 1})
                       scale (/ (* sharpness (max 1 (.-clientWidth slot))) (.-width unscaled))
                       viewport (.getViewport pdf-page #js {:scale scale})
                       ^js canvas (dom/element [:canvas.window-pdf-page])]
                   (set! (.-width canvas) (js/Math.floor (.-width viewport)))
                   (set! (.-height canvas) (js/Math.floor (.-height viewport)))
                   (dom/replace-children! slot canvas)
                   (.-promise (.render pdf-page #js {:canvas canvas :viewport viewport})))))
        (.catch (fn [_error] (set! (.-drawn slot) false))))))

(defn- draw-near-view! [^js column ^js document]
  (let [top (.-scrollTop column)
        bottom (+ top (.-clientHeight column))
        reach (.-clientHeight column)]
    (doseq [[index ^js slot] (map-indexed vector (array-seq (.querySelectorAll column ".window-pdf-slot")))]
      (when (and (not (.-drawn slot))
                 (< (- (.-offsetTop slot) reach) bottom)
                 (> (+ (.-offsetTop slot) (.-offsetHeight slot) reach) top))
        (set! (.-drawn slot) true)
        (draw-page! document (inc index) slot)))))

(defn- lay-out! [^js column ^js document]
  (-> (js/Promise.all (into-array (map #(.getPage document %) (range 1 (inc (.-numPages document))))))
      (.then (fn [pdf-pages]
               (dom/replace-children!
                column
                (for [^js pdf-page pdf-pages
                      :let [^js viewport (.getViewport pdf-page #js {:scale 1})]]
                  [:div.window-pdf-slot {:style {:aspect-ratio (str (.-width viewport) " / " (.-height viewport))}}]))
               (set! (.-scrollTop column) (or (.-keptScroll column) 0))
               (draw-near-view! column document)))))

(defn show!
  "Keeps the scroll when the file changed."
  [^js column address]
  (set! (.-keptScroll column) (.-scrollTop column))
  (when-not (.-scrollFollowed column)
    (set! (.-scrollFollowed column) true)
    (.addEventListener column "scroll" (fn [] (some->> (.-pdfDocument column) (draw-near-view! column)))))
  (-> (load-library!)
      (.then (fn [^js pdfjs]
               (-> (js/fetch address #js {:cache "no-store"})
                   (.then (fn [^js response]
                            (if (.-ok response)
                              (.arrayBuffer response)
                              (throw (js/Error. (str "The PDF could not be read (" (.-status response) ")"))))))
                   (.then (fn [contents]
                            (.-promise (.getDocument pdfjs #js {:data (js/Uint8Array. contents) :isEvalSupported false})))))))
      (.then (fn [^js document]
               (some-> ^js (.-pdfDocument column) .destroy)
               (set! (.-pdfDocument column) document)
               (lay-out! column document)))
      (.catch (fn [error]
                (dom/replace-children! column [:p.window-message (str "This PDF could not be shown: "
                                                                      (or (.-message error) error))])))))
