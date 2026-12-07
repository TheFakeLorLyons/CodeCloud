(ns codecloud.e2e.static-server
  (:require ["fs" :as fs]
            ["http" :as http]
            ["path" :as path]
            [clojure.string :as string]
            [promesa.core :as p]))

(def ^:private content-types
  {".html" "text/html; charset=utf-8"
   ".js" "text/javascript"
   ".mjs" "text/javascript"
   ".css" "text/css"
   ".edn" "text/plain; charset=utf-8"
   ".json" "application/json"
   ".wasm" "application/wasm"
   ".png" "image/png"
   ".svg" "image/svg+xml"
   ".pdf" "application/pdf"
   ".md" "text/markdown; charset=utf-8"
   ".txt" "text/plain; charset=utf-8"
   ".ttf" "font/ttf"
   ".woff2" "font/woff2"})

(defn- serve-file [root ^js request ^js response]
  (let [url-path (js/decodeURIComponent (first (string/split (.-url request) #"\?")))
        named (path/join root (path/normalize url-path))
        file (if (and (fs/existsSync named) (.isDirectory (fs/statSync named))) (path/join named "index.html") named)]
    (if (and (string/starts-with? file root) (fs/existsSync file) (.isFile (fs/statSync file)))
      (do (.writeHead response 200 #js {"Content-Type" (get content-types (path/extname file) "application/octet-stream")
                                        "Cache-Control" "no-store"})
          (.pipe (fs/createReadStream file) response))
      (do (.writeHead response 404)
          (.end response)))))

(defn start!
  "Serves `root` on 127.0.0.1 at `port`, or a free one, resolving to
  {:server :port}."
  ([root] (start! root 0))
  ([root port]
   (p/create
    (fn [fulfill reject]
      (let [server (http/createServer (partial serve-file root))]
        (.on server "error" reject)
        (.listen server port "127.0.0.1"
                 (fn [] (fulfill {:server server :port (.-port (.address server))}))))))))
