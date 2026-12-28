(ns codecloud.io.ports
  "Whether a server on this computer answers yet, for windows waiting on one."
  (:require ["net" :as net]
            [clojure.string :as string]))

(defn local-port
  "[host port], or nil when the address names another computer."
  [address]
  (when-let [^js parsed (try (js/URL. address) (catch :default _error nil))]
    (let [host (string/replace (.-hostname parsed) #"^\[|\]$" "")
          default-ports {"http:" 80 "https:" 443}]
      (when (contains? #{"localhost" "127.0.0.1" "::1" "0.0.0.0"} host)
        [host (if (seq (.-port parsed))
                (js/parseInt (.-port parsed) 10)
                (get default-ports (.-protocol parsed) 80))]))))

(defn- connects? [address port]
  (js/Promise.
   (fn [fulfill]
     (let [patience-milliseconds 1000
           ^js socket (.createConnection net #js {:host address :port port})
           settle! (fn [connected?]
                     (.destroy socket)
                     (fulfill connected?))]
       (.setTimeout socket patience-milliseconds)
       (.once socket "connect" #(settle! true))
       (.once socket "error" #(settle! false))
       (.once socket "timeout" #(settle! false))))))

(defn answers?
  "Tries localhost at both its addresses, since a server may listen at either."
  [host port]
  (let [addresses (case host
                    "localhost" ["127.0.0.1" "::1"]
                    "0.0.0.0" ["127.0.0.1"]
                    [host])]
    (.then (js/Promise.all (into-array (map #(connects? % port) addresses)))
           (fn [results] (boolean (some true? results))))))
