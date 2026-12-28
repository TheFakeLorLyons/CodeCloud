(ns codecloud.languages.html.read
  "Reads HTML for what it loads and links to, its ids, and the scripts and
  styles inside it."
  (:require [clojure.string :as string]
            [codecloud.languages.css.read :as css]
            [codecloud.languages.html.resolve :as resolve]
            [codecloud.languages.javascript.read :as javascript]
            [codecloud.languages.scanner :as scanner]
            [codecloud.languages.structure :as structure]))

(defn- tag-at
  "{:name :attributes :line :end}, or nil for a closing tag."
  [tokens index]
  (let [name-token (scanner/token-at tokens (inc index))]
    (when (and (scanner/token-is? tokens index :bracket "<") (= :special (:kind name-token)))
      (loop [position (+ 2 index)
             attributes {}]
        (let [{:keys [kind text] :as token} (scanner/token-at tokens position)]
          (cond
            (or (nil? token) (and (= :bracket kind) (contains? #{">" "/>"} text)))
            {:name (string/lower-case (:text name-token)) :attributes attributes :line (:line name-token)
             :end (min (count tokens) (inc position))}

            (= :keyword kind)
            (let [has-value? (= "=" (:text (scanner/token-at tokens (inc position))))
                  value-token (when has-value? (scanner/token-at tokens (+ 2 position)))]
              (recur (if has-value? (+ 3 position) (inc position))
                     (assoc attributes (string/lower-case text) (some-> value-token :text scanner/unquoted))))

            :else (recur (inc position) attributes)))))))

(defn- local-address
  "nil for the web, an anchor, or a template placeholder."
  [address]
  (when (and address
             (not (string/blank? address))
             (not (re-find #"^(?:[A-Za-z][A-Za-z0-9+.-]*:|//|#|\{\{|\$\{)" address)))
    (let [without-query (first (string/split address #"[?#]"))]
      (when-not (string/blank? without-query) without-query))))

(defn- tag-reference [{tag-name :name :keys [attributes line]}]
  (let [;; An attribute can stand without a value, as in <a rel>.
        worded (fn [attribute] (string/lower-case (or (get attributes attribute) "")))
        relations (set (string/split (worded "rel") #"\s+"))
        loaded-as (worded "as")
        [address kind] (case tag-name
                         "script" [(get attributes "src") :script]
                         "link" (cond
                                  (contains? relations "stylesheet") [(get attributes "href") :style]
                                  (contains? relations "modulepreload") [(get attributes "href") :script]
                                  (and (contains? relations "preload") (= "script" loaded-as)) [(get attributes "href") :script]
                                  (and (contains? relations "preload") (= "style" loaded-as)) [(get attributes "href") :style])
                         ("a" "area") [(get attributes "href") :link]
                         "iframe" [(get attributes "src") :link]
                         nil)]
    (when-let [file-address (local-address address)]
      {:specifier file-address :kind kind :resolver :html :line line :binds []
       ;; A module script keeps its names to itself, and a preload only
       ;; fetches.
       :brings-all? (or (contains? relations "stylesheet")
                        (and (= "script" tag-name) (not= "module" (get attributes "type"))))})))

(defn- imports [tokens]
  (into (into []
              (keep (fn [index] (some-> (tag-at tokens index) tag-reference)))
              (range (count tokens)))
        (map #(assoc % :resolver :javascript))
        (javascript/imports tokens)))

;; Structure

(defn- embedded-ranges
  "[[kind start end]]."
  [tokens tags]
  (let [script-types #{"" "module" "text/javascript" "application/javascript" "text/babel" "text/jsx"}]
    (for [{tag-name :name :keys [attributes end]} tags
          :let [kind (case tag-name
                       "script" (when (contains? script-types (string/lower-case (or (get attributes "type") ""))) :script)
                       "style" :style
                       nil)
                close (or (some #(when (= "</" (:text (nth tokens %))) %) (range end (count tokens))) (count tokens))]
          :when (and kind (< end close))]
      [kind end close])))

(defn- ids [tags]
  (for [{:keys [attributes line]} tags
        :let [id (get attributes "id")]
        :when (and id (re-matches #"[^\s{}<>]+" id))]
    {:name (str "#" id) :kind :selector :private? false :line line :end-line line}))

(defn- described-as
  "From its description tag."
  [tags]
  (some (fn [{{:strs [name content]} :attributes}]
          (when (and content (= "description" (some-> name string/lower-case))) content))
        tags))

(defn- page-structure [tokens text-lines measuring]
  (let [tags (into [] (keep #(tag-at tokens %)) (range (count tokens)))
        ranges (embedded-ranges tokens tags)
        structures (for [[kind start end] ranges
                         :let [embedded (subvec tokens start end)
                               measuring (assoc measuring :name-chains (structure/chains embedded 0 (count embedded)))]]
                     (case kind
                       :script (javascript/script-structure embedded text-lines measuring)
                       :style (css/style-sheet-structure false embedded text-lines measuring)))
        definitions (vec (concat (ids tags) (mapcat :definitions structures)))
        embedded? (into #{} (mapcat (fn [[_kind start end]] (range start end))) ranges)
        ;; The page's words are prose.
        named? (fn [index {:keys [kind text]}] (or (not= :text kind) (= "=" text) (embedded? index)))
        ;; An id also uses the rule that styles it.
        styling? (fn [used-name] (string/starts-with? used-name "#"))
        code-tokens (into [] (keep-indexed (fn [index token] (when (named? index token) token))) tokens)]
    {:definitions definitions
     :top-level-forms []
     :measured (mapcat :measured structures)
     :facts (assoc (structure/name-facts :html code-tokens definitions {:shared? styling?}) :doc (described-as tags))}))

(defn- read-page [path text options]
  (structure/read-structured :html path text options
                             (comp imports scanner/significant)
                             page-structure))

(def adapter {:read read-page :resolvers resolve/resolvers})
