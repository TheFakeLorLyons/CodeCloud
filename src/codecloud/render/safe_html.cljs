(ns codecloud.render.safe-html
  "HTML from outside, such as a language server's hover, rebuilt from
  harmless elements and attributes, so no script, style, frame, or handler
  reaches the page. Links lead only to web pages."
  (:require [clojure.string :as string]))

(def ^:private kept-elements
  #{"a" "abbr" "b" "blockquote" "br" "caption" "code" "dd" "del" "details" "div" "dl" "dt" "em" "figcaption"
    "figure" "h1" "h2" "h3" "h4" "h5" "h6" "hr" "i" "img" "input" "kbd" "li" "mark" "ol" "p" "pre" "q" "s"
    "samp" "small" "span" "strong" "sub" "summary" "sup" "table" "tbody" "td" "tfoot" "th" "thead" "tr" "u" "ul"})

(def ^:private dropped-elements
  "Elements left out with everything inside them; any other unknown
  element gives way to what it holds."
  #{"script" "style" "iframe" "frame" "object" "embed" "link" "meta" "base" "template" "noscript" "form" "svg" "math"})

(def ^:private kept-attributes
  #{"align" "alt" "checked" "colspan" "data-line" "dir" "disabled" "height" "lang" "rowspan" "start" "title"
    "width"})

(defn- markdown-classes
  "The classes Markdown renderers give, which never name the cloud's own."
  [classes]
  (->> (string/split (or classes "") #"\s+")
       (filter #(re-matches #"code-line|language-[\w-]+|task-list-item(-checkbox)?|contains-task-list" %))
       (string/join " ")
       not-empty))

(defn- web-address [address]
  (when (re-matches #"(?i)https?://\S+" (string/trim address)) (string/trim address)))

(defn- image-address
  "Where an image loads from, `image-source` placing a relative address."
  [image-source address]
  (when-let [placed (image-source address)]
    (when (re-find #"(?i)^(https?:|blob:|data:image/)" placed) placed)))

(defn- copy-attributes! [^js source ^js target image-source]
  (let [tag (string/lower-case (.-tagName source))]
    (doseq [^js attribute (array-seq (.-attributes source))
            :let [attribute-name (string/lower-case (.-name attribute))]
            :when (contains? kept-attributes attribute-name)]
      (.setAttribute target attribute-name (.-value attribute)))
    (when-let [classes (markdown-classes (.getAttribute source "class"))]
      (.setAttribute target "class" classes))
    (case tag
      "a" (when-let [address (some-> (.getAttribute source "href") web-address)]
            (.setAttribute target "href" address)
            (.setAttribute target "target" "_blank")
            (.setAttribute target "rel" "noopener noreferrer"))
      "img" (when-let [address (some->> (.getAttribute source "src") (image-address image-source))]
              (.setAttribute target "src" address))
      "input" (do (.setAttribute target "type" "checkbox")
                  (.setAttribute target "disabled" ""))
      nil)))

(defn- rebuilt
  "Safe copies of `node`'s contents, as a sequence of nodes."
  [^js node image-source]
  (mapcat (fn [^js child]
            (condp = (.-nodeType child)
              js/Node.TEXT_NODE
              [(js/document.createTextNode (.-data child))]

              js/Node.ELEMENT_NODE
              (let [tag (string/lower-case (.-tagName child))]
                (cond
                  (contains? dropped-elements tag) []
                  (contains? kept-elements tag) (let [^js copy (js/document.createElement tag)]
                                                  (copy-attributes! child copy image-source)
                                                  (doseq [grandchild (rebuilt child image-source)]
                                                    (.appendChild copy grandchild))
                                                  [copy])
                  :else (rebuilt child image-source)))

              []))
          (array-seq (.-childNodes node))))

(defn nodes
  "Safe nodes for the body of `html`, images placed by `image-source`."
  [html image-source]
  (let [^js parsed (.parseFromString (js/DOMParser.) (str html) "text/html")]
    (rebuilt (.-body parsed) image-source)))
