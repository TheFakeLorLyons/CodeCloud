(ns codecloud.render.safe-html
  "Rebuilds HTML from outside with harmless elements and attributes only.
  No scripts, styles, frames, or handlers, and links only to web pages."
  (:require [clojure.string :as string]))

(def ^:private kept-elements
  #{"a" "abbr" "b" "blockquote" "br" "caption" "code" "dd" "del" "details" "div" "dl" "dt" "em" "figcaption"
    "figure" "h1" "h2" "h3" "h4" "h5" "h6" "hr" "i" "img" "input" "kbd" "li" "mark" "ol" "p" "pre" "q" "s"
    "samp" "small" "span" "strong" "sub" "summary" "sup" "table" "tbody" "td" "tfoot" "th" "thead" "tr" "u" "ul"})

(def ^:private dropped-elements
  "Left out with their contents. Other unknown elements leave their
  contents behind."
  #{"script" "style" "iframe" "frame" "object" "embed" "link" "meta" "base" "template" "noscript" "form" "svg" "math"})

(def ^:private kept-attributes
  #{"align" "alt" "checked" "colspan" "data-line" "dir" "disabled" "height" "lang" "rowspan" "start" "title"
    "width"})

(defn- markdown-classes
  "Those Markdown renderers give, never the cloud's own."
  [classes]
  (->> (string/split (or classes "") #"\s+")
       (filter #(re-matches #"code-line|language-[\w-]+|task-list-item(-checkbox)?|contains-task-list" %))
       (string/join " ")
       not-empty))

(defn- web-address [address]
  (when (re-matches #"(?i)https?://\S+" (string/trim address)) (string/trim address)))

(defn- image-address
  "`image-source` places a relative address."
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

(defn- rebuilt [^js node image-source]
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

(defn nodes [html image-source]
  (let [^js parsed (.parseFromString (js/DOMParser.) (str html) "text/html")]
    (rebuilt (.-body parsed) image-source)))
