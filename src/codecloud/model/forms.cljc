(ns codecloud.model.forms
  "Questions about Clojure forms, shared by the parsers.")

(defn head-name [form]
  (when (and (seq? form) (symbol? (first form)))
    (name (first form))))

(defn location [form]
  (let [{:keys [row col end-row end-col]} (meta form)]
    (when row
      {:line row :column col :end-line end-row :end-column end-col})))

(defn comment-form? [form]
  (and (seq? form)
       (= "comment" (head-name form))
       (contains? #{nil "clojure.core" "cljs.core"} (namespace (first form)))))

(defn children [form]
  (if (map? form)
    (mapcat identity form)
    form))
