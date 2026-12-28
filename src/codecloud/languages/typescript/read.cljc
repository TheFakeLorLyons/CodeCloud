(ns codecloud.languages.typescript.read
  "TypeScript reads and links as JavaScript does."
  (:require [codecloud.languages.javascript.read :as javascript]))

(def adapter {:read (partial javascript/read-script :typescript)})
