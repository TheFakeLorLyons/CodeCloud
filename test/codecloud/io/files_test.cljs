(ns codecloud.io.files-test
  (:require ["fs" :as fs]
            ["os" :as os]
            ["path" :as path]
            [cljs.test :refer [async deftest is]]
            [codecloud.io.files :as files]
            [codecloud.io.task :as task]))

(defn- octal-permissions [file-path]
  (let [permission-mask (js/parseInt "777" 8)]
    (.toString (bit-and (.-mode (.statSync fs file-path)) permission-mask) 8)))

(def ^:private windows?
  "It has no owner-only permissions."
  (= "win32" (.-platform js/process)))

(deftest private-text-is-written-for-its-owner-alone
  (async done
    (let [folder (.mkdtempSync fs (path/join (.tmpdir os) "codecloud-files-"))
          new-file (path/join folder "nested" "hub.json")
          old-file (path/join folder "old.json")
          world-readable (js/parseInt "644" 8)]
      (.writeFileSync fs old-file "stale" #js {:mode world-readable})
      (.chmodSync fs old-file world-readable)
      (-> (files/write-private-text new-file "{\"token\":1}")
          (task/then (fn [_]
                       (is (= "{\"token\":1}" (.readFileSync fs new-file "utf8")) "the folders are made on the way")
                       (when-not windows? (is (= "600" (octal-permissions new-file))))
                       (files/write-private-text old-file "fresh")))
          (task/then (fn [_]
                       (is (= "fresh" (.readFileSync fs old-file "utf8")))
                       (when-not windows? (is (= "600" (octal-permissions old-file)) "a file made readable by others closes to them"))))
          (task/recover (fn [error] (is (nil? error))))
          (task/then (fn [_]
                       (.rmSync fs folder #js {:recursive true :force true})
                       (done)))))))

(deftest folders-are-told-from-files
  (is (files/folder? "src"))
  (is (not (files/folder? "deps.edn")))
  (is (not (files/folder? "no-such-folder"))))
