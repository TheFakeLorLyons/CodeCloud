(ns codecloud.io.commit-reads
  "Reads the commits a viewer steps through, one at a time. Commits passed
  over on the way to the latest are skipped, and once it shows, the one
  likely next is read ahead."
  (:require [codecloud.io.task :as task]))

(defn create []
  {:choice (atom nil) :reading? (atom false)})

(defn- advance!
  [{:keys [choice reading?] :as reads} {:keys [at-hand read! show! failed!] :as actions}]
  (let [{:keys [snapshot-id next-id] :as chosen} @choice
        wanted (or snapshot-id next-id)
        settle! (fn [report!]
                  (when (identical? chosen @choice)
                    (reset! choice (when snapshot-id {:next-id next-id}))
                    (when snapshot-id (report!)))
                  (advance! reads actions))]
    (when (and wanted (not @reading?))
      (if-let [snapshot (at-hand wanted)]
        (settle! #(show! snapshot))
        (do (reset! reading? true)
            ;; Starts at once, and a read! that throws rejects too.
            (-> (js/Promise. (fn [resolve _reject] (resolve (read! wanted))))
                (task/then (fn [snapshot] #(show! snapshot)))
                (task/recover (fn [error] #(failed! snapshot-id error)))
                (task/then (fn [report!]
                             (reset! reading? false)
                             (settle! report!)))))))))

(defn choose!
  "`chosen` is {:snapshot-id :next-id}. The actions are at-hand, giving a
  snapshot already read or nil, read!, giving a promise of one, show!, and
  failed!, which takes the id and the error."
  [{:keys [choice] :as reads} {:keys [at-hand show!] :as actions} {:keys [snapshot-id next-id] :as chosen}]
  (if-let [snapshot (at-hand snapshot-id)]
    (do (reset! choice {:next-id next-id})
        (show! snapshot))
    (reset! choice chosen))
  (advance! reads actions))
