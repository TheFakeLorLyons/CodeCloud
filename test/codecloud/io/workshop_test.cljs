(ns codecloud.io.workshop-test
  (:require [cljs.test :refer [async deftest is]]
            [codecloud.io.workshop :as workshop]
            ["fs" :as fs]
            ["os" :as os]
            ["path" :as path]))

(def ^:private staying
  "A program that says how many times it built, and ends with its input."
  "let builds = 0;
   const build = () => console.log('codecloud: ' + JSON.stringify({read: ['scene.js'], builds: ++builds, pid: process.pid}));
   console.log('starting up'); build();
   require('readline').createInterface({input: process.stdin}).on('line', build);")

(def ^:private rewriting
  "A program that reads heights.json, takes its time, writes result.json,
  and says what height it read and how many times it built."
  "const {readFileSync, statSync, writeFileSync} = require('fs');
   const time = file => Math.floor(statSync(file).mtimeMs);
   let builds = 0;
   const build = () => {
     const [height, read] = [JSON.parse(readFileSync('heights.json')), time('heights.json')];
     console.log('it has read it');
     setTimeout(() => {
       writeFileSync('result.json', String(Math.random()));
       console.log('codecloud: ' + JSON.stringify({read: {'heights.json': read, 'result.json': time('result.json')}, height, builds: ++builds}));
     }, 300);
   };
   build();
   require('readline').createInterface({input: process.stdin}).on('line', build);")

(defn- opened-in
  "[workshop next-answer!], where next-answer! gives a promise of the first
  answer not yet taken."
  [directory & command]
  (let [answers (atom [])
        waiting (atom nil)
        give! (fn [] (when (and @waiting (seq @answers))
                       (let [fulfill @waiting
                             answer (first @answers)]
                         (reset! waiting nil)
                         (swap! answers (comp vec rest))
                         (fulfill answer))))]
    [(workshop/open {:command command :directory directory :script "scene.js" :on-build (constantly nil)
                     :on-answer (fn [answer] (swap! answers conj answer) (give!))})
     (fn [] (js/Promise. (fn [fulfill] (reset! waiting fulfill) (give!))))]))

(def ^:private opened (partial opened-in (.cwd js/process)))

(deftest a-program-stays-open-between-builds
  (async done
    (let [[building next-answer!] (opened "node" "-e" staying)
          first-program (atom nil)]
      (workshop/build! building)
      (-> (next-answer!)
          (.then (fn [{:keys [read builds pid]}]
                   (is (= [["scene.js"] 1] [read builds]))
                   (reset! first-program pid)
                   (workshop/build! building)
                   (next-answer!)))
          (.then (fn [{:keys [builds pid]}]
                   (is (= [2 @first-program] [builds pid]) "the same program built again")
                   (workshop/close! building)
                   (is (nil? (:child @(:state building))))))
          (.finally done)))))

(deftest a-save-during-the-build-that-first-reads-a-file-makes-one-more
  (async done
    (let [directory (.mkdtempSync fs (path/join (.tmpdir os) "codecloud-workshop-"))
          save! (fn [height] (.writeFileSync fs (path/join directory "heights.json") (str height)))
          _ (save! 1)
          [building next-answer!] (opened-in directory "node" "-e" rewriting)
          pause (fn [milliseconds] (js/Promise. (fn [fulfill] (js/setTimeout fulfill milliseconds))))
          ;; Told of every save, its own too, as VS Code's watcher tells.
          watcher (.watch fs directory (fn [_event file-name] (workshop/saved! building file-name)))
          read-it (js/Promise. (fn [fulfill]
                                 (workshop/build! building)
                                 (.once (.-stdout (:child @(:state building))) "data" fulfill)))]
      (-> read-it
          (.then (fn [_] (save! 2) (next-answer!)))
          (.then (fn [answer]
                   (is (= [1 1] ((juxt :height :builds) answer)))
                   (next-answer!)))
          (.then (fn [answer]
                   (is (= [2 2] ((juxt :height :builds) answer)))
                   (pause 700)))
          (.then (fn [_]
                   (is (nil? (:build @(:state building))) "what it writes itself is no reason for another")
                   (save! 3)
                   (next-answer!)))
          (.then (fn [answer] (is (= [3 3] ((juxt :height :builds) answer)))))
          (.finally (fn []
                      (.close watcher)
                      (workshop/close! building)
                      (.rmSync fs directory #js {:recursive true :force true})
                      (done)))))))

(deftest a-program-that-only-builds-is-started-each-time
  (async done
    (let [[building next-answer!] (opened "node" "-e" "console.log('codecloud: wrote it')")]
      (workshop/build! building)
      (-> (next-answer!)
          (.then (fn [answer]
                   (is (= {} answer))
                   (workshop/build! building)
                   (next-answer!)))
          (.then (fn [answer] (is (= {} answer))))
          (.finally (fn [] (workshop/close! building) (done)))))))

(deftest an-answer-needs-no-end-of-its-line
  (async done
    (let [[building next-answer!] (opened "node" "-e" "process.stdout.write('codecloud: ' + JSON.stringify({problem: 'No roof'}))")]
      (workshop/build! building)
      (-> (next-answer!)
          (.then (fn [answer] (is (= {:problem "No roof"} answer))))
          (.finally (fn [] (workshop/close! building) (done)))))))

(deftest what-went-wrong-is-the-answer
  (async done
    (let [[failing next-failure!] (opened "node" "-e" "console.error('No such shape'); process.exit(3)")
          [missing next-missing!] (opened "codecloud-has-no-such-program")]
      (workshop/build! failing)
      (workshop/build! missing)
      (-> (next-failure!)
          (.then (fn [answer]
                   (is (= {:problem "No such shape"} answer))
                   (next-missing!)))
          (.then (fn [answer]
                   (is (true? (:missing? answer)))
                   (is (= "codecloud-has-no-such-program was not found." (:problem answer)))))
          (.finally (fn [] (workshop/close! failing) (workshop/close! missing) (done)))))))
