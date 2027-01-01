(ns codecloud.agents.tools
  "What the hub tells agents of itself, and wavescope-mcp's tools as it
  passes them on. The cloud's own are in codecloud.agents.cloud-tools."
  (:require [clojure.string :as string]
            [codecloud.agents.cloud-tools.common :as common]
            [codecloud.agents.presence :as presence]))

(def reporting-levels
  "Loudest first. Every report costs the agent tokens."
  [:full :agents :brief :off])

(defn- reporting-guidance [reporting]
  (let [pins-and-coworkers (str "point_out pins a note to a line for the person to click, and coworkers lists the "
                                "other agents at work, so you can keep clear of a file another agent is changing.")]
    (case reporting
      :full (str "Call announce_work on starting with a file, saying in a few words what the work is, so the person "
                 "can see it even while you read and write with other tools; a subagent passes its own name. "
                 pins-and-coworkers)
      :agents (str "Call announce_work on starting with a file, saying in a few words what the work is, so the person "
                   "can see it even while you read and write with other tools. A subagent leaves announce_work to the "
                   "agent that started it. " pins-and-coworkers)
      :brief (str "Call announce_work once per task, as the task starts, naming the file it starts in and the task in "
                  "a few words. A subagent leaves it to the agent that started it.")
      nil)))

(defn- watching-guidance
  "nil `show-tests?` is for agents that run nothing."
  [show-tests?]
  (case show-tests?
    true (str "Unless they say otherwise, the person likes to watch what you try out. Keep the tests and experiments you write "
              "in a folder of the workspace that git doesn't ignore, where the cloud shows their pages, and out of commits. "
              "List a model they make under :models in the cloud file. Say where to look before you run them.")
    false (str "Unless they say otherwise, the person would rather not watch what you try out. Keep experiments that aren't part "
               "of the project in a temporary folder outside the workspace.")
    nil))

(defn instructions
  "Sent when an agent connects. Claude Code cuts it after 2,048 characters."
  [reporting show-tests?]
  (string/join
   " "
   (remove nil?
           ["CodeCloud shows the person this codebase as a cloud of pages, one for each namespace or file, and shows them where each agent works."
            (reporting-guidance reporting)
            (watching-guidance show-tests?)
            (str "Start from the cloud's tools: cloud_overview gives the codebase's shape, page_details one page's "
                 "definitions and dependencies without reading it, uses_of every line using a definition, and "
                 "path_between why two pages are tied. Prefer page_details and uses_of to reading whole files. "
                 "viewer_focus and cloud_view say what the person is looking at, so work can start there. "
                 "To outline a long file, ask page_details, which names each definition with its lines, then "
                 "read only the lines that matter. wavescope's tools read files by their structure: "
                 "query_wavelet_context returns the lines around one line, get_summary_at_scale samples a range "
                 "where page_details lists no definitions, as in prose, and get_cursor_context reads around the "
                 "person's caret. Paths may be relative to the workspace folder. "
                 "When the person asks for a tour or a review, or a choice needs explaining, give them a tour: slides of code "
                 "in CodeCloud on which they accept or reject changes and talk with you. tour_guide says how, and "
                 "tour_changes makes one of what has changed since the last commit. "
                 "The cloud's tools count lines from 1, as editors do, and wavescope's count from 0.")])))

(def path-arguments
  "The hub makes these absolute and keeps them in the workspace."
  #{"file" "directory"})

(def cursor-tools
  "These read around the person's caret, which the hub tells wavescope first."
  #{"get_cursor_context" "get_cursor_important_positions"})

(def ^:private file-property
  {"type" "string"
   "description" "Path to the file, absolute or relative to the workspace folder"})

(def wavescope-tools
  "From wavescope-mcp 1.0.14."
  [{"name" "query_wavelet_context"
    "title" "Code around a line"
    "description" (str "A file around one line at three resolutions: the exact lines nearest the center, "
                       "the signatures of functions and classes further out, and section-level structure "
                       "beyond. Zooms in and out of a file without reading all of it.")
    "inputSchema" {"type" "object"
                   "properties" {"file" file-property
                                 "center" {"type" "integer" "minimum" 0
                                           "description" "Line to center on, counting from 0"}
                                 "radius" {"type" "integer" "minimum" 10 "maximum" 2000 "default" 300
                                           "description" "Lines to consider before and after the center together"}}
                   "required" ["file" "center"]}
    "annotations" common/read-only}
   {"name" "get_summary_at_scale"
    "title" "Summary of a range"
    "description" (str "A compressed view of a range of lines built from the structural peaks at one scale; "
                       "larger scales summarize more coarsely. Leaving out the scale fits it to the range.")
    "inputSchema" {"type" "object"
                   "properties" {"file" file-property
                                 "start" {"type" "integer" "minimum" 0
                                          "description" "First line, counting from 0"}
                                 "end" {"type" "integer" "minimum" 0
                                        "description" "Last line, counting from 0, included"}
                                 "scale" {"type" "integer" "minimum" 1 "maximum" 128
                                          "description" "Wavelet scale: 1 and 2 fine, 4 to 16 medium, 32 to 128 coarse"}}
                   "required" ["file" "start" "end"]}
    "annotations" common/read-only}
   {"name" "get_important_positions"
    "title" "Landmarks"
    "description" (str "Structurally important lines, such as function and class boundaries and imports, "
                       "in one file or across a project, strongest first. Given neither a file nor a "
                       "directory, it searches the workspace folder.")
    "inputSchema" {"type" "object"
                   "properties" {"file" {"type" "string"
                                         "description" "One file, absolute or relative to the workspace folder"}
                                 "directory" {"type" "string"
                                              "description" "A project directory, absolute or relative to the workspace folder"}
                                 "min_coefficient" {"type" "number" "minimum" 0 "maximum" 20 "default" 0.3
                                                    "description" "Weakest landmark to include; lower finds more"}
                                 "limit" {"type" "integer" "minimum" 1 "maximum" 100 "default" 20
                                          "description" "Most landmarks to return"}}}
    "annotations" common/read-only}
   {"name" "diff_wavelet_context"
    "title" "Structural changes"
    "description" (str "How a file's structure changed between two git revisions: boundaries added, removed, "
                       "shifted, or changed in strength. Leaving out targetRef compares with the working tree.")
    "inputSchema" {"type" "object"
                   "properties" {"file" file-property
                                 "baseRef" {"type" "string"
                                            "description" "Base revision, such as HEAD~1, main, or a commit hash"}
                                 "targetRef" {"type" "string"
                                              "description" "Target revision; leave it out for the working tree"}
                                 "minCoefficient" {"type" "number" "minimum" 0 "maximum" 20 "default" 0.3
                                                   "description" "Weakest boundary to compare; lower finds more"}
                                 "limit" {"type" "integer" "minimum" 1 "maximum" 500 "default" 100
                                          "description" "Most boundaries to find in each revision"}
                                 "window" {"type" "integer" "minimum" 1 "maximum" 50 "default" 2
                                           "description" "Farthest a boundary may move, in lines, and still count as shifted"}}
                   "required" ["file" "baseRef"]}
    "annotations" common/read-only}
   {"name" "get_complexity_heatmap"
    "title" "Dense code"
    "description" (str "Per-line irregularity scores for a file, higher where code is structurally dense, "
                       "for deciding what to review first and what to summarize.")
    "inputSchema" {"type" "object"
                   "properties" {"file" file-property
                                 "lossy_bits" {"type" "integer" "minimum" 0 "maximum" 8 "default" 0
                                               "description" "Low bits dropped before scoring; 0 keeps full precision"}}
                   "required" ["file"]}
    "annotations" common/read-only}
   {"name" "get_cursor_context"
    "title" "Code around the person's caret"
    "description" (str "wavescope's three resolutions around the person's caret, in the file it is in, or in "
                       "another file it was last in when that file is named.")
    "inputSchema" {"type" "object"
                   "properties" {"file" {"type" "string"
                                         "description" (str "A file the caret has been in, absolute or relative to the "
                                                            "workspace folder; leave it out for the caret's own file")}}}
    "annotations" common/read-only}
   {"name" "get_cursor_important_positions"
    "title" "Landmarks near the person's caret"
    "description" "Structurally important lines near the person's caret, ranked by nearness and strength."
    "inputSchema" {"type" "object"
                   "properties" {"file" {"type" "string"
                                         "description" (str "A file the caret has been in, absolute or relative to the "
                                                            "workspace folder; leave it out for the caret's own file")}
                                 "limit" {"type" "integer" "minimum" 1 "maximum" 50 "default" 10
                                          "description" "Most landmarks to return"}}}
    "annotations" common/read-only}])

(def wavescope-bands
  ":fine is the nearest lines in full. :all adds outer signatures,
  sections, and nearby peaks."
  [:fine :all])

(def band-tools
  "These answer with several bands around a line."
  #{"query_wavelet_context" "get_cursor_context"})

(def ^:private fine-band-descriptions
  {"query_wavelet_context" (str "The exact lines of a file nearest one line, a fifth of the radius on either side and "
                                "at least ten. Reads part of a file without reading all of it; page_details "
                                "outlines a whole one.")
   "get_cursor_context" (str "The exact lines nearest the person's caret, in the file it is in, or in another file it "
                             "was last in when that file is named.")})

(defn listed-wavescope-tools [bands]
  (if (= :all bands)
    wavescope-tools
    (mapv (fn [tool]
            (if-let [description (get fine-band-descriptions (get tool "name"))]
              (assoc tool "description" description)
              tool))
          wavescope-tools)))

(defn fine-band-only
  "Leaves out the peaks too, which mostly repeat the band's lines. `answer`
  has string keys."
  [answer]
  (if (map? (get answer "bands"))
    (-> answer
        (update "bands" select-keys ["fine"])
        (dissoc "waveletPeaks"))
    answer))

(defn summary-by-line
  "Puts get_summary_at_scale's lines in line order, with the gaps marked again."
  [text]
  (let [read-entry (fn [line]
                     (if-let [[_ position content] (re-matches #"\[(\d+)\] (.*)" line)]
                       {:peak (parse-long position) :content content}
                       (when-let [[_ first-line last-line] (re-matches #"\[(\d+)-(\d+)\] \.\.\." line)]
                         {:gap [(parse-long first-line) (parse-long last-line)]})))
        entries (map read-entry (string/split-lines text))
        peaks (->> entries (filter :peak) (sort-by :peak) (partition-by :peak) (map first))]
    (if (or (empty? peaks) (some nil? entries))
      text
      (let [named-lines (mapcat #(if (:peak %) [(:peak %)] (:gap %)) entries)
            range-end (apply max named-lines)
            gap (fn [first-line last-line] (str "[" first-line "-" last-line "] ..."))
            [parts last-shown] (reduce (fn [[parts previous] {:keys [peak content]}]
                                         [(cond-> parts
                                            (> peak (inc previous)) (conj (gap (inc previous) (dec peak)))
                                            true (conj (str "[" peak "] " content)))
                                          peak])
                                       [[] (dec (apply min named-lines))]
                                       peaks)]
        (string/join "\n" (cond-> parts
                             (< last-shown range-end) (conj (gap (inc last-shown) range-end))))))))

(defn positions-under
  "For get_important_positions' answer, parsed with string keys. Give
  `searched-folder` as the workspace names it, with forward slashes and no
  trailing one, or blank for the workspace itself."
  [search-answer searched-folder]
  (if (or (string/blank? searched-folder) (not (sequential? (get search-answer "positions"))))
    search-answer
    (update search-answer "positions"
            (partial mapv (fn [{file-name "filename" label "label" :as position}]
                            (if-not file-name
                              position
                              (let [workspace-name (str searched-folder "/" file-name)]
                                (cond-> (assoc position "filename" workspace-name)
                                  label (assoc "label" (string/replace label
                                                                       (str "(" file-name ")")
                                                                       (str "(" workspace-name ")")))))))))))

(defn wavescope-read
  "What a call read, {:path :start :end :line :doing}, one-based.
  `shown-range` is zero-based."
  [tool-name arguments shown-range]
  (let [file (get arguments "file")
        file-name (presence/file-name file)
        center (let [given (get arguments "center")] (when (number? given) (max 0 (int given))))
        ;; wavescope shows a fifth of its radius around the center in full,
        ;; and at least ten lines. The radius is 300 unless given.
        default-radius 300
        least-reach 10
        shown (cond
                (and (sequential? shown-range) (= 2 (count shown-range)) (every? number? shown-range))
                {:start (inc (int (first shown-range))) :end (inc (int (second shown-range)))}

                center
                (let [radius (let [given (get arguments "radius")] (if (number? given) (int given) default-radius))
                      reach (max least-reach (quot radius 5))]
                  {:start (inc (max 0 (- center reach))) :end (inc (+ center reach))}))
        at-center (when center {:line (inc center)})]
    (case tool-name
      "query_wavelet_context" (merge {:path file :doing (str "reading " file-name " around line " (inc (or center 0)))}
                                     shown at-center)
      "get_cursor_context" (merge {:path file :doing "reading around the person's caret"} shown at-center)
      "get_cursor_important_positions" (merge {:path file :doing "finding landmarks near the person's caret"} at-center)
      "get_summary_at_scale" (let [start (get arguments "start")
                                   end (get arguments "end")]
                               (if (and (number? start) (number? end))
                                 (let [first-line (inc (max 0 (int start)))
                                       last-line (max first-line (inc (int end)))]
                                   {:path file :start first-line :end last-line
                                    :doing (str "summarizing " file-name ", lines " first-line "-" last-line)})
                                 {:path file :doing (str "summarizing " file-name)}))
      "get_important_positions" (if file
                                  {:path file :doing (str "finding landmarks in " file-name)}
                                  {:doing (str "finding landmarks across " (presence/file-name (get arguments "directory")))})
      "diff_wavelet_context" {:path file :doing (str "comparing " file-name " with " (get arguments "baseRef"))}
      "get_complexity_heatmap" {:path file :doing (str "finding the dense code in " file-name)}
      nil)))
