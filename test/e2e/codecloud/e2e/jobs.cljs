(ns codecloud.e2e.jobs
  "Every job. :needs is what the run prepares first, :estimate its seconds
  on two cores, and :timeout when it is stopped, ten minutes unless given.")

(defn- harness-job [job-name driver estimate]
  {:name job-name :driver driver :needs #{:harness} :estimate estimate})

(defn- vscode-job [job-name driver estimate]
  {:name job-name :driver driver :needs #{:vscode} :estimate estimate})

(def jobs
  [{:name "unit-node" :command ["clojure" "-M:build" "test"] :estimate 120 :timeout 1800}
   {:name "unit-jvm" :command ["clojure" "-M:test-jvm"] :estimate 15 :timeout 1800}
   {:name "goldens" :driver "goldens.cljs" :needs #{:cli} :estimate 5}
   {:name "language-adapters" :driver "language_adapters.cljs" :needs #{:cli} :estimate 180 :timeout 1800}
   {:name "many-files" :driver "many_files.cljs" :needs #{:cli :harness} :estimate 60 :timeout 1800}
   (harness-job "harness-cloud" "harness_cloud.cljs" 25)
   (harness-job "harness-editing" "harness_editing.cljs" 50)
   (harness-job "harness-repl" "harness_repl.cljs" 60)
   (harness-job "harness-grid" "harness_grid.cljs" 40)
   (harness-job "harness-definitions" "harness_definitions.cljs" 45)
   (harness-job "harness-agents" "harness_agents.cljs" 60)
   (harness-job "harness-panes" "harness_panes.cljs" 50)
   (harness-job "harness-environments" "harness_environments.cljs" 35)
   (harness-job "harness-windows" "harness_windows.cljs" 25)
   (harness-job "harness-models" "harness_models.cljs" 25)
   (harness-job "harness-graphics-card" "harness_graphics_card.cljs" 40)
   (harness-job "harness-menus" "harness_menus.cljs" 20)
   (harness-job "harness-asking" "harness_asking.cljs" 30)
   (harness-job "harness-colors" "harness_colors.cljs" 70)
   (harness-job "harness-changes" "harness_changes.cljs" 30)
   (harness-job "harness-history" "harness_history.cljs" 40)
   (harness-job "harness-tours" "harness_tours.cljs" 30)
   (harness-job "harness-slide-view" "harness_slide_view.cljs" 30)
   (harness-job "harness-tour-talk" "harness_tour_talk.cljs" 25)
   (harness-job "harness-choices" "harness_choices.cljs" 25)
   (harness-job "harness-slide-typing" "harness_slide_typing.cljs" 25)
   (harness-job "harness-review" "harness_review.cljs" 25)
   {:name "harness-frames" :driver "harness_frames.cljs" :needs #{:cli :harness} :estimate 60}
   (vscode-job "vscode-basics" "vscode_basics.cljs" 60)
   (vscode-job "vscode-agents" "vscode_agents.cljs" 50)
   (vscode-job "vscode-editing" "vscode_editing.cljs" 65)
   (vscode-job "vscode-repl" "vscode_repl.cljs" 40)
   (vscode-job "vscode-shells" "vscode_shells.cljs" 55)
   (vscode-job "vscode-windows" "vscode_windows.cljs" 40)
   (vscode-job "vscode-features" "vscode_features.cljs" 60)
   (vscode-job "vscode-settings" "vscode_settings.cljs" 30)
   (vscode-job "vscode-history" "vscode_history.cljs" 30)
   (vscode-job "vscode-tours" "vscode_tours.cljs" 45)
   (vscode-job "vscode-choices" "vscode_choices.cljs" 50)
   (vscode-job "vscode-review" "vscode_review.cljs" 50)
   (vscode-job "vscode-tour-agent" "vscode_tour_agent.cljs" 70)
   (vscode-job "vscode-assistant" "vscode_assistant.cljs" 50)
   (vscode-job "vscode-models" "vscode_models.cljs" 60)
   {:name "vscode-many-files" :driver "vscode_many_files.cljs" :needs #{:vscode} :estimate 80 :timeout 1800}])
