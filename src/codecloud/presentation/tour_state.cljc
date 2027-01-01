(ns codecloud.presentation.tour-state
  "The tours found, and the one being given. While one is, the board shows
  in the cloud's place, which stays as it was."
  (:require [clojure.string :as string]
            [codecloud.collections :as collections]
            [codecloud.counting :refer [line-span]]
            [codecloud.model.excerpt :as excerpt]
            [codecloud.model.source :as source]
            [codecloud.model.tour :as tour]
            [codecloud.model.tour-writing :as tour-writing]
            [codecloud.presentation.choices :as choices]
            [codecloud.presentation.definitions :as definitions]
            [codecloud.presentation.edit-session :as edit-session]
            [codecloud.presentation.file-texts :as file-texts]
            [codecloud.presentation.handling :refer [changed quietly remember remembered send-effect unchanged with-notice]]
            [codecloud.presentation.kept-parts :as kept-parts]
            [codecloud.presentation.page :as page]
            [codecloud.presentation.presence-state :as presence-state]
            [codecloud.presentation.proposal :as proposal]
            [codecloud.presentation.shown :as shown]
            [codecloud.presentation.tour-agent :as tour-agent]))

(def none-found
  ":invitation is to a tour that has just appeared, {:path :title
  :slide-count}, with :later? once put off. :places, which the host
  remembers, has the slide each tour was left at, {path {:card :slide
  :slide-count}}, and :returning-to is the `place` to open a tour at that
  the jump trail leads back to."
  {:paths [] :invitation nil :places {}})

(defn touring? [state]
  (some? (:tour state)))

(def ^:private of-one-slide
  "What of a tour is gone once another slide shows: the titles :chosen on
  slide 0, the option whose change shows before it is made, :trying it, the
  definitions looked up, which are :asides, and what typing keeps."
  [:chosen :trying :asides :kept-parts :proposed])

;; Starting and leaving

(defn- cards-and-replies
  "The replies are kept beside the cards, and a card that is as it was is
  the same object, so that the board draws no slide again for an answer."
  [cards cards-before]
  (let [known (into {} (map (juxt identity identity)) cards-before)]
    {:cards (mapv #(let [card (dissoc % :replies)] (get known card card)) cards)
     :replies (reduce (fn [found {:keys [title replies]}]
                        (cond-> found (seq replies) (update title (fnil into []) replies)))
                      {}
                      cards)}))

(def ^:private of-one-sitting
  "What of a tour stays while its file changes: when something was last
  :said-at, the titles of cards with an :unread answer, whether the agent's
  :shell? shows over the board, whether :agent-writes?, and whether one
  answers :by-file?."
  [:said-at :unread :shell? :agent-writes? :by-file?])

(defn- newly-answered
  "The titles of cards that got an answer while another was shown."
  [{:keys [tour] :as state} replies]
  (for [[title texts] replies
        :when (and (> (count texts) (count (get-in tour [:replies title])))
                   (not= title (:title (choices/card state))))]
    title))

(defn- by-file?
  "Whether an agent that isn't connected has just shown that it is there:
  by its answer or its name in the tour's file, or by the new tour itself."
  [{:keys [tour tours presence]} {:keys [path] sent :tour}]
  (let [giver (tour/giver sent)
        reply-count (fn [replies] (reduce + (map count replies)))
        on-tour (presence-state/agent-on-tour (presence-state/connected-agents presence) path)]
    (and (nil? on-tour)
         (if (= path (:path tour))
           (or (and giver (not= giver (:giver tour)))
               (> (reply-count (map :replies (:cards sent))) (reply-count (vals (:replies tour)))))
           (and giver (= path (get-in tours [:invitation :path])))))))

(defn- slide-of
  "The number of the slide with the card called `title`, or nil."
  [cards title]
  (let [index (.indexOf (mapv :title cards) title)]
    (when-not (neg? index) (inc index))))

;; Slides on the jump trail

(defn place
  "Of the slide shown, or nil outside of a tour. Its card's title finds it
  again after others have come before it."
  [{{:keys [path title slide asides]} :tour :as state}]
  (when path
    (let [[label description] (if (zero? slide)
                                [title (str "the tour “" title "”")]
                                [(str "Slide " slide) (str "slide " slide " of “" title "”")])]
      {:tour path
       :slide slide
       :card (:title (choices/card state))
       :asides (vec asides)
       :label label
       :description description})))

(defn- slide-at [cards {:keys [card slide]}]
  (or (slide-of cards card) (min slide (count cards))))

(defn same-slide?
  "Whether the same shows in both states. It does when its tour's file
  gives the card another name or number."
  [before after]
  (let [{:keys [path slide cards asides]} (:tour before)
        {path-after :path slide-after :slide cards-after :cards asides-after :asides} (:tour after)]
    (and (= path path-after)
         (= (seq asides) (seq asides-after))
         (or (= slide slide-after)
             (and (not (identical? cards cards-after))
                  (= (:title (choices/card before)) (:title (choices/card after))))))))

(defn left-at
  "[slide slide-count] to go on from in the tour at `path`, or nil at its
  start, or once it was walked to its end."
  [{:keys [tours]} path]
  (let [{:keys [slide slide-count]} (get-in tours [:places path])]
    (when (and slide (< 0 slide slide-count))
      [slide slide-count])))

(defn- resumed-slide
  "Going to and fro between tours finds each as it was. One that starts goes
  on where it was left, unless it is new or its card is gone."
  [{:keys [tour tours] :as state} {:keys [path anew?] {:keys [cards]} :tour}]
  (or (when (and (not anew?) (or tour (left-at state path)))
        (slide-of cards (get-in tours [:places path :card])))
      0))

(defn- to-make-at-once
  "The titles of cards with a change that is new, once the person lets the
  agent write. They let it for as long as this tour is open."
  [{:keys [tour]} {:keys [path] sent :tour}]
  (when (and (:agent-writes? tour) (= path (:path tour)))
    (let [known (into #{} (map :change) (:cards tour))]
      (for [{:keys [title change] :as card} (:cards sent)
            :when (and change (not (known change)) (not (tour/sketch? card)) (some #{:accept} (tour/options card)))]
        title))))

(defn- take-tour
  "A tour sent again, as when its file changes, stays at its slide, and
  while the file has a mistake it stays as it was."
  [{:keys [tour tours] :as state} {:keys [path problems answers made documents] sent :tour :as message}]
  (let [again? (= path (:path tour))
        returning-to (when (= path (get-in tours [:returning-to :tour])) (:returning-to tours))
        slide (cond
                again? (or (slide-of (or (:cards sent) (:cards tour)) (:title (choices/card state))) (:slide tour))
                returning-to (slide-at (:cards sent) returning-to)
                :else (resumed-slide state message))
        title (or (:title (or sent (when again? tour))) (tour/tour-name path))
        {:keys [cards replies]} (if sent
                                  (cards-and-replies (:cards sent) (when again? (:cards tour)))
                                  (when again? tour))
        same-card? (and again? (= (choices/card state) (choices/card {:tour {:cards cards :slide slide}})))]
    (reduce edit-session/take-document
            (assoc (cond-> state (not same-card?) shown/stop-editing)
                   :menu nil
                   :tours (cond-> tours
                            (= path (get-in tours [:invitation :path])) (assoc :invitation nil)
                            returning-to (dissoc :returning-to))
                   :tour (merge (when same-card? (select-keys tour of-one-slide))
                                (when again? (update (select-keys tour of-one-sitting) :unread (fnil into #{}) (newly-answered state replies)))
                                (when returning-to (select-keys returning-to [:asides]))
                                (when (by-file? state message) {:by-file? true})
                                {:path path
                                 :title title
                                 :giver (if sent (tour/giver sent) (when again? (:giver tour)))
                                 :cards (or cards [])
                                 :replies replies
                                 :problems problems
                                 :answers answers
                                 :made made
                                 :slide (min (count cards) slide)}))
            documents)))

(defn- take-tour-and-write [state message]
  (let [titles (vec (to-make-at-once state message))
        taken (take-tour state message)]
    (if (seq titles)
      (changed taken (send-effect :view/pick {:titles titles :picked :accept :by-agent? true}))
      (unchanged taken))))

(defn- open-effect [path]
  (send-effect :view/open-tour {:path path}))

(defn- start-tour
  "After an invitation, the agent it is from is followed, unless another is."
  [{:keys [tours presence] :as state} path]
  (let [invited-by (when (= path (get-in tours [:invitation :path])) (presence-state/tour-maker presence path))]
    (changed (cond-> state (and invited-by (nil? (:following presence))) (assoc-in [:presence :following] (:id invited-by)))
             (open-effect path))))

(defn leave-tour
  "The host saves what the slide changed."
  [state]
  (if (touring? state)
    (changed (edit-session/without-files-outside (assoc (shown/stop-editing state) :tour nil :menu nil))
             (send-effect :view/close-tour {}))
    (unchanged state)))

;; Walking

(defn- go-to-slide
  "Leaving a slide saves what it changed."
  [{:keys [tour tours] :as state} slide]
  (let [slide-count (count (:cards tour))]
    (if (and (<= 0 slide slide-count) (not= slide (:slide tour)))
      (let [{:keys [title]} (get (:cards tour) (dec slide))
            places (assoc (:places tours) (:path tour) {:card title :slide slide :slide-count slide-count})]
        (changed (assoc (shown/stop-editing state)
                        :menu nil
                        :tours (assoc tours :places places)
                        :tour (-> (reduce dissoc tour of-one-slide)
                                  (assoc :slide slide)
                                  (update :unread disj title)))
                 (send-effect :view/leave-slide {})
                 (remember :tour-places places)))
      (unchanged state))))

(defn tour-number
  "Where the tour being given stands among those found, counted from one.
  0 when it isn't there."
  [{:keys [tour tours]}]
  (inc (.indexOf (:paths tours) (:path tour))))

(defn- change-tour [state step]
  (if-let [path (get-in state [:tours :paths (+ step (dec (tour-number state)))])]
    (changed state (open-effect path))
    (unchanged state)))

;; Definitions looked up, each in place of the slide's code

(defn look-up
  "`location` is a definition's, or another place in a file."
  [{:keys [working-snapshot] :as state} {:keys [namespace-id path line end-line]}]
  (let [lines-after 12
        end (or end-line
                (:end-line (definitions/enclosing-definition working-snapshot namespace-id path line))
                (+ line lines-after))]
    (unchanged (-> (shown/stop-editing (assoc state :menu nil))
                   (update-in [:tour :asides] (fnil conj []) {:file path :show [[line end]] :light [[line line]]})))))

(defn- put-aside
  "Back to the slide's own code."
  [state]
  (if (seq (get-in state [:tour :asides]))
    (put-aside (kept-parts/without-aside state))
    state))

(defn step-back
  "From a definition looked up to where it was looked up from."
  [state]
  (unchanged (cond-> state
               (seq (get-in state [:tour :asides])) (-> shown/stop-editing kept-parts/without-aside))))

(defn step-out
  "One step back, or out of the tour."
  [state]
  (if (seq (get-in state [:tour :asides]))
    (step-back state)
    (leave-tour state)))

(defn- with-asides
  "Shows the definitions that were looked up when the slide was left."
  [state asides]
  (let [open (get-in state [:tour :asides])]
    (cond
      (= (seq open) (seq asides)) state
      (= (seq open) (seq (take (count open) asides))) (assoc-in state [:tour :asides] asides)
      :else (with-asides (kept-parts/without-aside state) asides))))

(defn return-to
  "To a `place` on the jump trail. That of another tour shows once the host
  has given the tour."
  [{:keys [tour] :as state} {:keys [asides] tour-path :tour :as place}]
  (if (= tour-path (:path tour))
    (update (go-to-slide (shown/stop-editing state) (slide-at (:cards tour) place)) :state with-asides asides)
    (changed (assoc-in state [:tours :returning-to] place) (open-effect tour-path))))

;; Picking

(defn- modify
  "Makes the change, unless it is made, and puts the caret in it."
  [state]
  (let [at-code (put-aside state)
        path (:file (first (:change (choices/proposal at-code (choices/card at-code)))))
        open? (proposal/open? at-code)
        {made :state effects :effects} (if open? (proposal/make-change at-code path) (unchanged at-code))
        told (when open? (tour-agent/told-of-pick state [(:title (choices/card state))] :modify))]
    (if (proposal/open? made)
      {:state made :effects effects}
      (if-let [{changed-path :path position :position} (proposal/changed-place made)]
        (let [begun (:state (edit-session/begin-on-slide made {:piece (kept-parts/piece-showing made changed-path)
                                                               :path changed-path :position position}))]
          (apply changed begun (concat effects [told [:focus-editor]])))
        (unchanged (with-notice made "It isn't clear any more where this change went."))))))

(defn- pick
  "The host makes the changes, and then says how the cards stand."
  [{:keys [tour] :as state} titles picked]
  (let [state (put-aside (cond-> state (get-in state [:editing :proposed?]) shown/stop-editing))
        target (:go (tour/option-called (choices/card state) picked))
        {gone :state effects :effects} (if target
                                         (go-to-slide state (slide-of (:cards tour) target))
                                         (unchanged state))]
    (apply changed gone (send-effect :view/pick {:titles titles :picked picked}) (tour-agent/told-of-pick state titles picked) effects)))

(defn- choose-cards
  "Chooses them all, or none of them when all are chosen."
  [state titles]
  (update-in state [:tour :chosen]
             (fn [chosen]
               (let [chosen (or chosen #{})]
                 (if (every? chosen titles) (reduce disj chosen titles) (into chosen titles))))))

(defn- take-answers
  "While an edit is on its way, what the host tells is from before it, and
  it tells again once the typing rests."
  [{:keys [buffers] :as state} {:keys [path answers made]}]
  (let [on-its-way? (fn [{:keys [revision acked]}] (not= revision (or acked 0)))]
    (if (or (not= path (get-in state [:tour :path])) (some on-its-way? (vals buffers)))
      state
      (update state :tour #(-> % (dissoc :trying) (assoc :answers answers :made made))))))

;; Talking

(defn- say-on-card
  "To whoever gives the tour."
  [{:keys [tour] :as state} text now]
  (let [{:keys [title]} (choices/card state)
        said (string/trim text)
        reply-count (count (get-in tour [:replies title]))]
    (if (or (nil? title) (string/blank? said))
      (unchanged state)
      (changed (update state :tour #(assoc (tour/with-said % title said reply-count) :said-at now))
               (send-effect :view/say {:title title :text said :after reply-count})
               (tour-agent/told-on-cards state [title] (str "typed: " said))))))

;; Finding and making

(defn- take-tours [state {:keys [paths]}]
  (update state :tours (fn [{:keys [invitation places] :as tours}]
                         (assoc tours
                                :paths (vec paths)
                                :places (select-keys places paths)
                                :invitation (when (some #(= (:path invitation) %) paths) invitation)))))

(defn- file-in-hand
  "The one being edited, or that of the page brought closer."
  [{:keys [editing focused-id snapshot]}]
  (or (:path editing)
      (page/primary-path (get-in snapshot [:namespaces focused-id]))))

(defn- card-about
  "A slide of the lines selected on a page, or of its whole file."
  [{:keys [working-snapshot] :as state} page-id]
  (let [{:keys [lines] selected-path :path} (shown/selected-lines state page-id)
        page (get-in working-snapshot [:namespaces page-id])
        path (or selected-path (page/primary-path page))
        file-name (source/file-name path)
        part (when lines
               (tour-writing/part-for (:lines (file-texts/file-now state path)) (excerpt/definitions-of (:definitions page) path) lines))]
    {:title (cond
              (symbol? part) (str part " in " file-name)
              lines (str file-name ", " (apply line-span lines))
              :else file-name)
     :code [(cond-> {:file path} part (assoc :show [part]))]
     :say tour/words-to-come}))

;; The divider

(defn board-split
  "The share of the board its code takes."
  [chosen]
  (let [least 0.25
        most 0.75]
    (if (number? chosen) (collections/clamp least most chosen) 0.5)))

(def message-handlers
  {:host/tour take-tour-and-write
   :host/answers (quietly take-answers)
   :host/tours (quietly take-tours)
   :host/tour-invitation (quietly (fn [state message]
                                    (assoc-in state [:tours :invitation] (select-keys message [:path :title :slide-count]))))})

(def handlers
  {:start-tour start-tour
   :leave-tour leave-tour
   :change-tour change-tour
   :go-to-slide go-to-slide
   :step-slide (fn [state step] (go-to-slide state (+ step (get-in state [:tour :slide] 0))))
   :pick pick
   :modify modify
   :say-on-card say-on-card
   :let-agent-write (quietly (fn [state writes?] (assoc-in state [:tour :agent-writes?] writes?)))
   :undo-picks (fn [state titles]
                 (changed state
                          (send-effect :view/undo-picks {:titles titles})
                          (tour-agent/told-on-cards state titles "took back what I had picked.")))
   :try-option (quietly (fn [state option] (assoc-in (put-aside (shown/stop-editing state)) [:tour :trying] option)))
   :step-back step-back
   :open-seam (quietly kept-parts/open-seam)
   :choose-cards (quietly choose-cards)
   :put-off-tour (quietly #(assoc-in % [:tours :invitation :later?] true))
   :new-tour (fn [state] (changed state (send-effect :view/new-tour {:path (file-in-hand state)})))
   :add-to-tour (fn [state page-id] (changed state (send-effect :view/add-to-tour {:card (card-about state page-id)})))
   :review-changes (fn [state paths] (changed state (send-effect :view/review-changes {:paths paths})))
   :open-beside (fn [state path line] (changed state (send-effect :view/open-beside {:path path :line line})))
   :resize-board (remembered :board-split [:board-split] (fn [_state share] (board-split share)))
   :need-tour-sources (fn [state namespace-ids]
                        (let [[asked source-effect] (shown/request-sources state namespace-ids)]
                          (if source-effect (changed asked source-effect) (unchanged state))))})
