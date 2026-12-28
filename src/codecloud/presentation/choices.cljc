(ns codecloud.presentation.choices
  "What can be picked on a tour's cards, how each stands, and picking many
  on the first slide. Going on with :next picks nothing."
  (:require [codecloud.model.tour :as tour]))

(defn card
  "The one shown. nil on slide 0, which shows all the others."
  [{{:keys [cards slide]} :tour}]
  (when slide
    (get cards (dec slide))))

(defn- picked-on [{:keys [tour]} {:keys [title]}]
  (get-in tour [:answers title :picked]))

(defn standing
  ":open, :accepted, :changed, :rejected, or for an option of the card's
  own :picked. nil for a card without choices."
  [state card]
  (when (some #(not= :next %) (tour/options card))
    (case (picked-on state card)
      nil :open
      :accept :accepted
      :modify :changed
      :reject :rejected
      :picked)))

(defn proposal
  "{:change :side :spots :standing}: the change that was picked on the
  card's slide, or else the one it offers. nil for none."
  [{:keys [tour] :as state} card]
  (when-let [decision (some #(tour/decision card %) [(picked-on state card) (:trying tour) :accept])]
    (assoc decision
           :spots (get-in tour [:made (:title card)])
           :standing (standing state card))))

(defn standing-words [state card]
  (case (standing state card)
    :open "Open"
    :accepted "Accepted"
    :changed "Changed"
    :rejected "Rejected"
    :picked (picked-on state card)
    nil))

;; The buttons of a slide

(def ^:private labels
  {:accept "Accept" :modify "Modify" :reject "Reject"})

(def ^:private hints
  "Said so that they hold for a change that is in the files already, too."
  {:accept "Use the new code"
   :modify "Use the new code, and type on it"
   :reject "Use the old code"})

(defn- next-button [{{:keys [cards slide]} :tour} hint]
  (if (< slide (count cards))
    {:label "Next" :look :next :hint (str "Go on" hint) :event [:step-slide 1]}
    {:label "All slides" :look :next :hint (str "Go back to the first slide" hint) :event [:go-to-slide 0]}))

(defn- option-button
  "An option whose change isn't the one that shows, shows it first."
  [state {:keys [title] :as card} option]
  (let [picks (if (map? option) (:label option) option)
        {:keys [change side]} (tour/decision card picks)
        shows? (or (not= :new side) (= change (:change (proposal state card))))]
    {:label (get labels picks picks)
     :look (cond
             (keyword? option) option
             (and change shows?) :trying
             :else :own)
     :hint (cond
             (not shows?) "Show this change. Press again to make it."
             (:go option) (str "Go to “" (:go option) "”")
             :else (get hints picks (when change "Make this change")))
     :event (cond
              (not shows?) [:try-option picks]
              (= :modify picks) [:modify]
              :else [:pick [title] picks])}))

(defn buttons
  "[{:label :look :hint :event}] for the slide shown. Once something is
  picked, they go on from there."
  [state]
  (let [{:keys [title] :as card} (card state)
        picked (picked-on state card)]
    (cond
      (or (nil? picked) (:go (tour/option-called card picked)))
      (mapv #(if (= :next %) (next-button state "") (option-button state card %)) (tour/options card))

      :else
      (cond-> [(next-button state ", which saves the change")]
        (= :new (:side (tour/decision card picked)))
        (conj {:label "Modify" :look :modify :hint "Type on it" :event [:modify]})
        true
        (conj {:label "Undo" :look :undo :hint "Take this back" :event [:undo-picks [title]]})))))

;; Many at once

(defn many
  "What the first slide offers for the cards whose changes can be accepted,
  except sketches, which are accepted one by one on their own slides.
  :kinds are [{:kind :titles :chosen?}], all of them first, :to-accept and
  :to-undo are titles of those chosen, and :open counts what is left."
  [{{:keys [cards chosen]} :tour :as state}]
  (let [acceptable (filter #(and (:change %) (not (tour/sketch? %)) (some #{:accept} (tour/options %))) cards)
        titles-of (partial mapv :title)
        kind-of (fn [kind found]
                  (let [titles (titles-of found)]
                    {:kind kind :titles titles :chosen? (every? (or chosen #{}) titles)}))
        by-kind (group-by :kind (filter :kind acceptable))
        kinds (for [kind (distinct (keep :kind acceptable))
                    ;; One that holds every card is the same as all of them.
                    :when (< (count (get by-kind kind)) (count acceptable))]
                (kind-of kind (get by-kind kind)))
        chosen-cards (filter (comp (or chosen #{}) :title) acceptable)]
    (when (seq acceptable)
      {:open (count (filter #(= :open (standing state %)) cards))
       :kinds (into [(kind-of nil acceptable)] kinds)
       :acceptable (set (titles-of acceptable))
       :to-accept (titles-of (filter #(= :open (standing state %)) chosen-cards))
       :to-undo (titles-of (remove #(= :open (standing state %)) chosen-cards))})))
