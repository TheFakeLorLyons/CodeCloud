(ns codecloud.presentation.palette
  "Every color of the day and night skies, in Oklch. Bright red is for
  parse errors, deeper red for cycles, amber for import loops, and black
  for languages read only as text."
  (:require [codecloud.collections :as collections]
            [codecloud.languages.catalog :as catalog]
            [codecloud.presentation.color :as color]))

(def ^:private themes
  "Dusk holds only what day and night pass through."
  {:day {:importance-low [0.80 0.03 150]
         :importance-high [0.60 0.165 148]
         :page-cycle [0.97 0.02 28]
         :page-parse-error [0.91 0.065 25]
         :cycle [0.52 0.17 27]
         :cycle-warning [0.70 0.16 70]
         :parse-error [0.58 0.235 28]
         :cloud [0.99 0.004 240]
         :cloud-shade [0.86 0.022 245]
         :ink [0.27 0.03 255]
         :ink-soft [0.46 0.025 255]
         :edge [0.42 0.05 255]
         :edge-strong [0.30 0.08 255]
         :panel [0.985 0.005 250]
         :panel-edge [0.86 0.02 250]
         :complection-low [0.80 0.02 80]
         :complection-high [0.66 0.15 72]
         :length-low [0.80 0.03 290]
         :length-high [0.52 0.17 290]
         :changes-low [0.46 0.008 145]
         :changes-high [0.74 0.21 145]
         :line-added [0.70 0.19 146]
         :line-changed [0.80 0.17 86]
         :line-removed [0.62 0.22 25]
         :line-missing [0.56 0.012 260]
         :line-committed [0.74 0.012 260]
         :line-lit [0.88 0.17 98]
         :board [0.988 0.003 240]
         :accent [0.50 0.15 268]
         :selection [0.84 0.08 250]
         :bracket-match [0.80 0.09 195]
         :inspect-gold [0.60 0.14 78]
         :inspect-glow [0.84 0.17 88]
         :find-match [0.62 0.15 150]
         :find-current [0.52 0.17 148]
         :problem-error [0.56 0.21 27]
         :problem-warning [0.68 0.15 68]
         :problem-information [0.55 0.13 250]
         :sky-zenith [0.63 0.12 245]
         :sky-horizon [0.93 0.035 215]
         :sun [0.97 0.06 90]}
   :night {:importance-low [0.46 0.025 150]
           :importance-high [0.82 0.16 150]
           :page-cycle [0.27 0.05 28]
           :page-parse-error [0.32 0.12 27]
           :cycle [0.76 0.13 28]
           :cycle-warning [0.82 0.15 75]
           :parse-error [0.65 0.24 28]
           :cloud [0.52 0.03 262]
           :cloud-shade [0.30 0.04 268]
           :ink [0.96 0.008 255]
           :ink-soft [0.80 0.02 255]
           :edge [0.84 0.04 280]
           :edge-strong [0.94 0.05 280]
           :panel [0.22 0.02 265]
           :panel-edge [0.36 0.03 265]
           :complection-low [0.46 0.02 80]
           :complection-high [0.84 0.14 78]
           :length-low [0.46 0.03 290]
           :length-high [0.78 0.14 290]
           :changes-low [0.38 0.008 145]
           :changes-high [0.85 0.22 145]
           :line-added [0.72 0.18 148]
           :line-changed [0.85 0.16 92]
           :line-removed [0.66 0.21 24]
           :line-missing [0.60 0.015 265]
           :line-committed [0.13 0.01 265]
           :line-lit [0.84 0.15 92]
           :board [0.27 0.022 215]
           :accent [0.80 0.12 268]
           :selection [0.48 0.1 265]
           :bracket-match [0.47 0.08 195]
           :inspect-gold [0.88 0.15 90]
           :inspect-glow [0.78 0.17 78]
           :find-match [0.86 0.14 150]
           :find-current [0.80 0.19 148]
           :problem-error [0.70 0.19 25]
           :problem-warning [0.83 0.15 78]
           :problem-information [0.74 0.12 250]
           :sky-zenith [0.16 0.05 272]
           :sky-horizon [0.30 0.065 262]
           :moon [0.95 0.02 85]
           :aurora [0.76 0.13 168]}
   :dusk {:sky-zenith [0.42 0.09 290]
          :sky-horizon [0.77 0.12 52]
          :cloud [0.88 0.06 45]
          :cloud-shade [0.6 0.07 335]}})

(def unclassified
  "Dark gray by night, where black would vanish."
  {:day [0.25 0.01 260] :night [0.40 0.01 260]})

(def chooser-colors
  "A deep and a light tone of twelve hues, clear of the reds."
  (let [hues [55 80 105 130 155 180 205 230 255 280 305 330]
        tones [{:day [0.54 0.15] :night [0.72 0.14]}
               {:day [0.70 0.13] :night [0.86 0.105]}]]
    (vec (for [{[day-lightness day-chroma] :day [night-lightness night-chroma] :night} tones
               hue hues]
           {:day [day-lightness day-chroma hue] :night [night-lightness night-chroma hue]}))))

(def ^:private other-language-accent
  "For an analyzed language without a color of its own."
  {:day [0.55 0.02 80] :night [0.72 0.02 80]})

(defn language-accent [theme-name family]
  (if (= :unclassified family)
    (get unclassified theme-name)
    (get (:accent (catalog/language family) other-language-accent) theme-name)))

(def syntax-colors
  {:day {:text [0.30 0.03 255]
         :comment [0.58 0.02 255]
         :string [0.50 0.12 150]
         :keyword [0.50 0.15 305]
         :number [0.55 0.14 45]
         :constant [0.55 0.14 45]
         :special [0.48 0.14 258]
         :definition [0.45 0.10 215]
         :reader [0.56 0.12 80]
         :bracket [0.62 0.02 255]
         :discard [0.70 0.01 255]
         :gutter [0.70 0.015 255]}
   :night {:text [0.90 0.015 255]
           :comment [0.64 0.02 255]
           :string [0.84 0.12 150]
           :keyword [0.80 0.12 305]
           :number [0.84 0.10 55]
           :constant [0.84 0.10 55]
           :special [0.80 0.12 258]
           :definition [0.86 0.09 215]
           :reader [0.86 0.10 85]
           :bracket [0.66 0.02 255]
           :discard [0.50 0.01 255]
           :gutter [0.52 0.02 255]}})

(defn theme-key
  "Turns over halfway through the dusk."
  [night-amount]
  (if (< night-amount 0.5) :day :night))

(defn color-of [theme-name color-key]
  (get-in themes [theme-name color-key]))

(defn- hex-table [colors-by-theme]
  (update-vals colors-by-theme #(update-vals % color/oklch->hex)))

(def ^:private theme-hexes (hex-table themes))

(defn hex-of [theme-name color-key]
  (get-in theme-hexes [theme-name color-key]))

(def ^:private blend-tones
  "How a blend becomes a page's edge and glass."
  {:day {:edge-lightness [0.42 0.80]
         :glass-lightness 0.955
         :glass-lightness-swing 0.08
         :glass-chroma-share 0.42
         :most-glass-chroma 0.072
         :gray-edge [0.62 0.012 250]
         :gray-glass [0.968 0.004 250]}
   :night {:edge-lightness [0.58 0.92]
           :glass-lightness 0.27
           :glass-lightness-swing 0.1
           :glass-chroma-share 0.5
           :most-glass-chroma 0.08
           :gray-edge [0.70 0.012 260]
           :gray-glass [0.245 0.008 262]}})

(defn- blended-oklch [theme-name blended]
  (let [{[least-edge most-edge] :edge-lightness
         :keys [glass-lightness glass-lightness-swing glass-chroma-share most-glass-chroma gray-edge gray-glass]}
        (get blend-tones theme-name)
        middle-edge (/ (+ least-edge most-edge) 2)]
    (if-let [[lightness chroma hue] blended]
      (let [edge-lightness (collections/clamp least-edge most-edge lightness)]
        {:accent [edge-lightness chroma hue]
         :panel [(+ glass-lightness (* glass-lightness-swing (- edge-lightness middle-edge)))
                 (min most-glass-chroma (* glass-chroma-share chroma))
                 hue]})
      {:accent gray-edge :panel gray-glass})))

(defn page-oklch
  "{:panel :accent}. An error or a cycle overrides the blend. With
  :paper?, as on the board, only the edge is colored."
  [theme-name {:keys [blend cyclic? cycle-warning? parse-error? paper?] :as color-spec}]
  (cond
    paper? (assoc (page-oklch theme-name (dissoc color-spec :paper?)) :panel (color-of theme-name :panel))
    parse-error? {:panel (color-of theme-name :page-parse-error) :accent (color-of theme-name :parse-error)}
    cyclic? {:panel (color-of theme-name :page-cycle) :accent (color-of theme-name :cycle)}
    :else (cond-> (blended-oklch theme-name (get blend theme-name))
            cycle-warning? (assoc :accent (color-of theme-name :cycle-warning)))))

(defn page-rgb [color-spec]
  (into {}
        (map (fn [theme-name]
               [theme-name (update-vals (page-oklch theme-name color-spec) color/oklch->rgb)]))
        [:day :night]))

(defn- pulled-hue [oklch hue pull]
  (let [[_ green-red blue-yellow] (color/oklch->oklab oklch)
        [_ pull-green-red pull-blue-yellow] (color/oklch->oklab [0 pull hue])]
    (nth (color/oklab->oklch [0 (+ green-red pull-green-red) (+ blue-yellow pull-blue-yellow)]) 2)))

(def ^:private cloud-tints
  "By night a cloud only leans toward its folder's hue, since turning
  further passes through pink."
  {:day {:slight {:light [0.978 0.014] :shade [0.86 0.03]}
         :strong {:light [0.968 0.03] :shade [0.835 0.06]}}
   :night {:slight {:light [0.536 0.03] :shade [0.316 0.038] :lean 0.3}
           :strong {:light [0.54 0.036] :shade [0.32 0.046] :lean 0.5}}})

(defn folder-cloud-oklch [theme-name hue tint]
  (let [plain {:light (color-of theme-name :cloud)
               :shade (color-of theme-name :cloud-shade)}]
    (if-let [{:keys [lean] :as tones} (when hue (get-in cloud-tints [theme-name tint]))]
      (into {}
            (map (fn [tone]
                   (let [[lightness chroma] (get tones tone)
                         [_ plain-chroma :as plain-color] (get plain tone)]
                     [tone [lightness chroma (if lean
                                               (pulled-hue plain-color hue (* lean plain-chroma))
                                               hue)]])))
            [:light :shade])
      plain)))

(defn folder-cloud-rgb [hue tint]
  (into {}
        (map (fn [theme-name]
               [theme-name (update-vals (folder-cloud-oklch theme-name hue tint) color/oklch->rgb)]))
        [:day :night]))

(defn blended-rgb [color-key night-amount]
  (color/oklch->rgb (color/mix-oklch (color-of :day color-key) (color-of :night color-key) night-amount)))

(defn mix-rgb [[from-red from-green from-blue] [to-red to-green to-blue] share]
  [(+ from-red (* share (- to-red from-red)))
   (+ from-green (* share (- to-green from-green)))
   (+ from-blue (* share (- to-blue from-blue)))])
