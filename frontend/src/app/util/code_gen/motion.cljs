;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.util.code-gen.motion
  "The code of the animation of shapes (Penpot Motion) as the Motion tab
  of the Inspect and the plugin API give it: from the code model of the
  boards they are in (see `cltl/code-timelines`), which plays the
  animated component copies on their own clock, as the view mode does,
  with the classes the HTML of the Inspect gives the shapes."
  (:require
   [app.common.animation.css :as acss]
   [app.common.animation.export :as aexp]
   [app.common.animation.svg :as asvg]
   [app.common.data :as d]
   [app.common.data.macros :as dm]
   [app.common.files.helpers :as cfh]
   [app.common.logic.timelines :as cltl]
   [app.common.types.animation :as cta]
   [app.common.types.animation-code :as ctac]
   [app.common.types.shape-tree :as ctst]
   [app.main.data.exports.svg-vectors :as svgv]
   [app.util.code-gen.common :as cgc]
   [app.util.code-gen.markup-jsx :as jsx]
   [app.util.code-gen.style-css-values :as sv]
   [cuerdas.core :as str]))

(defn code-selector
  "The CSS selector of `shape` in the code of the Inspect: the class its
  HTML gives it."
  [shape]
  (dm/str "." (cgc/shape->selector shape)))

(defn code-units?
  "Whether the code of the Inspect plays the units of the split
  animations of `shape` one by one: a text it writes as HTML (not as SVG,
  see `cgc/svg-markup?`), whose characters or words it wraps (see
  `code-units`)."
  [shape]
  (and (cfh/text-shape? shape) (not (cgc/svg-markup? shape))))

(defn code-timelines
  "The code model of the board `board-id` of `page` (see
  `cltl/code-timelines`), playing by units the texts the code can play
  so (see `code-units?`)."
  [page files board-id]
  (cltl/code-timelines page files board-id :units? code-units?))

(defn svg-by-wasm?
  "Whether the Inspect and Copy as SVG write the SVG `markup-type` of a
  selection with the export of WASM (`wasm?`, the render-wasm feature):
  only while the boards of the selection, with its children, play
  nothing (`codes`, see `code-of-boards`). WASM draws the shapes as the
  canvas shows them, the animation preview included; for the Inspect it
  also cannot mark or leave out layers (see `mark-shape`,
  `without-guides`). An animated selection takes the code generation, at
  rest, unlike what `app.util.code-gen.markup-svg-wasm` asks of its
  callers."
  [markup-type wasm? codes]
  (and (= "svg" markup-type)
       (boolean wasm?)
       (empty? codes)))

(defn code-of-boards
  "The code model (see `code-timelines`) of each board the shapes of
  `ids` of `page` are in, by the name of the board; `files` holds the
  files of the components, by id."
  [page files ids]
  (let [objects (:objects page)
        boards  (->> (into #{} (keep #(cfh/get-shape-id-root-frame objects %)) ids)
                     (sort-by (fn [id] [(dm/get-in objects [id :name]) (str id)])))]
    (into [] (keep #(code-timelines page files %)) boards)))

(defn guide-ids
  "The helper layers of the boards the shapes of `ids` of `page` are in,
  as goal rings (see `cltl/guide-ids`), which the code of the Inspect
  leaves out as the exports do; `files` holds the files of the
  components, by id."
  [page files ids]
  (let [objects (:objects page)]
    (into #{}
          (comp (keep #(cfh/get-shape-id-root-frame objects %))
                (distinct)
                (mapcat #(cltl/guide-ids page files %)))
          ids)))

(defn- objects-without-guides
  "`objects` without the helper layers `guides` (see `guide-ids`)."
  [objects guides]
  (:objects (reduce #(ctst/delete-shape %1 %2 true) {:objects objects} guides)))

(defn without-guides
  "`[objects shapes]`: `objects` and the selected `shapes` of them (with
  the children of each) without the helper layers of the boards those
  are in (see `guide-ids`), which the code of the Inspect leaves out as
  the exports do; `page` has the timelines, `files` the files of the
  components, by id."
  [page files objects shapes]
  (let [guides (guide-ids page files (map :id shapes))]
    (if (empty? guides)
      [objects shapes]
      [(objects-without-guides objects guides)
       (into []
             (comp (remove #(contains? guides (:id %)))
                   (map #(d/update-when % :shapes (partial filterv (complement guides)))))
             shapes)])))

(defn code-units
  "`{text-id bases}`: the texts of `codes` (see `code-of-boards`) the code
  plays by units, with where their units are (see `cta/unit-timelines`),
  which their HTML wraps (`:code-units` of a shape, see
  `app.main.ui.shapes.text.html-text`)."
  [codes objects]
  (into {}
        (comp (mapcat (fn [{:keys [timeline copies]}] (cons timeline (map :timeline copies))))
              (mapcat #(cta/unit-timelines (cta/resolve-animations % objects) objects))
              (map (fn [[id {:keys [bases]}]] [id bases])))
        codes))

(defn with-code-units
  "`shape` with the units its HTML wraps, `:code-units`, when `units` (see
  `code-units`) has them."
  [shape units]
  (if-let [bases (get units (:id shape))]
    (assoc shape :code-units bases)
    shape))

(defn code-trims
  "The layers of the boards of `codes` (see `code-of-boards`) whose
  strokes the code trims: those their timelines, as they play, trim (the
  trim of a group plays on the layers in it, see `cta/resolve-animations`),
  of the ones it writes as SVG (see `cgc/svg-markup?`), but texts."
  [codes objects]
  (into #{}
        (comp (mapcat (fn [{:keys [timeline copies]}] (cons timeline (map :timeline copies))))
              (mapcat #(:tracks (cta/resolve-animations % objects)))
              (keep (fn [[id track]]
                      (let [shape (get objects id)]
                        (when (and (some? shape)
                                   (cgc/svg-markup? shape)
                                   (not (cfh/text-shape? shape))
                                   (some cta/trim-keyframe? (:keyframes track)))
                          id)))))
        codes))

(defn with-code-trims
  "`shape` marked `:code-trim` when the code trims its strokes (see
  `code-trims`), so its SVG has them ready for it (see
  `app.main.data.exports.svg-vectors/trimmed-markup`)."
  [shape trims]
  (cond-> shape
    (contains? trims (:id shape)) (assoc :code-trim true)))

(defn mark-shape
  "`shape` marked with what the code of the Inspect plays on its HTML: the
  units of a text it plays by units (`units`, see `code-units` and
  `with-code-units`), the trim of its strokes (`trims`, see `code-trims`
  and `with-code-trims`)."
  [shape units trims]
  (-> shape
      (with-code-units units)
      (with-code-trims trims)))

(defn marked-objects
  "`objects` as the code of the Inspect writes their HTML for the
  animation of the boards of `codes`: the texts it plays by units with
  their units (see `with-code-units`), the layers whose strokes it trims
  marked (see `with-code-trims`), and without the helper layers `guides`
  (see `guide-ids`)."
  [codes objects guides]
  (let [units   (code-units codes objects)
        trims   (code-trims codes objects)
        objects (cond-> objects
                  (seq guides) (objects-without-guides guides))]
    (d/update-vals objects #(mark-shape % units trims))))

(defn- trim-targets
  "The elements the trim of the strokes of `shape` plays on in the code of
  the Inspect: those its HTML marks `svgv/trim-attr` (see
  `svgv/trimmed-markup`), a rule for each place a piece of its outline
  starts (0 also for a stroke left whole), with the declarations of its
  trim from there. None of a shape the code draws as a box, whose border
  no trim dashes, or of a text."
  [shape]
  (when (and (cgc/svg-markup? shape) (not= :text (:type shape)))
    (for [from (distinct (cons 0 (map first (aexp/trim-pieces shape))))]
      [(dm/str (code-selector shape) " [" svgv/trim-attr "=\"" (svgv/trim-from from) "\"]")
       #(asvg/trim-declarations % from)])))

(def ^:private unit-options
  "How the CSS of the Inspect plays the units of a text (see
  `acss/timeline->css`): characters and words, the classes its HTML gives
  them, each turning around its middle, as blocks in the line, which CSS
  can transform."
  {:kinds #{:char :word}
   :selector (fn [text k] (dm/str (code-selector text) " .penpot-unit-" k))
   :origin (constantly "50% 50%")
   :display "inline-block"})

(defn- rest-transform
  "The transform the CSS of the Inspect gives `shape` of `objects` at
  rest, flat and without the camera of its board: its tilt is the
  animation's own (see `acss/frame-values`), and so is the camera, which
  it writes itself where it plays (see `acss/camera-transform`). The
  animation keeps it (see `acss/timeline->css`, `ctac/motion-react`)."
  [objects shape]
  (sv/get-value :transform (dissoc shape :rotate-x :rotate-y :translate-z) objects {:no-camera? true}))

(defn codes-css
  "CSS animating the layers of the boards of `codes` (see
  `cltl/code-timelines`), those of `ids` only when given, with the
  selectors of the code of the Inspect and keeping the transforms its CSS
  gives the shapes of `objects` at rest: for each board, its own timeline
  and, each on its own clock, those of the animated component copies in
  it. Nil when nothing of them animates."
  [codes objects ids]
  (let [options {:ids ids
                 :selector code-selector
                 ;; a layout child it turns, in an element of its own
                 :wrapper #(when (cgc/has-wrapper? objects %) (dm/str (code-selector %) "-wrapper"))
                 :transform (partial rest-transform objects)
                 :units (assoc unit-options :texts #(code-units? (get objects %)))
                 ;; on the strokes its SVG draws (see `code-trims`)
                 :trims trim-targets}]
    (some->> (seq codes)
             (mapcat (fn [{:keys [timeline copies]}] (cons timeline (map :timeline copies))))
             (map #(acss/timeline->css % objects options))
             (remove str/blank?)
             (seq)
             (str/join "\n\n"))))

(defn animation-css
  "CSS animating the shapes of `ids` of `page` in the code of the Inspect
  (see `codes-css`), for each board they are in; `files` holds the files
  of the components, by id. Nil when nothing of them animates."
  [page files ids]
  (codes-css (code-of-boards page files ids) (:objects page) ids))

(defn animation-json
  "The JSON data of the animation of the shapes of `ids` of `page` (see
  `ctac/motion-json`): of the board they are in, or a vector, one by
  board, when they are in more than one; nil when nothing of them
  animates or plays sound. `files` holds the files of the components, by
  id."
  [page files ids]
  (let [objects (:objects page)
        docs    (into []
                      (comp (map #(ctac/motion-json % objects :ids ids))
                            (filter #(or (seq (get % "layers")) (seq (get % "audio")))))
                      (code-of-boards page files ids))]
    (case (count docs)
      0 nil
      1 (first docs)
      docs)))

(defn json-text
  "The JSON `data` as text, two spaces indented."
  [data]
  (js/JSON.stringify (clj->js data) nil 2))

(defn codes-react
  "React code for motion.dev animating the layers of the boards of `codes`
  (see `ctac/motion-react`), those of `ids` only when given: a component
  by board, holding the board as the HTML of the Inspect writes it (see
  `jsx/board-jsx`), so its CSS lays it out, without the helper layers
  `guides` (see `guide-ids`); nil when nothing of them animates."
  [codes objects ids & {:keys [guides]}]
  (let [marked (marked-objects codes objects guides)]
    (ctac/motion-react codes objects
                       :ids ids
                       :rest-transform (partial rest-transform objects)
                       :wrapped? #(cgc/has-wrapper? objects %)
                       :markup (fn [code layers] (jsx/board-jsx marked code layers)))))

(defn animation-react
  "React code for motion.dev animating the shapes of `ids` of `page` (see
  `codes-react`); nil when nothing of them animates. `files` holds the
  files of the components, by id."
  [page files ids]
  (codes-react (code-of-boards page files ids) (:objects page) ids
               :guides (guide-ids page files ids)))
