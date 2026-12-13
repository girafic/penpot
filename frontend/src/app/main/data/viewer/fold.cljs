;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.main.data.viewer.fold
  "The iPhone Duo of the view mode unfolding as it goes from closed to
  open, and folding back (see `app.main.data.viewer.devices`): the half
  with the cover screen turns about the hinge, as the cover of a book
  does, while the device goes from where and how large it showed to
  where and how large it shows. All of it is worked out on the open
  device as it stands, in px of its drawing (see `dvd/geometry`): closed,
  the device lies on its right half, its cover on the back of the half
  that turns."
  (:require
   [app.common.data.macros :as dm]))

(defn change
  "How the device goes from the kind `from` to the kind `to`: `:unfold`
  from the closed iPhone Duo to the open one, `:fold` back, else nil."
  [from to]
  (cond
    (and (= from :iphone-duo-closed) (= to :iphone-duo-open)) :unfold
    (and (= from :iphone-duo-open) (= to :iphone-duo-closed)) :fold))

(defn- bands
  "The parts of the band of a drawing (see `dvd/geometry`): the open Duo
  has one for each half, then the hinge."
  [geometry]
  (filterv #(= :band (:role %)) (:parts geometry)))

(defn- placement
  "How `layout` (see `dvd/layout`) places the drawing of its device as it
  stands on the stage (see `place`): its top left at `:origin`, turned
  a quarter to the left on its side, scaled by `:scale`."
  [{:keys [x y scale landscape? geometry]}]
  {:origin [x (if landscape? (+ y (* scale (:w geometry))) y)]
   :angle (if landscape? -90 0)
   :scale scale})

(defn- place
  "Where the point `[px py]` of a drawing shows on the stage by
  `placement`: turned a quarter to the left, (x, y) goes to (y, -x)."
  [{:keys [origin angle scale]} [px py]]
  (let [[ox oy] origin
        sx (* scale px)
        sy (* scale py)]
    (if (= angle -90)
      [(+ ox sy) (- oy sx)]
      [(+ ox sx) (+ oy sy)])))

(defn- middle
  [{:keys [x y w h]}]
  [(+ x (/ w 2)) (+ y (/ h 2))])

(defn plan
  "How the iPhone Duo of the layout `open` and the one of the layout
  `closed` (see `dvd/layout`) fold into each other, on the open device
  as it stands: the drawings of both (`:open`, `:closed`); the hinge, x
  of the middle of the open one; its halves (`:left`, `:right`, the
  parts of its band); the box the drawing of the closed one takes on it
  (`:cover`), its body on the right half; how thick a half is and how
  far it is looked at from (`:perspective`), px of the open one, and
  how far from its top and its bottom its side runs (`:edge-inset`,
  where the round of its corners ends); the
  middle of the right half (`:anchor`) and where it shows open and
  closed (`:at-open`, `:at-closed`, see `pose`), and the largest scale
  it shows at. Nil unless both are drawn."
  [open closed]
  (let [go           (:geometry open)
        gc           (:geometry closed)
        [left right] (bands go)
        cb           (:body gc)
        body         (:body go)]
    (when (and (some? left) (some? right) (some? cb) (some? body)
               (pos? (:w right)) (pos? (:h right)))
      (let [fx     (/ (:w cb) (:w right))
            fy     (/ (:h cb) (:h right))
            po     (placement open)
            pc     (placement closed)
            ;; the drawing of the closed one, its body on the right half
            cx     (- (:x right) (/ (:x cb) fx))
            cy     (- (:y right) (/ (:y cb) fy))]
        {:open go
         :closed gc
         :hinge (+ (:x body) (/ (:w body) 2))
         :left left
         :right right
         :cover {:x cx :y cy :w (/ (:w gc) fx) :h (/ (:h gc) fy)}
         :thickness (* 0.032 (:h body))
         ;; looked at from four times as far as it is wide: standing up, its
         ;; free end comes no larger than the device is high
         :perspective (* 4 (:w body))
         ;; its side runs between the round of its corners
         :edge-inset (let [r (:r left)] (if (vector? r) (first r) r))
         :anchor (middle right)
         :at-open {:at (place po (middle right))
                   :turn (:angle po)
                   :sx (:scale po)
                   :sy (:scale po)}
         ;; the middle of the right half is the middle of its body closed
         :at-closed {:at (place pc (middle cb))
                     :turn (:angle pc)
                     :sx (* (:scale pc) fx)
                     :sy (* (:scale pc) fy)}
         :scale (max (:scale po) (* (:scale pc) (max fx fy)))}))))

(defn ease
  "How far along a fold is at `t` of its time (0 to 1): slow to start, as
  the half is lifted, and to end, as it comes to lie."
  [t]
  (let [t (max 0 (min 1 t))]
    (if (< t 0.5)
      (* 4 t t t)
      (- 1 (/ (let [u (+ (* -2 t) 2)] (* u u u)) 2)))))

(def phases
  "How long the iPhone Duo takes in each state of a change, ms, as the
  real one does: lying closed, its cover blurring from its free end
  toward the hinge as it starts to open, or clearing once it lies shut
  (`:closed`); moving, the half with the cover turning about the hinge
  (`:moving`). Unfolding, in that order; folding, the other way."
  {:unfold {:closed 320 :moving 900}
   :fold   {:closed 240 :moving 800}})

(defn duration
  "How long the change `change` (see `change`) takes, ms."
  [change]
  (reduce + (vals (get phases change))))

(defn- smooth
  [t]
  (let [t (max 0 (min 1 t))]
    (* t t (- 3 (* 2 t)))))

(defn moment
  "The iPhone Duo `t` of the way through its change `change` (see
  `change`, `phases`), as the real one shows it: `{:p :sweep :left
  :glint}`, how far open it is (see `pose`); how far the blur has swept
  over its cover, from its free end to the hinge (0 to 1); how blurred
  the open screen on the half that turns is, of the most, sharp once it
  lies open; and how far a gleam has crossed the glass of its cover (0
  to 1), nil once it moves on. The open screen on the half that stays
  never blurs. Folding runs it the other way."
  [change t]
  (let [{:keys [closed moving]} (get phases change)
        t     (max 0 (min 1 t))
        ;; where an unfold would be: a fold runs it backward
        ms    (* (+ closed moving) (if (= change :fold) (- 1 t) t))
        p     (ease (/ (- ms closed) moving))
        gleam (+ closed (* 0.3 moving))]
    {:p p
     :sweep (smooth (/ ms closed))
     :left (smooth (* 2 (- 1 p)))
     :glint (when (< ms gleam) (/ ms gleam))}))

(defn pose
  "The device of `plan` (see `plan`) `p` of the way open, 0 closed and 1
  open: `{:angle :at :turn :sx :sy}`, the degrees the half with the
  cover has turned from lying open, and how the open device as it
  stands shows on the stage, the middle of its right half at `:at`,
  turned `:turn` degrees and scaled by `:sx` × `:sy` about it."
  [{:keys [at-open at-closed]} p]
  (let [lerp (fn [a b] (+ a (* (- b a) p)))
        [x0 y0] (:at at-closed)
        [x1 y1] (:at at-open)]
    {:angle (* 180 (- 1 p))
     :at [(lerp x0 x1) (lerp y0 y1)]
     :turn (lerp (:turn at-closed) (:turn at-open))
     :sx (lerp (:sx at-closed) (:sx at-open))
     :sy (lerp (:sy at-closed) (:sy at-open))}))

(defn pose-point
  "Where the point `[px py]` of the open device as it stands shows on the
  stage in `pose` (see `pose`) of `plan`."
  [{:keys [anchor]} {:keys [at turn sx sy]} [px py]]
  (let [[ax ay] anchor
        [x y]   at
        dx      (* sx (- px ax))
        dy      (* sy (- py ay))
        r       (/ (* turn js/Math.PI) 180)
        c       (js/Math.cos r)
        s       (js/Math.sin r)]
    [(+ x (- (* c dx) (* s dy)))
     (+ y (* s dx) (* c dy))]))

(defn pose-transform
  "The CSS transform of `pose` (see `pose`) of `plan` for the open
  device as it stands, from its top left (`transform-origin: 0 0`)."
  [{:keys [anchor]} {:keys [at turn sx sy]}]
  (let [[ax ay] anchor
        [x y]   at]
    (dm/str "translate(" x "px," y "px) rotate(" turn "deg) scale(" sx "," sy ") "
            "translate(" (- ax) "px," (- ay) "px)")))

(defn screen-matrix
  "How a picture `pw` × `ph` px of a screen as it shows on the stage is
  drawn on a canvas `tw` × `th` px of the part of the screen from `u0`
  to `u1` of its width as the device stands (a half of the open one):
  the canvas transform `[a b c d e f]` to draw it at 0 0 with. On its
  side (`landscape?`) the device stands a quarter to the right of how it
  shows, its screen so."
  [landscape? u0 u1 pw ph tw th]
  (let [du (- u1 u0)]
    (if landscape?
      (let [k (/ tw (* du ph))]
        [0 (/ th pw) (- k) 0 (* (- 1 u0) ph k) 0])
      (let [a (/ tw (* du pw))]
        [a 0 0 (/ th ph) (- (* u0 pw a)) 0]))))

(defn cover-parts
  "The parts of the drawing of the closed Duo `geometry` on the back of
  the half that turns: its body, not the half behind past the hinge nor
  the buttons, which the right half of the open one has."
  [geometry]
  (let [x (get-in geometry [:body :x])]
    (filterv #(and (not= :button (:role %)) (>= (:x %) x)) (:parts geometry))))

(defn spine-parts
  "The parts of the drawing of the closed Duo `geometry` past its hinge:
  the half behind as it shows closed."
  [geometry]
  (let [x (get-in geometry [:body :x])]
    (filterv #(and (not= :button (:role %)) (< (:x %) x)) (:parts geometry))))
