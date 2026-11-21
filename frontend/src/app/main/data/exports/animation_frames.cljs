;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns app.main.data.exports.animation-frames
  "The frames of an animation export as pictures of their own (see
  `app.main.data.exports.animation`, which takes them): an image
  sequence, the frames as numbered pictures in a ZIP, and a sprite sheet,
  the frames in one picture with the JSON that engines read (as
  TexturePacker writes it, with the `animations` of PixiJS) and the CSS
  that plays it on a page."
  (:require
   [app.common.math :as mth]
   [app.common.types.animation :as cta]
   [app.util.webapi :as wapi]
   [app.util.zip :as uz]
   [cuerdas.core :as str]))

(def image-mtypes
  "The media types of the pictures of an image sequence."
  {:png "image/png" :jpg "image/jpeg" :webp "image/webp"})

(def image-exts
  {:png ".png" :jpg ".jpg" :webp ".webp"})

(def ^:private image-qualities
  "How good a JPG or WebP picture is (`toBlob`'s 0 to 1) at the quality of
  the export."
  {:low 0.6 :medium 0.8 :high 0.92})

(defn frame-names
  "The names of `n` pictures after `base`, numbered from 1 with as many
  digits as `n` has, at least 4: `walk_0001.png`."
  [base n ext]
  (let [digits (max 4 (count (str n)))]
    (mapv (fn [i]
            (let [number (str (inc i))]
              (str base "_" (str/repeat "0" (- digits (count number))) number ext)))
          (range n))))

(defn frame-ms
  "How long, in ms, each frame of an export of `duration` ms at `fps`
  shows: the step between the times it takes them at (see
  `cta/frame-times`)."
  [duration fps]
  (let [times (cta/frame-times duration fps)]
    (if (> (count times) 1)
      (/ (- (peek times) (first times)) (dec (count times)))
      (/ 1000 (max 1 fps)))))

(defn image-parts
  "`[data width height]` of a frame: an `ImageData` or `{:data :width
  :height}`."
  [image]
  (if (map? image)
    [(:data image) (:width image) (:height image)]
    [(.-data image) (.-width image) (.-height image)]))

(defn frame-source
  "The frames of an export as the encoders read them, one at a time:
  `{:count :first :frame}`, `:frame` a function of the index of a frame
  that returns a promise of it (decoded, RGBA), `:first` the first one,
  which tells their size. A source may tell `:transparent?`, whether a
  pixel of a frame is not fully opaque; where it does not, an encoder
  that keeps transparency looks through the frames. `frames` is a source
  already (a map), or the frames themselves, in memory."
  [frames]
  (if (map? frames)
    frames
    (let [frames (vec frames)]
      {:count (count frames)
       :first (first frames)
       :frame #(js/Promise.resolve (nth frames %))})))

(defn map-frames
  "The source of `frames` (see `frame-source`) with `f` applied to each
  frame as it is read."
  [frames f]
  (let [{:keys [frame] :as source} (frame-source frames)]
    (-> source
        (update :first #(some-> % f))
        (assoc :frame #(.then (frame %) f)))))

(defn image-data
  "`image` (ImageData or `{:data :width :height}`, RGBA) as an
  `ImageData`, which a canvas draws; as an object of its parts where
  there is none (in tests)."
  [image]
  (if-not (map? image)
    image
    (let [[data w h] (image-parts image)
          data       (if (instance? js/Uint8ClampedArray data)
                       data
                       (js/Uint8ClampedArray. (.-buffer data) (.-byteOffset data) (.-byteLength data)))]
      (if (exists? js/ImageData)
        (js/ImageData. data w h)
        #js {:data data :width w :height h}))))

(defn- default-canvas
  [width height]
  (wapi/create-offscreen-canvas width height))

(defn- canvas-blob
  "A promise of the picture on `canvas` as `mtype` at `quality` (0 to
  1): a native one, as the export's."
  [^js canvas mtype quality]
  (-> (if (fn? (.-convertToBlob canvas))
        (.convertToBlob canvas #js {:type mtype :quality quality})
        (js/Promise. (fn [resolve _] (.toBlob canvas resolve mtype quality))))
      (.then (fn [blob]
               (if (nil? blob)
                 ;; a canvas larger than the browser draws
                 (throw (ex-info "The browser could not write the picture" {:type :picture-failed}))
                 blob)))))

(defn- blob-image-format
  "The kind of picture `blob` is: the one asked for unless the browser
  wrote another (Safari writes a PNG where it is asked for a WebP)."
  [^js blob asked]
  (or (some (fn [[format mtype]] (when (= mtype (.-type blob)) format)) image-mtypes)
      asked))

(defn throw-if-cancelled
  "Throw the cancel of an export when `cancelled?` says it is."
  [cancelled?]
  (when (and cancelled? (cancelled?))
    (throw (ex-info "cancelled" {:type :export-cancelled}))))

(defn- zip-blob
  "A promise of the ZIP (a blob) of `entries`, `[[name blob-or-text]]`:
  the pictures stored as they are, which compress no further."
  [entries]
  (let [writer (uz/writer (uz/blob-writer :mtype "application/zip"))]
    (-> (reduce (fn [p [fname content]]
                  (.then p (fn [_]
                             (uz/add writer fname content (when-not (string? content) {:level 0})))))
                (js/Promise.resolve nil)
                entries)
        (.then (fn [_] (uz/close writer))))))

(defn- zip-result
  "The result of an export (see `dea/run-export`) of the files `names` in
  a ZIP `blob` (`:folder?`): a ZIP of several boards puts them in a
  folder each, read out of it (see `dea/run-exports`)."
  [blob names]
  {:status :ok
   :blob blob
   :mtype "application/zip"
   :ext ".zip"
   :files (vec names)
   :folder? true})

(defn encode-sequence
  "A promise of the image sequence of `frames` (decoded, RGBA; JPG ones
  flattened already; see `frame-source`): each a picture of
  `image-format` (`:png` `:jpg` `:webp`) at `quality`, named after
  `base` (see `frame-names`), in a ZIP (see `zip-result`). `on-progress`
  hears each picture written; `cancelled?` stops it at the next one;
  `make-canvas` (`[width height]`) replaces the canvas it draws them on
  (in tests). Each picture goes in the ZIP as it is made and then goes:
  a long sequence holds no more of them than a short one."
  [{:keys [frames base image-format quality cancelled? on-progress yield make-canvas]}]
  (let [make-canvas (or make-canvas default-canvas)
        yield       (or yield #(js/Promise.resolve nil))
        {n :count frame :frame} (frame-source frames)
        mtype       (get image-mtypes image-format "image/png")
        quality     (get image-qualities quality 0.92)
        canvas      (atom nil)
        draw        (fn [image]
                      (let [^js data (image-data image)
                            w        (.-width data)
                            h        (.-height data)
                            ^js c    (let [^js c @canvas]
                                       (if (and (some? c) (= w (.-width c)) (= h (.-height c)))
                                         c
                                         (reset! canvas (make-canvas w h))))]
                        (.putImageData (.getContext c "2d") data 0 0)
                        (canvas-blob c mtype quality)))
        writer      (uz/writer (uz/blob-writer :mtype "application/zip"))
        ;; named once the first is written: the kind the browser wrote
        names       (atom (when (zero? n) (frame-names base n (get image-exts image-format ".png"))))]
    (-> (reduce (fn [p i]
                  (.then p (fn [_]
                             (throw-if-cancelled cancelled?)
                             (-> (frame i)
                                 (.then draw)
                                 (.then (fn [blob]
                                          (when (nil? @names)
                                            (reset! names (frame-names base n (get image-exts (blob-image-format blob image-format) ".png"))))
                                          ;; stored as it is: it compresses no further
                                          (uz/add writer (nth @names i) blob {:level 0})))
                                 (.then (fn [_]
                                          (when on-progress (on-progress (inc i) n))
                                          (yield)))))))
                (js/Promise.resolve nil)
                (range n))
        (.then (fn [_] (uz/close writer)))
        (.then #(zip-result % @names)))))

;; SPRITE SHEETS

(defn css-name
  "`name` as a CSS class and the name of its keyframes: lower case, a
  dash for what else, `sprite` before a digit."
  [name]
  (let [base (-> (str/lower (or name ""))
                 (str/replace #"[^a-z0-9_-]+" "-")
                 (str/replace #"^-+|-+$" ""))]
    (cond
      (str/empty? base)          "sprite"
      (re-find #"^[0-9]" base)   (str "sprite-" base)
      :else                      base)))

(defn- css-number
  "`n` with at most 4 decimals, none that end in 0."
  [n]
  (let [r (/ (mth/round (* n 10000)) 10000)]
    (if (== r (mth/floor r)) (str (long r)) (str r))))

(defn- css-px
  [n]
  (if (zero? n) "0" (str (css-number n) "px")))

(defn sprite-cells
  "Where the `n` frames of a sprite sheet of `columns` are: `[column row]`
  each, row by row from the top left."
  [n columns]
  (mapv (fn [i] [(mod i columns) (quot i columns)]) (range n)))

(defn sprite-json
  "The JSON of a sprite sheet (a string), as TexturePacker writes its JSON
  Hash, which Phaser and PixiJS read: the frames named after `base` (see
  `frame-names`, without an extension), each `cell-w` × `cell-h` px where
  `grid` (see `cta/sprite-grid`) puts it and shown `frame-ms`; their
  `animations` (PixiJS); in `meta`, the `image`, its size, its `scale`
  (of the board), the frame rate `fps` and whether it loops (`loop?`)."
  [{:keys [base image grid cell-w cell-h frame-ms fps scale loop? n]}]
  (let [names  (frame-names base n "")
        frames #js {}]
    (doseq [[fname [column row]] (map vector names (sprite-cells n (:columns grid)))]
      (unchecked-set frames fname
                     #js {:frame #js {:x (* column cell-w) :y (* row cell-h) :w cell-w :h cell-h}
                          :rotated false
                          :trimmed false
                          :spriteSourceSize #js {:x 0 :y 0 :w cell-w :h cell-h}
                          :sourceSize #js {:w cell-w :h cell-h}
                          :duration (mth/round frame-ms)}))
    (js/JSON.stringify
     #js {:frames frames
          :animations (doto #js {} (unchecked-set base (into-array names)))
          :meta #js {:app "Penpot"
                     :version "1.0"
                     :image image
                     :format "RGBA8888"
                     :size #js {:w (:width grid) :h (:height grid)}
                     :scale (css-number scale)
                     :frameRate fps
                     :loop (boolean loop?)}}
     nil 2)))

(defn sprite-css
  "The CSS of a sprite sheet (a string): a class after `name` (see
  `css-name`) as large as the board (the cells, `cell-w` × `cell-h` px,
  at its `scale`), the sheet `image` as its background, and keyframes
  that show each of the `n` frames in turn for `frame-ms` (`steps`), over
  and over with `loop?`, else once, resting on the last; still for who
  asks for less motion."
  [{:keys [name image grid cell-w cell-h frame-ms scale loop? n]}]
  (let [cls      (css-name name)
        w        (/ cell-w scale)
        h        (/ cell-h scale)
        total    (* n frame-ms)
        position (fn [[column row]]
                   (str (css-px (- (* column w))) " " (css-px (- (* row h)))))
        cells    (sprite-cells n (:columns grid))
        steps    (map-indexed (fn [i cell]
                                (str "  " (css-number (* 100 (/ i n))) "% { background-position: "
                                     (position cell) "; }"))
                              cells)]
    (str "/* " (str/replace (or name "Sprite") "*/" "* /") ": " n " frames, " (css-number frame-ms) " ms each, as a sprite sheet. */\n"
         "." cls " {\n"
         "  width: " (css-px w) ";\n"
         "  height: " (css-px h) ";\n"
         "  background: url(\"" image "\") 0 0 / "
         (css-px (/ (:width grid) scale)) " " (css-px (/ (:height grid) scale)) " no-repeat;\n"
         "  animation: " cls " " (css-number total) "ms steps(1, end) "
         (if loop? "infinite" "1 forwards") ";\n"
         "}\n\n"
         "@keyframes " cls " {\n"
         (str/join "\n" steps) "\n"
         "  100% { background-position: " (position (peek cells)) "; }\n"
         "}\n\n"
         "@media (prefers-reduced-motion: reduce) {\n"
         "  ." cls " { animation: none; }\n"
         "}\n")))

(defn encode-sprite
  "A promise of the sprite sheet of `frames` (decoded, RGBA, each as large
  as the board at `scale`; see `frame-source`), laid out as `layout` (see `cta/sprite-grid`):
  its PNG, JSON (see `sprite-json`) and CSS (see `sprite-css`) after
  `base`, each frame shown `frame-ms`, in a ZIP (see `zip-result`) with
  the PNG to preview (`:preview-blob`, `:preview-ext`). It throws when
  the sheet is larger than an export takes (see `cta/sprite-too-large?`).
  `on-progress` hears each frame drawn, `cancelled?` stops it at the
  next; `make-canvas` (`[width height]`) replaces the canvas it draws
  them on (in tests)."
  [{:keys [frames base name layout scale frame-ms fps loop? cancelled? on-progress yield make-canvas]}]
  (let [make-canvas (or make-canvas default-canvas)
        yield       (or yield #(js/Promise.resolve nil))
        {n :count frame :frame first-frame :first} (frame-source frames)
        [_ cell-w cell-h] (image-parts first-frame)
        grid        (cta/sprite-grid n cell-w cell-h layout)]
    (if (cta/sprite-too-large? grid)
      (js/Promise.reject
       (ex-info (str "The sprite sheet would be " (:width grid) "×" (:height grid)
                     " px, larger than " cta/max-export-size-pixels " px a side")
                {:type :sprite-too-large}))
      (let [^js canvas (make-canvas (:width grid) (:height grid))
            ctx        (.getContext canvas "2d")
            image      (str base ".png")
            sheet      {:base base :name name :image image :grid grid :cell-w cell-w :cell-h cell-h
                        :frame-ms frame-ms :fps fps :scale (or scale 1) :loop? loop? :n n}]
        (-> (reduce (fn [p [i [column row]]]
                      (-> p
                          (.then (fn [_]
                                   (throw-if-cancelled cancelled?)
                                   (frame i)))
                          (.then (fn [image]
                                   (.putImageData ctx (image-data image) (* column cell-w) (* row cell-h))
                                   (when on-progress (on-progress (inc i) n))
                                   (yield)))))
                    (js/Promise.resolve nil)
                    (map-indexed vector (sprite-cells n (:columns grid))))
            (.then (fn [_] (canvas-blob canvas "image/png" 1)))
            (.then (fn [png]
                     (let [entries [[image png]
                                    [(str base ".json") (sprite-json sheet)]
                                    [(str base ".css") (sprite-css sheet)]]]
                       (.then (zip-blob entries)
                              #(assoc (zip-result % (mapv first entries))
                                      :preview-blob png
                                      :preview-ext ".png"
                                      :sheet [(:width grid) (:height grid)]))))))))))
