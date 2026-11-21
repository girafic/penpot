;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS INC

(ns frontend-tests.data.exports-animation-frames-test
  "The frames of an animation export as pictures of their own: an image
  sequence, numbered pictures in a ZIP, and a sprite sheet with its JSON
  and CSS, drawn on a stand-in canvas."
  (:require
   [app.common.types.animation :as cta]
   [app.main.data.exports.animation-frames :as exf]
   [app.util.zip :as uz]
   [cljs.test :as t :include-macros true]
   [cuerdas.core :as str]
   [frontend-tests.helpers.mock :as mock]))

(defn- frame
  [w h]
  {:data (js/Uint8ClampedArray. (* 4 w h)) :width w :height h})

(defn- fake-canvas
  "A canvas that notes in `log` the canvases made and what is drawn on
  them, and writes a picture of `mtype` (the one asked for unless given)."
  [log & {:keys [mtype]}]
  (fn [w h]
    (swap! log conj [:canvas w h])
    #js {:width w
         :height h
         :getContext (fn [_]
                       #js {:putImageData (fn [^js data x y]
                                            (swap! log conj [:put (.-width data) (.-height data) x y]))})
         :convertToBlob (fn [^js opts]
                          (swap! log conj [:write (.-type opts) (.-quality opts)])
                          (js/Promise.resolve (js/Blob. #js ["x"] #js {:type (or mtype (.-type opts))})))}))

(defn- last-write
  [log]
  (last (filter #(= :write (first %)) log)))

(defn- fail!
  [cause]
  (t/is false (str "unexpected: " (ex-message cause))))

(t/deftest a-sprite-sheet-is-as-square-as-it-gets
  (t/is (= {:columns 8 :rows 8 :width 800 :height 800} (cta/sprite-grid 60 100 100 :grid)))
  (t/is (= {:columns 11 :rows 6 :width 4422 :height 5244} (cta/sprite-grid 61 402 874 :grid))
        "tall frames: more columns than rows, the sheet near a square")
  (t/is (= {:columns 3 :rows 3 :width 300 :height 300} (cta/sprite-grid 7 100 100 :grid))
        "the last row not full")
  (t/is (= {:columns 2 :rows 2 :width 200 :height 200} (cta/sprite-grid 3 100 100 :grid))
        "no column left empty")
  (t/is (= {:columns 1 :rows 1 :width 50 :height 20} (cta/sprite-grid 1 50 20 :grid)))
  (t/testing "a row and a column"
    (t/is (= {:columns 10 :rows 1 :width 500 :height 20} (cta/sprite-grid 10 50 20 :row)))
    (t/is (= {:columns 1 :rows 10 :width 50 :height 200} (cta/sprite-grid 10 50 20 :column))))
  (t/testing "larger than an export takes"
    (t/is (false? (cta/sprite-too-large? {:width 8192 :height 8192})))
    (t/is (true? (cta/sprite-too-large? (cta/sprite-grid 30 402 874 :row))))))

(t/deftest the-pictures-of-a-sequence-are-numbered
  (t/is (= ["Walk_0001.png" "Walk_0002.png" "Walk_0003.png"] (exf/frame-names "Walk" 3 ".png")))
  (let [names (exf/frame-names "a" 12345 ".jpg")]
    (t/is (= ["a_00001.jpg" "a_12345.jpg"] [(first names) (peek names)])
          "as many digits as the last needs")))

(t/deftest each-frame-shows-the-step-between-them
  (t/is (< 33.33 (exf/frame-ms 1000 30) 33.34))
  (t/is (= 40 (exf/frame-ms 0 25)) "one frame: a frame at the frame rate"))

(t/deftest the-css-class-of-a-sprite
  (t/is (= "my-walk" (exf/css-name "My Walk!")))
  (t/is (= "sprite-3d-spin" (exf/css-name "3D spin")) "no class starts with a digit")
  (t/is (= "sprite" (exf/css-name "!!"))))

(def ^:private sheet
  {:base "Walk" :name "Walk" :image "Walk.png" :grid {:columns 2 :rows 2 :width 400 :height 200}
   :cell-w 200 :cell-h 100 :frame-ms 50 :fps 20 :scale 2 :loop? true :n 3})

(t/deftest the-json-of-a-sprite-sheet-is-texturepackers
  (let [json (js->clj (js/JSON.parse (exf/sprite-json sheet)) :keywordize-keys false)]
    (t/is (= ["Walk_0001" "Walk_0002" "Walk_0003"] (keys (get json "frames"))) "in order")
    (t/is (= {"x" 0 "y" 100 "w" 200 "h" 100} (get-in json ["frames" "Walk_0003" "frame"]))
          "the third under the first, two columns")
    (t/is (= 50 (get-in json ["frames" "Walk_0002" "duration"])))
    (t/is (= {"Walk" ["Walk_0001" "Walk_0002" "Walk_0003"]} (get json "animations")) "for PixiJS")
    (t/is (= {"w" 400 "h" 200} (get-in json ["meta" "size"])))
    (t/is (= ["Walk.png" "2" 20 true]
             (map #(get-in json ["meta" %]) ["image" "scale" "frameRate" "loop"])))))

(t/deftest the-css-of-a-sprite-sheet-plays-it
  (let [css (exf/sprite-css sheet)]
    (t/is (str/includes? css ".walk {"))
    (t/is (str/includes? css "width: 100px;") "the board at its size: cells at scale 2")
    (t/is (str/includes? css "height: 50px;"))
    (t/is (str/includes? css "url(\"Walk.png\") 0 0 / 200px 100px no-repeat"))
    (t/is (str/includes? css "animation: walk 150ms steps(1, end) infinite;"))
    (t/is (str/includes? css "33.3333% { background-position: -100px 0; }") "the second frame")
    (t/is (str/includes? css "66.6667% { background-position: 0 -50px; }") "the third, a row down")
    (t/is (str/includes? css "100% { background-position: 0 -50px; }") "the last holds")
    (t/is (str/includes? css "prefers-reduced-motion"))
    (t/is (str/includes? (exf/sprite-css (assoc sheet :loop? false)) "steps(1, end) 1 forwards;")
          "once, resting on the last")))

(t/deftest an-image-sequence-is-a-zip-of-pictures
  (t/async
    done
    (let [log      (atom [])
          progress (atom [])]
      (-> (exf/encode-sequence {:frames [(frame 4 2) (frame 4 2) (frame 4 2)]
                                :base "Hero"
                                :image-format :jpg
                                :quality :medium
                                :on-progress #(swap! progress conj [%1 %2])
                                :make-canvas (fake-canvas log)})
          (.then (fn [result]
                   (t/is (= [".zip" "application/zip"] ((juxt :ext :mtype) result)))
                   (t/is (= ["Hero_0001.jpg" "Hero_0002.jpg" "Hero_0003.jpg"] (:files result)))
                   (t/is (= 1 (count (filter #(= :canvas (first %)) @log))) "one canvas for all")
                   (t/is (= [:write "image/jpeg" 0.8] (last-write @log)))
                   (t/is (= [[1 3] [2 3] [3 3]] @progress))
                   (uz/get-entries (uz/reader (:blob result)))))
          (.then (fn [entries]
                   (t/is (= ["Hero_0001.jpg" "Hero_0002.jpg" "Hero_0003.jpg"]
                            (mapv #(.-filename ^js %) entries)))))
          (.catch fail!)
          (.finally (fn [] (done) nil))))))

(t/deftest each-picture-of-a-sequence-goes-in-the-zip-as-it-is-made
  ;; and then goes: a long sequence holds no more pictures than a short one
  (t/async
    done
    (let [log (atom [])
          add uz/add]
      (mock/with-mocks
        {uz/add (mock/stub (fn [writer path content opts]
                             (swap! log conj [:add path (:level opts)])
                             (add writer path content opts)))}
        (fn [done']
          (-> (exf/encode-sequence {:frames [(frame 2 2) (frame 2 2) (frame 2 2)]
                                    :base "Hero"
                                    :make-canvas (fake-canvas log)})
              (.then (fn [result]
                       (t/is (= [:write [:add "Hero_0001.png" 0]
                                 :write [:add "Hero_0002.png" 0]
                                 :write [:add "Hero_0003.png" 0]]
                                (keep (fn [[kind :as e]] (case kind :write :write :add e nil)) @log))
                             "each one written and stored, as it is, before the next is drawn")
                       (t/is (true? (:folder? result)))
                       (t/is (nil? (:entries result)) "no pictures kept beside the ZIP")))
              (.catch fail!)
              (.finally (fn [] (done') nil))))
        done))))

(t/deftest a-webp-the-browser-does-not-write-is-named-as-what-it-wrote
  (t/async
    done
    (-> (exf/encode-sequence {:frames [(frame 2 2) (frame 2 2)]
                              :base "Hero"
                              :image-format :webp
                              :make-canvas (fake-canvas (atom []) :mtype "image/png")})
        (.then (fn [result]
                 (t/is (= ["Hero_0001.png" "Hero_0002.png"] (:files result))
                       "Safari writes a PNG where it is asked for a WebP")))
        (.catch fail!)
        (.finally (fn [] (done) nil)))))

(t/deftest a-cancelled-sequence-stops
  (t/async
    done
    (-> (exf/encode-sequence {:frames [(frame 2 2) (frame 2 2)]
                              :base "Hero"
                              :image-format :png
                              :cancelled? (constantly true)
                              :make-canvas (fake-canvas (atom []))})
        (.then (fn [_] (t/is false "it went on")))
        (.catch (fn [cause] (t/is (= :export-cancelled (:type (ex-data cause))))))
        (.finally (fn [] (done) nil)))))

(t/deftest a-sprite-sheet-puts-the-frames-in-one-picture
  (t/async
    done
    (let [log (atom [])]
      (-> (exf/encode-sprite {:frames [(frame 10 20) (frame 10 20) (frame 10 20)]
                              :base "Hero"
                              :name "Hero"
                              :layout :row
                              :scale 1
                              :frame-ms 40
                              :fps 25
                              :loop? true
                              :make-canvas (fake-canvas log)})
          (.then (fn [result]
                   (t/is (= [[:canvas 30 20] [:put 10 20 0 0] [:put 10 20 10 0] [:put 10 20 20 0]
                             [:write "image/png" 1]]
                            @log)
                         "a row: each frame right of the one before")
                   (t/is (= ["Hero.png" "Hero.json" "Hero.css"] (:files result)))
                   (t/is (= [".png" [30 20]] ((juxt :preview-ext :sheet) result)) "the sheet to preview")
                   (t/is (= "image/png" (.-type ^js (:preview-blob result))))
                   (uz/get-entries (uz/reader (:blob result)))))
          (.then (fn [entries]
                   (t/is (= ["Hero.png" "Hero.json" "Hero.css"] (mapv #(.-filename ^js %) entries)))))
          (.catch fail!)
          (.finally (fn [] (done) nil))))))

(t/deftest a-sprite-sheet-larger-than-an-export-takes-is-refused
  (t/async
    done
    (-> (exf/encode-sprite {:frames (repeat 3 (frame 4000 10))
                            :base "Hero"
                            :layout :row
                            :frame-ms 40
                            :fps 25
                            :make-canvas (fake-canvas (atom []))})
        (.then (fn [_] (t/is false "it drew it")))
        (.catch (fn [cause]
                  (t/is (= :sprite-too-large (:type (ex-data cause))))
                  (t/is (str/includes? (ex-message cause) "12000×10"))))
        (.finally (fn [] (done) nil)))))
