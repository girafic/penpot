;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.util.zip
  "Helpers for make zip file."
  (:require
   ["@zip.js/zip.js" :as zip]
   [app.common.exceptions :as ex]
   [app.util.array :as array]
   [promesa.core :as p]))

(defn reader
  [blob]
  (cond
    (instance? js/Blob blob)
    (let [breader (new zip/BlobReader blob)]
      (new zip/ZipReader breader))

    (instance? js/Uint8Array blob)
    (let [breader (new zip/Uint8ArrayReader blob)
          zreader (new zip/ZipReader breader #js {:useWebWorkers false})]
      zreader)

    (instance? js/ArrayBuffer blob)
    (reader (js/Uint8Array. blob))

    :else
    (ex/raise :type :assertion
              :coce :invalid-type
              :hint "invalid data received for zip/reader")))

(defn blob-writer
  [& {:keys [mtype]}]
  (new zip/BlobWriter (or mtype "application/octet-stream")))

(defn bytes-writer
  []
  (new zip/Uint8ArrayWriter))

(defn writer
  [stream-writer]
  (new zip/ZipWriter stream-writer))

(defn add
  "Add `content` (bytes, a blob or a text) to the ZIP of `writer` at
  `path`. `opts` are those of zip.js: `{:level 0}` stores it as it is,
  for what compresses no further (pictures, videos)."
  ([writer path content]
   (add writer path content nil))
  ([writer path content opts]
   (assert (instance? zip/ZipWriter writer))
   (let [opts (some-> opts clj->js)]
     (cond
       (instance? js/Uint8Array content)
       (.add writer path (new zip/Uint8ArrayReader content) opts)

       (instance? js/ArrayBuffer content)
       (.add writer path (new zip/Uint8ArrayReader
                              (new js/Uint8Array content))
             opts)

       (instance? js/Blob content)
       (.add writer path (new zip/BlobReader content) opts)

       (string? content)
       (.add writer path (new zip/TextReader content) opts)

       :else
       (ex/raise :type :assertion
                 :code :invalid-type
                 :hint "invalid data received for zip/add fn")))))

(defn stored?
  "Whether `content` (see `add`) compresses no further: a picture other
  than an SVG, a video, a sound or a ZIP, stored as it is."
  [content]
  (and (instance? js/Blob content)
       (let [mtype (.-type ^js content)]
         (and (some #(.startsWith mtype %) ["image/" "video/" "audio/" "application/zip"])
              (not= mtype "image/svg+xml")))))

(defn stored-entry?
  "Whether the ZIP `entry` (see `get-entries`) holds its file as it is,
  not compressed."
  [^js entry]
  (zero? (.-compressionMethod entry)))

(defn get-entry
  [reader path]
  (assert (instance? zip/ZipReader reader))
  (->> (.getEntries ^zip/ZipReader reader)
       (p/fmap (fn [entries]
                 (array/find #(= (.-filename ^js %) path) entries)))))

(defn get-entries
  [reader]
  (assert (instance? zip/ZipReader reader))
  (.getEntries reader))


(defn read-as-blob
  "A promise of the data of the ZIP `entry` as a blob."
  [entry]
  (when (nil? entry)
    (ex/raise :type :assertion
              :code :invalid-entry
              :hint "cannot read zip entry: entry is nil"))
  (.getData ^js entry (new zip/BlobWriter)))

(defn read-as-text
  [entry]
  (when (nil? entry)
    (ex/raise :type :assertion
              :code :invalid-entry
              :hint "cannot read zip entry: entry is nil"))
  (let [writer (new zip/TextWriter)]
    (.getData entry writer)))

(defn close
  [closeable]
  (assert (or (instance? zip/ZipReader closeable)
              (instance? zip/ZipWriter closeable)))
  (.close ^js closeable))
