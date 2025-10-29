(ns research1
  (:import (java.awt.image ConvolveOp
                           Kernel
                           BufferedImage))
  (:require [scicloj.kindly.v4.kind :as kind]
            [tech.v3.libs.buffered-image :as bufimg]
            [clojure.core :as core]
            [clojure.string :as str]))

(defn transpose [m] (apply (partial mapv vector) m))

(kind/md
 "## The Plan
  1. clean the noise
     convolve with mean kernel
  2. find clusters
     Hoshen–Kopelman algorithm
  3. classify clusters
     compute similarity
     choose space invader
  ")

(def radar-ascii
  (slurp "data/radar.txt"))

(defn chars->nums [chars]
  (mapv
   #(case %
      \- 0
      \o 255
      0) chars))

(defn ascii->img [ascii]
  (let [tensor (->> ascii
                    (str/split-lines)
                    (mapv chars->nums))]
    (bufimg/tensor->image tensor
                          {:img-type :byte-gray})))

(def radar-img (ascii->img radar-ascii))

(kind/hiccup
 [:div radar-img])

(defn extend-img [^java.awt.image.BufferedImage img]
  (let [w (.getWidth img)
        h (.getHeight img)
        pixels (.getRGB img 0 0 w h nil 0 w)
        fcol-pixels (.getRGB img 0 0 1 h nil 0 1)
        lcol-pixels (.getRGB img (dec w) 0 1 h nil 0 1)
        frow-pixels (.getRGB img 0 0 w 1 nil 0 w)
        lrow-pixels (.getRGB img 0 (dec h) w 1 nil 0 w)
        ext-img (BufferedImage. (+ w 4) (+ h 4) BufferedImage/TYPE_BYTE_GRAY)]
    ;; copy whole img
    (.setRGB ext-img 2 2 w h pixels 0 w)
    ;; extend left
    (.setRGB ext-img 0 2 1 h fcol-pixels 0 1)
    (.setRGB ext-img 1 2 1 h fcol-pixels 0 1)
    ;; extend right
    (.setRGB ext-img (+ w 1) 2 1 h lcol-pixels 0 1)
    (.setRGB ext-img (+ w 2) 2 1 h lcol-pixels 0 1)
    ;; extend up 
    (.setRGB ext-img 2 0 w 1 frow-pixels 0 w)
    (.setRGB ext-img 2 1 w 1 frow-pixels 0 w)
    ;; extend down
    (.setRGB ext-img 2 (+ h 2) w 1 frow-pixels 0 w)
    (.setRGB ext-img 2 (+ h 3) w 1 lrow-pixels 0 w)
    ext-img))

(kind/hiccup
 [:div (extend-img radar-img)])

(defn trim-img [^java.awt.image.BufferedImage img]
  (let [w (- (.getWidth img) 4)
        h (- (.getHeight img) 4)]
    (.getSubimage img 2 2 w h)))

(defn mean-convolution-kernel [n]
  (Kernel. n n
           (float-array
            (take (* n n) (repeat (/ 1 (* n n)))))))

(def mean-convolv-op (ConvolveOp. (mean-convolution-kernel 3) ConvolveOp/EDGE_NO_OP nil))

(defn clean-img [^java.awt.image.BufferedImage img]
  (let [dest-img (.createCompatibleDestImage mean-convolv-op
                                             img
                                             nil)]
    (.filter mean-convolv-op img dest-img)))

(kind/hiccup
 [:div (-> radar-img
           (extend-img)
           (clean-img)
           (trim-img))])

(defn argb->r [^java.lang.Integer argb]
  (bit-and (bit-shift-right argb 16) 0xFF))

(def THRESHOLD 0.65)

(defn posterize-img [^java.awt.image.BufferedImage img threshold]
  (let [w  (.getWidth img)
        h (.getHeight img)
        posterized-img (BufferedImage. w h BufferedImage/TYPE_BYTE_GRAY)
        pixel-black (unchecked-int 0xff000000)
        pixel-white (unchecked-int 0xffffffff)]
    (doseq [x (range w)
            y (range h)]
      (let [pixel-argb (.getRGB img x y)
            pixel-float (/ (float (argb->r pixel-argb)) 255.0)
            pixel-bw (if (>= pixel-float threshold) pixel-white pixel-black)]
        (.setRGB posterized-img x y pixel-bw)))
    posterized-img))

(defn prepare-img [^java.awt.image.BufferedImage img]
  (-> img
      (extend-img)
      (clean-img)
      (trim-img)
      (posterize-img THRESHOLD)))

(kind/hiccup
 [:div (prepare-img radar-img)])

(def invader1-ascii
  (slurp "data/invader1.txt"))

(transpose (->> invader1-ascii
                (str/split-lines)
                (mapv #(mapv identity %))))

(def invader1-img (ascii->img invader1-ascii))

(def invader2-ascii
  (slurp "data/invader2.txt"))

(def invader2-img (ascii->img invader2-ascii))

(kind/hiccup
 [:div (prepare-img invader1-img)])

(kind/hiccup
 [:div (prepare-img invader2-img)])

