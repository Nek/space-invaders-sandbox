(ns research2
  (:require
   [clojure.string :as str]
   [clojure.test :as t]))

(defn hamming-dist [a b]
  (when (= (count a) (count b))
    (count (filterv false? (map = a b)))))

(t/deftest test-hamming-dist
  (t/testing "inputs of different length"
    (t/is (nil? (hamming-dist [] [" "]))))
  (t/testing "inputs of zero length"
    (t/is (zero? (hamming-dist [] []))))
  (t/testing "same inputs"
    (t/is (zero? (hamming-dist ["-"] ["-"]))))
  (t/testing "different inputs"
    (t/is (= 1 (hamming-dist ["o"] ["-"]))))
  (t/testing "longer different inputs"
    (t/is (= 2 (hamming-dist ["o" "-" "-"] ["-" "o" "-"])))))

(test-hamming-dist)

(def invader1-raw
  (slurp "data/invader1.txt"))

(def invader2-raw
  (slurp "data/invader2.txt"))

(defn padded-subvec
  "Returns a subvector of `v` from `start` to `end`, padding with `default` if out of bounds."
  [v start end default]
  (vec (for [i (range start end)]
         (nth v i default))))

(t/deftest test-padded-subvec
  (t/testing "normal in-bounds subvec"
    (t/is (= [2 3 4] (padded-subvec [1 2 3 4 5] 1 4 :x))))
  (t/testing "start before beginning"
    (t/is (= [:x :x 1 2] (padded-subvec [1 2 3 4 5] -2 2 :x))))
  (t/testing "end after end"
    (t/is (= [4 5 :x :x] (padded-subvec [1 2 3 4 5] 3 7 :x))))
  (t/testing "both start and end out of bounds"
    (t/is (= [:x 1 2 3 4 5 :x :x] (padded-subvec [1 2 3 4 5] -1 7 :x))))
  (t/testing "completely before vector"
    (t/is (= [:x :x :x] (padded-subvec [1 2 3 4 5] -5 -2 :x))))
  (t/testing "completely after vector"
    (t/is (= [:x :x :x] (padded-subvec [1 2 3 4 5] 6 9 :x))))
  (t/testing "empty result"
    (t/is (= [] (padded-subvec [1 2 3 4 5] 2 2 :x)))))

(test-padded-subvec)

(defn str->mat [s]
  (->> s
       (str/split-lines)
       (mapv #(str/split % #""))))

(def invaders-data [{:label :inv1 :pattern (str->mat invader1-raw)}
                    {:label :inv2 :pattern (str->mat invader2-raw)}])

(defn submatrix [mat {:keys [x y w h]} & {:keys [default] :or {default nil}}]
  (let [rows (padded-subvec mat y (+ y h) (vec (repeat w default)))]
    (mapv #(padded-subvec % x (+ x w) default) rows)))

(t/deftest test-submatrix
  (t/testing "extract submatrix fully within bounds"
    (t/is (= [[5 6] [8 9]]
             (submatrix [[1 2 3] [4 5 6] [7 8 9]] {:x 1 :y 1 :w 2 :h 2}))))
  (t/testing "extract entire matrix"
    (t/is (= [[1 2 3] [4 5 6] [7 8 9]]
             (submatrix [[1 2 3] [4 5 6] [7 8 9]] {:x 0 :y 0 :w 3 :h 3}))))
  (t/testing "extract single cell"
    (t/is (= [[5]]
             (submatrix [[1 2 3] [4 5 6] [7 8 9]] {:x 1 :y 1 :w 1 :h 1}))))
  (t/testing "x extends beyond right edge"
    (t/is (= [[3 nil nil] [6 nil nil] [9 nil nil]]
             (submatrix [[1 2 3] [4 5 6] [7 8 9]] {:x 2 :y 0 :w 3 :h 3}))))
  (t/testing "y extends beyond bottom edge"
    (t/is (= [[7 8 9] [nil nil nil] [nil nil nil]]
             (submatrix [[1 2 3] [4 5 6] [7 8 9]] {:x 0 :y 2 :w 3 :h 3}))))
  (t/testing "x starts before left edge"
    (t/is (= [[nil nil 1 2] [nil nil 4 5] [nil nil 7 8]]
             (submatrix [[1 2 3] [4 5 6] [7 8 9]] {:x -2 :y 0 :w 4 :h 3}))))
  (t/testing "y starts before top edge"
    (t/is (= [[nil nil nil] [nil nil nil] [1 2 3]]
             (submatrix [[1 2 3] [4 5 6] [7 8 9]] {:x 0 :y -2 :w 3 :h 3}))))
  (t/testing "completely out of bounds to the right"
    (t/is (= [[nil nil] [nil nil] [nil nil]]
             (submatrix [[1 2 3] [4 5 6] [7 8 9]] {:x 5 :y 0 :w 2 :h 3}))))
  (t/testing "completely out of bounds below"
    (t/is (= [[nil nil nil] [nil nil nil]]
             (submatrix [[1 2 3] [4 5 6] [7 8 9]] {:x 0 :y 5 :w 3 :h 2}))))
  (t/testing "works with non-numeric values"
    (t/is (= [["b" "c"] ["e" "f"]]
             (submatrix [["a" "b" "c"] ["d" "e" "f"]] {:x 1 :y 0 :w 2 :h 2}))))
  (t/testing "empty submatrix"
    (t/is (= []
             (submatrix [[1 2 3] [4 5 6] [7 8 9]] {:x 0 :y 0 :w 0 :h 0}))))
  (t/testing "default value other than nil"
    (t/is (= [[0 0 1] [0 0 4] [0 0 7]]
             (submatrix [[1 2 3] [4 5 6] [7 8 9]] {:x -2 :y 0 :w 3 :h 3} :default 0)))))

(test-submatrix)

(def radar-ascii
  (slurp "data/radar.txt"))

(def radar-data (str->mat radar-ascii))

(defn find-all-candidates [{:keys [label pattern]} radar-data]
  (let [inv-w (count (first pattern))
        inv-h (count pattern)
        pattern-flat (vec (flatten pattern))
        inv-count (count pattern-flat)
        radar-w (count (first radar-data))
        radar-h (count radar-data)]
    (vec (for [y (range (- inv-h) (+ radar-h inv-h))
               x (range (- inv-w) (+ radar-w inv-w))
               :let [r (submatrix radar-data {:x x :y y :w inv-w :h inv-h} :default "x")
                     r-flat (vec (flatten r))
                     x-count (count (filterv #(= "x" %) r-flat))
                     credibility (/ (- inv-count x-count) inv-count)
                     distance (- (hamming-dist pattern-flat r-flat) x-count)
                     score (/ (- inv-count distance) inv-count)]
               :when (and (> credibility 0) (> score 0))]
           {:label label :x x :y y 
            :w inv-w :h inv-h
            :score score
            :credibility credibility}))))

(defn filter-good-candidates [candidates & {:keys [credibility score]
                                            :or {credibility 0.5 score 0.7}}]
  (->> candidates
       (map-indexed (fn [i {:keys [label] :as det}]
                      (assoc det :id (str (name label) i))))
       (filterv #(and (> (:credibility %) credibility)
                      (> (:score %) score)))))

(defn overlap? [a b]
  (let [{x1 :x y1 :y w1 :w h1 :h} a
        {x2 :x y2 :y w2 :w h2 :h} b]
    (not (or (<= (+ x1 w1) x2)
             (<= (+ x2 w2) x1)
             (<= (+ y1 h1) y2)
             (<= (+ y2 h2) y1)))))

(defn overlapping-invaders [detections]
  (for [a detections
        b detections
        :when (and (not (= (:id a) (:id b)))
                   (overlap? a b))]
    [a b]))

(defn choose-weak-candidate [[a b]]
  (cond
    (< (:credibility a) (:credibility b)) a
    (< (:score a) (:score b)) a
    :else b))

(defn find-invaders [invaders-data
                     radar-data
                     & {:keys [credibility score]
                        :or   {credibility 0.5
                               score       0.7}}]
  (let [all-candidates (->> invaders-data
                            (mapv
                             #(-> %
                                  (find-all-candidates radar-data)
                                  (filter-good-candidates
                                   :credibility credibility
                                   :score score)))
                            (apply concat)
                            (vec))
        weak-candidates-ids (->> all-candidates
                                 (overlapping-invaders)
                                 (mapv choose-weak-candidate)
                                 (mapv :id)
                                 set)]
    (filterv (fn [{:keys [id]}]
               (not (weak-candidates-ids id)))
             all-candidates)))

(defn blank-radar
  "Create an empty radar matrix with the same dimensions as `radar-data`."
  [radar-data]
  (let [h (count radar-data)
        w (count (first radar-data))]
    (vec (repeat h (vec (repeat w "-"))))))

(defn render-radar
  "Render all detections onto an initial radar using a custom render-fn.
   - detections: seq of detections
   - radar-data: initial 2D matrix
   - render-fn: (fn [detection radar] ...) -> updated radar"
  [detections radar-data render-fn]
  (reduce (fn [r det] (render-fn det r))
          radar-data
          detections))

(defn render-invader-info
  "Render invader pixels + overlay readable-id in the middle of visible part."
  [{:keys [x y pattern readable-id]} radar]
  (let [h-max (count radar)
        w-max (count (first radar))
        inv-h (count pattern)
        inv-w (count (first pattern))
        ;; compute visible rows
        visible-ys (filter #(<= 0 (+ y %) (dec h-max)) (range inv-h))
        center-y (if (seq visible-ys)
                   (+ y (nth visible-ys (quot (count visible-ys) 2)))
                   y)
        center-x (+ x (quot inv-w 2))
        id-str   (str " " readable-id " ")]
    (-> (reduce
         (fn [r [dy dx]]
           (let [ry (+ y dy)
                 rx (+ x dx)
                 v  (get-in pattern [dy dx])]
             (if (and (= "o" v)
                      (<= 0 ry) (< ry h-max)
                      (<= 0 rx) (< rx w-max))
               (assoc-in r [ry rx] v)
               r)))
         radar
         (for [dy (range inv-h)
               dx (range inv-w)]
           [dy dx]))
        ;; place ID centered horizontally
        (update center-y
                (fn [row]
                  (let [row (vec row)
                        start (max 0 (min (- (count row) (count id-str))
                                          (- center-x (quot (count id-str) 2))))]
                    (reduce-kv (fn [r i ch] (assoc r (+ start i) (str ch)))
                               row
                               (vec id-str))))))))

(defn print-radar
  "Render detections with readable IDs into radar, then print radar and legends."
  [radar-data detections render-fn]
  (let [blank (blank-radar radar-data)
        rendered (render-radar detections blank render-fn)]
    (doseq [row rendered]
      (println (apply str row)))
    (println "\nLegend:")
    (doseq [det detections]
      (println (:legend det)))))

(defn augment-detections
  "Take raw detections and augment them with visualization fields:
   - :pattern (so renderers can draw it)
   - :readable-id (like #1, #2… assigned left-to-right, top-to-bottom)
   - :legend (formatted string with stats)"
  [detections invaders]
  (let [sorted (sort-by (juxt :y :x) detections)]
    (map-indexed
     (fn [i det]
       (let [pattern (:pattern (first (filter #(= (:label %) (:label det)) invaders)))
             readable-id (str "#" (inc i))
             legend (format "%s / pattern: %s / score: %.2f / credibility: %.2f"
                            readable-id
                            (name (:label det))
                            (double (:score det))
                            (double (:credibility det)))]
         (assoc det
                :pattern pattern
                :readable-id readable-id
                :legend legend)))
     sorted)))

(def detections (find-invaders invaders-data radar-data))
detections
(def detections+vis (augment-detections detections invaders-data))

(print-radar radar-data detections+vis render-invader-info)