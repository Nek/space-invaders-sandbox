(ns research2
  (:require
   [clojure.string :as str]
   [clojure.test :as t]
   [scicloj.kindly.v4.kind :as kind]))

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

(kind/hiccup
 [:div
  (str/split-lines invader1-raw)
  [:br]
  (str/split-lines invader2-raw)])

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

(def invaders [{:label :inv1 :pattern (str->mat invader1-raw)}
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

(defn find-all-candidates [{:keys [label pattern]} radar]
  (let [inv-w (count (first pattern))
        inv-h (count pattern)
        inv-flat (vec (flatten pattern))
        inv-count (count inv-flat)
        radar-w (count (first radar))
        radar-h (count radar)]
    (vec (for [y (range (- inv-h) (+ radar-h inv-h))
               x (range (- inv-w) (+ radar-w inv-w))
               :let [r (submatrix radar-data {:x x :y y :w inv-w :h inv-h} :default "x")
                     r-flat (vec (flatten r))
                     x-count (count (filterv #(= "x" %) r-flat))
                     credibility (/ (- inv-count x-count) inv-count)
                     distance (- (hamming-dist inv-flat r-flat) x-count)
                     score (/ (- inv-count distance) inv-count)]
               :when (and (> credibility 0) (> score 0))]
           {:label label :x x :y y :w inv-w :h inv-h :score score :credibility credibility}))))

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

(defn weak-candidate? [a b]
  (if (< (:credibility a) (:credibility b))
    true
    (< (:score a) (:score b))))

(defn find-weak-candidates [overlap-pairs]
  (map (fn [[a b]]
         (if (weak-candidate? a b) a b))
       overlap-pairs))

(defn find-invaders [invaders radar & {:keys [credibility score]
                                       :or {credibility 0.5 score 0.7}}]
  (let [all-candidates (vec (apply concat (mapv
                                     #(-> %
                                          (find-all-candidates radar)
                                          (filter-good-candidates :credibility credibility
                                                                  :score score))
                                     invaders)))
        weak-candidates-ids (->> all-candidates
                                 (overlapping-invaders)
                                 (find-weak-candidates)
                                 (mapv :id))]
    (filterv (fn [{:keys [id]}] (nil? (some #{id} weak-candidates-ids))) all-candidates)))

;; (find-invaders invaders radar-data)

(find-invaders invaders radar-data :credibility 0.5 :score 0.5)

(find-invaders invaders radar-data)