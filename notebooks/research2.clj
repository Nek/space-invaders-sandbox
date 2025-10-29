(ns research2
  (:require
   [clojure.string :as str]
   [clojure.test :as t]
   [scicloj.kindly.v4.kind :as kind]))

(defn hamming-dist [a b]
  (when (= (count a) (count b))
    (count (filter false? (map = a b)))))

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

(def invader1-ascii
  (slurp "data/invader1.txt"))

(def invader2-ascii
  (slurp "data/invader2.txt"))

(kind/hiccup
 [:div
  (str/split-lines invader1-ascii)
  [:br]
  (str/split-lines invader2-ascii)])

(defn ascii->array [s]
  (->> s
       (str/split-lines)
       (mapv #(str/split % #""))))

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

(defn get-rect [chars {:keys [x y w h]}]
  (let [rows (subvec chars y (+ y h))]
    (mapv #(subvec % x (+ x w)) rows)))

(get-rect (ascii->array "abc\ndef\nghi") {:x 0 :y 1 :w 1 :h 2})

(t/deftest test-get-rect
  (t/testing "rect of the input should produce the input"
    (t/is (let [input (ascii->array "abc\ndef\nghi")
                w (count (first input))
                h (count input)
                output (get-rect input {:x 0 :y 0 :w w :h h})]
            (= input output)))))

(test-get-rect)

(str/split "abc" #"")

(defn str->mat [s]
  (->> s
       (str/split-lines)
       (mapv #(str/split % #""))))

(str->mat "abc\ndef\nghi")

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

(defn compute-similarity [mat1 mat2]
  (when (and (= (count mat1) (count mat2))
             (every? #(= (count (first mat1)) (count %)) mat1)
             (every? #(= (count (first mat2)) (count %)) mat2)
             (= (count (first mat1)) (count (first mat2))))
    (let [total-elements (* (count mat1) (count (first mat1)))
          total-hamming (reduce + (map hamming-dist mat1 mat2))]
      (- 1.0 (/ total-hamming total-elements)))))

(t/deftest test-compute-similarity
  (t/testing "identical matrices"
    (t/is (= 1.0 (compute-similarity [[1 2 3] [4 5 6]] [[1 2 3] [4 5 6]]))))
  (t/testing "completely different matrices"
    (t/is (= 0.0 (compute-similarity [[1 2 3] [4 5 6]] [[7 8 9] [0 1 2]]))))
  (t/testing "partially similar matrices"
    (t/is (= 0.5 (compute-similarity [[1 2] [3 4]] [[1 2] [5 6]]))))
  (t/testing "single element matrices"
    (t/is (= 1.0 (compute-similarity [[1]] [[1]])))
    (t/is (= 0.0 (compute-similarity [[1]] [[2]]))))
  (t/testing "matrices with different dimensions return nil"
    (t/is (nil? (compute-similarity [[1 2]] [[1 2 3]])))
    (t/is (nil? (compute-similarity [[1 2] [3 4]] [[1 2]]))))
  (t/testing "works with string matrices"
    (t/is (= 0.75 (compute-similarity [["a" "b"] ["c" "d"]] [["a" "b"] ["c" "x"]])))))

(test-compute-similarity)

(def radar-ascii
  (slurp "data/radar.txt"))

(def radar-data (str->mat radar-ascii))

(def invader1-data (str->mat invader1-ascii))

(def invader2-data (str->mat invader2-ascii))

(defn filter-scores [scores threshold] (filter (fn [{:keys [score]}] (> score threshold)) scores))

(defn find-invader [label inv radar]
  (let [inv-w (count (first inv))
        inv-h (count inv)
        radar-w (count (first radar))
        radar-h (count radar)]
    (vec (for [y (range (- inv-h) (+ radar-h inv-h))
               x (range (- inv-w) (+ radar-w inv-w))]
           (let [r (submatrix radar-data {:x x :y y :w inv-w :h inv-h} :default "x")]
             {:x x :y y :score (compute-similarity inv r) :label label})))))

(def invaders1 (filter-scores (find-invader :inv1 invader1-data radar-data) 0.72))
invaders1

(def invaders2 (filter-scores (find-invader :inv2 invader2-data radar-data) 0.72))
invaders2