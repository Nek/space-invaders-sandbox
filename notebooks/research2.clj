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
    (t/is (nil? (hamming-dist "" " "))))
  (t/testing "inputs of zero length"
    (t/is (zero? (hamming-dist "" ""))))
  (t/testing "same inputs"
    (t/is (zero? (hamming-dist "-" "-"))))
  (t/testing "different inputs"
    (t/is (= 1 (hamming-dist "o" "-"))))
  (t/testing "longer different inputs"
    (t/is (= 2 (hamming-dist "o--" "-o-")))))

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

 ;; Implement tests for submatrix function that takes 2d matrix (like [[1 2 3] [4 5 6] [7 8 9]] but values can be of any type) and returns its submatrix at x,y with w and h. It should use padded-subvec and have default parameter for out of bound cells. AI!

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

 (defn submatrix [mat {:keys [x y w h]}]
   (let [rows (padded-subvec mat y (+ y h) (vec (repeat w nil)))]
     (mapv #(padded-subvec % x (+ x w) nil) rows)))

