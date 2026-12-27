(ns sim.render.fonts-test
  "What is done to a font file before letters are made of it."
  (:require
   [clojure.test     :refer [deftest is testing]]
   [sim.render.fonts :as fonts])
  (:import
   (java.nio ByteBuffer)))

(defn- put! [^ByteBuffer b at s]
  (doseq [[i c] (map-indexed vector s)] (.put b (int (+ (long at) (long i))) (byte (int c)))))

(defn- file-of
  "A font file with a face for each of `faces`, lists of the names of its tables."
  [faces]
  (let [several? (< 1 (count faces))
        starts   (reductions + (if several? (+ 12 (* 4 (count faces))) 0) (map #(+ 12 (* 16 (count %))) faces))
        out      (byte-array (last starts))
        b        (ByteBuffer/wrap out)]
    (when several?
      (put! b 0 "ttcf")
      (.putInt b 8 (count faces))
      (doseq [[i at] (map-indexed vector (butlast starts))] (.putInt b (int (+ 12 (* 4 (long i)))) (int at))))
    (doseq [[at tables] (map vector starts faces)]
      (.putShort b (int (+ (long at) 4)) (short (count tables)))
      (doseq [[i t] (map-indexed vector tables)] (put! b (+ (long at) 12 (* 16 (long i))) t)))
    out))

(deftest small-letters-are-made-of-outlines
  (testing "the table of ready-made letters is gone, and nothing else"
    (is (= (seq (file-of [["----" "cmap" "glyf"]]))
           (seq (fonts/without-bitmaps (file-of [["EBLC" "cmap" "glyf"]]))))))
  (testing "in every face of a file"
    (is (= (seq (file-of [["cmap" "----"] ["glyf"] ["----" "head"]]))
           (seq (fonts/without-bitmaps (file-of [["cmap" "EBLC"] ["glyf"] ["EBLC" "head"]]))))))
  (testing "the bytes given stay as they are"
    (let [font (file-of [["EBLC"]]) before (vec font)]
      (fonts/without-bitmaps font)
      (is (= before (vec font))))))
