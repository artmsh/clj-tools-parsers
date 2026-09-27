(ns tools.parsers.combinators
  "Parsec-style parser combinators over a decoded input.

   A parser is a function from state `{:input elements :pos i}` to a result:
   `{:ok true :value v :pos i}` or `{:ok false :pos i :expected [label ...]}`.
   `parse-prefix`/`parse` decode the input string once into a vector of
   Unicode-scalar elements, so `:pos` counts scalars on every runtime.

   An element is a character when the scalar fits in one host char — always
   on clz, every BMP scalar on JVM/bb — and a one-scalar string for an astral
   scalar on JVM/bb, whose chars are UTF-16 code units.

   Runs unmodified on JVM Clojure, Babashka and clz. Ported from clz's
   `clz.parsing.combinators` (art/clz#456)."
  (:refer-clojure :exclude [char map])
  (:require [tools.parsers.unicode :refer [decode-scalars]]))

(defn- ok [value pos]
  {:ok true :value value :pos pos})

(defn- err [pos expected]
  {:ok false :pos pos :expected expected})

(defn- element [scalar]
  (if (= 1 (count scalar)) (first scalar) scalar))

(defn- decode-input [s]
  (mapv element (decode-scalars s)))

(defn- char-label [c]
  (str "'" c "'"))

(defn- add-expected [expected label]
  (if (some (fn [x] (= x label)) expected)
    expected
    (conj expected label)))

(defn- merge-expected [left right]
  (reduce add-expected left right))

(defn- better-failure [left right]
  (cond
    (> (:pos left) (:pos right)) left
    (< (:pos left) (:pos right)) right
    :else (err (:pos left) (merge-expected (:expected left) (:expected right)))))

(defn parse-prefix [parser input]
  (parser {:input (decode-input input) :pos 0}))

(defn parse [parser input]
  (let [elements (decode-input input)
        result (parser {:input elements :pos 0})]
    (if (:ok result)
      (if (= (:pos result) (count elements))
        result
        (err (:pos result) ["end of input"]))
      result)))

(defn pure [value]
  (fn [state] (ok value (:pos state))))

(defn fail [expected]
  (fn [state] (err (:pos state) [expected])))

(defn item []
  (fn [state]
    (let [input (:input state)
          pos (:pos state)]
      (if (< pos (count input))
        (ok (nth input pos) (inc pos))
        (err pos ["any character"])))))

(defn satisfy
  ([pred] (satisfy pred "matching character"))
  ([pred expected]
   (fn [state]
     (let [input (:input state)
           pos (:pos state)]
       (if (< pos (count input))
         (let [c (nth input pos)]
           (if (pred c)
             (ok c (inc pos))
             (err pos [expected])))
         (err pos [expected]))))))

(defn char [c]
  (satisfy (fn [x] (= x c)) (char-label c)))

(defn string [s]
  (let [expected (decode-input s)
        n (count expected)]
    (fn [state]
      (let [input (:input state)
            pos (:pos state)
            end (+ pos n)]
        (if (and (<= end (count input)) (= (subvec input pos end) expected))
          (ok s end)
          (err pos [(str "\"" s "\"")]))))))

(defn eof []
  (fn [state]
    (let [pos (:pos state)]
      (if (= pos (count (:input state)))
        (ok nil pos)
        (err pos ["end of input"])))))

(defn bind [parser f]
  (fn [state]
    (let [left (parser state)]
      (if (:ok left)
        ((f (:value left)) {:input (:input state) :pos (:pos left)})
        left))))

(defn map [f parser]
  (bind parser (fn [value] (pure (f value)))))

(defn then [left right]
  (bind left (fn [_] right)))

(defn skip [left right]
  (bind left (fn [value] (map (fn [_] value) right))))

(defn choice
  [& parsers]
  (fn [state]
    (loop [remaining parsers
           best nil]
      (if (empty? remaining)
        (or best (err (:pos state) []))
        (let [result ((first remaining) state)]
          (if (:ok result)
            result
            (recur (rest remaining)
                   (if (nil? best) result (better-failure best result)))))))))

(defn many [parser]
  (fn [state]
    (loop [current state
           values []]
      (let [result (parser current)]
        (if (:ok result)
          (if (= (:pos result) (:pos current))
            (ok values (:pos current))
            (recur {:input (:input current) :pos (:pos result)}
                   (conj values (:value result))))
          (ok values (:pos current)))))))

(defn many1 [parser]
  (bind parser
        (fn [first-value]
          (map (fn [more] (vec (cons first-value more)))
               (many parser)))))

(defn optional [parser]
  (fn [state]
    (let [result (parser state)]
      (if (:ok result)
        result
        (ok nil (:pos state))))))

(defn between [open parser close]
  (then open (skip parser close)))

(defn sep-by1 [parser sep]
  (bind parser
        (fn [first-value]
          (map (fn [more] (vec (cons first-value more)))
               (many (then sep parser))))))

(defn sep-by [parser sep]
  (choice (sep-by1 parser sep) (pure [])))
