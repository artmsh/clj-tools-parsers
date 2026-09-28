(ns tools.parsers.derivative-incremental
  "Incremental multi-form parsing: one self-adjusting computation holding a
   parse cell per form source, assembled into a file AST. Editing one form
   re-runs exactly one `tools.parsers.derivative/parse` plus the O(log N)
   combiner cells on its path to the root.

   An OPTIONAL companion: it is the one namespace in this library with a
   dependency, `corevector.incremental` (art/corevector-incremental). Nothing
   else requires it, so the core engines load without that library.

   Grammars are the derivative engine's canonical expressions, compiled once
   by `create`. Ported from clz's `clz.parsing.derivative-incremental`
   (art/clz#456), which drove clz's native, handle-based derivative engine;
   the portable engine's compiled grammar is plain immutable data, so there is
   no release operation."
  (:require [corevector.incremental :as inc]
            [tools.parsers.derivative :as d]))

;; Spelled out in full, never via `::` — clz's auto-resolved-keyword reader
;; does not qualify to the enclosing namespace (art/clz#201).
(def ^:private invalid-argument-type
  :tools.parsers.derivative-incremental/invalid-argument)

(defn- throw-invalid-argument [msg data]
  (throw (ex-info msg (assoc data :type invalid-argument-type))))

(defn- combine-tree
  "Fold a vector of segment-mods (each holding a vector) up a balanced binary
   tree of `into` combiner cells, returning the root mod holding the full
   concatenation in order. Depth is O(log N), so an edit re-fires O(log N)
   combiners rather than one O(N) assembler — and the combiners' nesting stays
   far below any runtime's frame ceiling."
  [seg-mods]
  (loop [level seg-mods]
    (if (= 1 (count level))
      (first level)
      (recur
        (vec (mapcat
               (fn [pair]
                 (if (= 2 (count pair))
                   (let [out (inc/mod)]
                     (inc/read (fn [av bv] (inc/write! out (into av bv)))
                               (first pair) (second pair))
                     [out])
                   pair))            ; odd tail carries up unchanged
               (partition-all 2 level)))))))

(defn- assemble!
  "Assemble all ast-mods into the file-ast vector, in order: each leaf ast is
   wrapped as a 1-element segment, then folded pairwise up the tree (see
   combine-tree)."
  [ast-mods file-ast]
  (let [seg-mods (mapv (fn [am]
                         (let [seg (inc/mod)]
                           (inc/read (fn [v] (inc/write! seg [v])) am)
                           seg))
                       ast-mods)
        root (combine-tree seg-mods)]
    (inc/read (fn [v] (inc/write! file-ast v)) root)))

(defn create
  "Compile `grammar` (a `tools.parsers.derivative` expression) once and build
   a self-adjusting graph with one source mod + parse cell per form and one
   assembler. `form-srcs`: non-empty vector of strings. A form the grammar
   rejects assembles as `nil`."
  [grammar form-srcs]
  (when-not (and (vector? form-srcs) (pos? (count form-srcs)))
    (throw-invalid-argument "form-srcs must be a non-empty vector of strings"
                            {:form-srcs form-srcs}))
  (when-not (every? string? form-srcs)
    (throw-invalid-argument "form-srcs must be a non-empty vector of strings"
                            {:form-srcs form-srcs}))
  (let [g (d/compile-grammar grammar)
        parse-count (atom 0)]
    (inc/with-incremental []
      (let [src-mods (mapv inc/mod form-srcs)
            ast-mods (mapv (fn [_] (inc/mod)) form-srcs)
            file-ast (inc/mod)]
        (dotimes [k (count form-srcs)]
          (inc/read (fn [src]
                      (swap! parse-count clojure.core/inc)
                      (inc/write! (nth ast-mods k) (d/parse g src)))
                    (nth src-mods k)))
        (assemble! ast-mods file-ast)
        {:srcs src-mods :asts ast-mods
         :file-ast file-ast :parse-count parse-count}))))

(defn current-ast [state]
  (inc/deref-mod (:file-ast state)))

(defn reparse-count
  "Number of form parses run so far, the initial ones included."
  [state]
  @(:parse-count state))

(defn edit!
  "Change form k's source and propagate. Returns the new assembled AST vector.
   Re-fires only parse-cell[k] (one parse) + the combiners above it."
  [state k new-src]
  (let [srcs (:srcs state)]
    (when-not (and (integer? k) (<= 0 k) (< k (count srcs)))
      (throw-invalid-argument (str "edit! index out of range: " k)
                              {:index k :form-count (count srcs)}))
    (when-not (string? new-src)
      (throw-invalid-argument "edit! source must be a string"
                              {:index k :source new-src}))
    (inc/change! (nth srcs k) new-src)
    (inc/propagate! (:file-ast state))
    (current-ast state)))
