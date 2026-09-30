(ns tools.parsers.cnf
  "Literal CFG → CNF, preserving language rather than original parse trees.
   Pass order: START, TERM, BIN, DEL, UNIT (art/clz#101)."
  (:require [tools.parsers.earley :as earley]
            [tools.parsers.unicode :as unicode]))

(defn- normalized-productions [spec]
  ;; Reuse the public CFG validator, without depending on its opaque result.
  (earley/compile-grammar spec)
  (vec (mapcat (fn [lhs]
                 (map (fn [rhs]
                        [lhs (vec (mapcat (fn [sym]
                                           (cond
                                             (keyword? sym) [sym]
                                             (char? sym) [(str sym)]
                                             (string? sym) (unicode/decode-scalars sym)
                                             :else (throw (ex-info "CNF conversion requires literal terminals"
                                                                  {:type :tools.parsers.cnf/invalid-grammar
                                                                   :reason :unsupported-terminal-class
                                                                   :symbol sym}))))
                                         rhs))])
                      (get (:rules spec) lhs)))
               (sort (keys (:rules spec))))))

(defn- fresh-nonterminal [state]
  (loop []
    (let [candidate (keyword (str "tools.parsers.cnf/N" (:next @state)))]
      (swap! state update :next inc)
      (if (contains? (:used @state) candidate)
        (recur)
        (do (swap! state update :used conj candidate) candidate)))))

(defn- isolate-start [start productions state]
  (if (some (fn [[_ rhs]] (some #{start} rhs)) productions)
    (let [fresh (fresh-nonterminal state)]
      [fresh (into [[fresh [start]]] productions)])
    [start productions]))

(defn- isolate-terminals [productions state]
  (let [out (mapv (fn [[lhs rhs]]
                    [lhs (if (> (count rhs) 1)
                           (mapv (fn [sym]
                                   (if (keyword? sym)
                                     sym
                                     (or (get (:terminals @state) sym)
                                         (let [nt (fresh-nonterminal state)]
                                           (swap! state assoc-in [:terminals sym] nt)
                                           (swap! state update :introduced conj [nt [sym]])
                                           nt))))
                                 rhs)
                           rhs)])
                  productions)]
    (into out (:introduced @state))))

(defn- binarize [productions state]
  (vec (mapcat (fn [[lhs rhs]]
                 ;; Index the original RHS rather than repeatedly slicing it;
                 ;; clz subvec copies. Introduced chains keep the same order.
                 (if (<= (count rhs) 2)
                   [[lhs rhs]]
                   (loop [nt lhs offset 0 out []]
                     (if (= (- (count rhs) offset) 2)
                       (conj out [nt [(nth rhs offset) (nth rhs (inc offset))]])
                       (let [next-nt (fresh-nonterminal state)]
                         (recur next-nt (inc offset)
                                (conj out [nt [(nth rhs offset) next-nt]])))))))
               productions)))

(defn- nullable-set [productions]
  (loop [nullable #{}]
    (let [next-set (reduce (fn [acc [lhs rhs]]
                             (if (every? #(contains? acc %) rhs) (conj acc lhs) acc))
                           nullable productions)]
      (if (= nullable next-set) nullable (recur next-set)))))

(defn- nullable-variants [nullable rhs]
  ;; BIN precedes DEL, so each RHS has at most two symbols: at most four
  ;; variants, even when the source grammar had a long all-nullable RHS.
  (reduce (fn [variants sym]
            (vec (mapcat (fn [v]
                           (if (contains? nullable sym)
                             [(conj v sym) v]
                             [(conj v sym)]))
                         variants)))
          [[]] rhs))

(defn- eliminate-epsilon [start productions]
  (let [nullable (nullable-set productions)]
    (vec (distinct
           (mapcat (fn [[lhs rhs]]
                     (map (fn [v] [lhs v])
                          (filter #(or (seq %) (= lhs start))
                                  (nullable-variants nullable rhs))))
                   productions)))))

(defn- unit? [rhs]
  (and (= 1 (count rhs)) (keyword? (first rhs))))

(defn- unit-closure [productions source]
  (loop [seen #{source}]
    (let [next-set (reduce (fn [acc [lhs rhs]]
                             (if (and (contains? acc lhs) (unit? rhs))
                               (conj acc (first rhs)) acc))
                           seen productions)]
      (if (= seen next-set) seen (recur next-set)))))

(defn- eliminate-units [productions nonterminals]
  (vec (distinct
         (mapcat (fn [source]
                   (let [reachable (unit-closure productions source)]
                     (keep (fn [[lhs rhs]]
                             (when (and (contains? reachable lhs) (not (unit? rhs)))
                               [source rhs]))
                           productions)))
                 (sort nonterminals)))))

(defn to-cnf
  "An Earley-style literal CFG spec → a CYK-style CNF spec. Char and string
   terminals are split into Unicode scalars. Epsilon survives exactly when
   the original start was nullable; only the isolated start has an empty rule.
   Generated nonterminals cannot collide with declared symbols. Class-terminal
   extensions are rejected: the CYK terminal alphabet is literal.

   BIN before DEL bounds nullable expansion to four variants per binary rule;
   UNIT computes finite monotone closures, including cyclic unit grammars.
   Conversion preserves recognition, not the original grammar's trees."
  [spec]
  (let [productions (normalized-productions spec)
        state (atom {:next 0 :used (set (keys (:rules spec)))
                     :terminals {} :introduced []})
        [start with-start] (isolate-start (:start spec) productions state)
        with-terminals (isolate-terminals with-start state)
        binary (binarize with-terminals state)
        no-epsilon (eliminate-epsilon start binary)
        cnf (eliminate-units no-epsilon (:used @state))]
    {:start start :rules (mapv (fn [[lhs rhs]] (into [lhs] rhs)) cnf)}))
