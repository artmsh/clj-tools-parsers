(ns tools.parsers.lalr
  "LR parser-table generation from a grammar map: FIRST/FOLLOW sets, LR(0)
   item sets and SLR-style action/goto tables with conflicts reported as data.

   Despite the name this is SLR(1) (LR(0) items + FOLLOW lookahead): no
   canonical LR(1) lookaheads, no LALR state merging, no parse driver.
   Pure data work; runs unmodified on JVM Clojure, Babashka and clz.
   Ported from clz's `clz.parsing.lalr` (art/clz#456).")

(def epsilon :epsilon)
(def end-marker :$end)
(def augmented-start :tools.parsers.lalr/start)

(defn contains-value? [coll x]
  (if (empty? coll)
    false
    (if (= (first coll) x)
      true
      (contains-value? (rest coll) x))))

(defn add-unique [xs x]
  (if (contains-value? xs x) xs (conj xs x)))

(defn add-all [xs more]
  (reduce add-unique xs more))

(defn symbol-key [x]
  (name x))

(defn sort-symbols [xs]
  (vec (sort-by symbol-key xs)))

(defn sort-first-values [xs]
  (let [without-epsilon (sort-symbols (remove (fn [x] (= x epsilon)) xs))]
    (if (contains-value? xs epsilon)
      (vec (cons epsilon without-epsilon))
      without-epsilon)))

(defn nonterminal-vector [productions]
  (reduce (fn [acc prod] (add-unique acc (:lhs prod))) [] productions))

(defn terminal-vector [productions nonterminals]
  (sort-symbols
    (reduce (fn [acc prod]
              (reduce (fn [inner sym]
                        (if (contains-value? nonterminals sym)
                          inner
                          (add-unique inner sym)))
                      acc
                      (:rhs prod)))
            []
            productions)))

(defn group-by-lhs [productions]
  (reduce (fn [m prod]
            (let [lhs (:lhs prod)]
              (assoc m lhs (conj (get m lhs []) prod))))
          {}
          productions))

(defn grammar [spec]
  (let [start (:start spec)
        original-productions (:productions spec)
        productions (vec (cons {:lhs augmented-start :rhs [start]}
                               original-productions))
        nonterminals (nonterminal-vector productions)
        terminals (terminal-vector productions nonterminals)]
    {:start start
     :augmented-start augmented-start
     :productions productions
     :nonterminals nonterminals
     :terminals terminals
     :by-lhs (group-by-lhs productions)}))

(defn first-rhs [firsts rhs]
  (if (empty? rhs)
    [epsilon]
    (loop [remaining rhs
           acc []]
      (if (empty? remaining)
        (sort-first-values (add-unique acc epsilon))
        (let [sym-firsts (get firsts (first remaining) [(first remaining)])
              acc2 (add-all acc (remove (fn [x] (= x epsilon)) sym-firsts))]
          (if (contains-value? sym-firsts epsilon)
            (recur (rest remaining) acc2)
            (sort-first-values acc2)))))))

(defn initial-firsts [g]
  (let [with-terminals (reduce (fn [m t] (assoc m t [t])) {} (:terminals g))]
    (reduce (fn [m nt] (assoc m nt [])) with-terminals (:nonterminals g))))

(defn first-pass [g firsts]
  (reduce (fn [acc prod]
            (let [lhs (:lhs prod)
                  rhs-first (first-rhs acc (:rhs prod))]
              (assoc acc lhs (sort-first-values (add-all (get acc lhs []) rhs-first)))))
          firsts
          (:productions g)))

(defn first-sets [g]
  (loop [firsts (initial-firsts g)]
    (let [next-firsts (first-pass g firsts)]
      (if (= next-firsts firsts)
        firsts
        (recur next-firsts)))))

(defn prod-at [g index]
  (nth (:productions g) index))

(defn item-key [item]
  (+ (* (:prod item) 100000) (:dot item)))

(defn sort-items [items]
  (vec (sort-by item-key items)))

(defn item-symbol [g item]
  (let [prod (prod-at g (:prod item))
        rhs (:rhs prod)
        dot (:dot item)]
    (if (< dot (count rhs))
      (nth rhs dot)
      nil)))

(defn complete? [g item]
  (nil? (item-symbol g item)))

(defn nonterminal? [g sym]
  (contains-value? (:nonterminals g) sym))

(defn terminal? [g sym]
  (contains-value? (:terminals g) sym))

(defn production-indexes-for [g lhs]
  (reduce (fn [acc pair]
            (let [index (first pair)
                  prod (second pair)]
              (if (= (:lhs prod) lhs) (conj acc index) acc)))
          []
          (map-indexed vector (:productions g))))

(defn closure-pass [g items]
  (reduce (fn [acc item]
            (let [sym (item-symbol g item)]
              (if (nonterminal? g sym)
                (reduce (fn [inner prod-index]
                          (add-unique inner {:prod prod-index :dot 0}))
                        acc
                        (production-indexes-for g sym))
                acc)))
          items
          items))

(defn closure [g items]
  (loop [cur (sort-items items)]
    (let [next-items (sort-items (closure-pass g cur))]
      (if (= next-items cur)
        cur
        (recur next-items)))))

(defn goto-items [g items sym]
  (closure g
           (reduce (fn [acc item]
                     (if (= (item-symbol g item) sym)
                       (conj acc {:prod (:prod item) :dot (inc (:dot item))})
                       acc))
                   []
                   items)))

(defn state-index [states items]
  (loop [remaining states
         index 0]
    (if (empty? remaining)
      nil
      (if (= (first remaining) items)
        index
        (recur (rest remaining) (inc index))))))

(defn symbols-after-dot [g items]
  (sort-symbols
    (reduce (fn [acc item]
              (let [sym (item-symbol g item)]
                (if (nil? sym) acc (add-unique acc sym))))
            []
            items)))

(defn lr0-automaton [g]
  (loop [states [(closure g [{:prod 0 :dot 0}])]
         queue [0]
         transitions {}
         edges []]
    (if (empty? queue)
      {:states states :transitions transitions :edges edges}
      (let [state-id (first queue)
            state (nth states state-id)
            symbols (symbols-after-dot g state)
            step (reduce (fn [acc sym]
                           (let [target (goto-items g state sym)
                                 existing (state-index (:states acc) target)]
                             (if (nil? existing)
                               (let [new-id (count (:states acc))]
                                 {:states (conj (:states acc) target)
                                  :queue (conj (:queue acc) new-id)
                                  :transitions (assoc (:transitions acc) [state-id sym] new-id)
                                  :edges (conj (:edges acc) {:from state-id :symbol sym :to new-id})})
                               {:states (:states acc)
                                :queue (:queue acc)
                                :transitions (assoc (:transitions acc) [state-id sym] existing)
                                :edges (conj (:edges acc) {:from state-id :symbol sym :to existing})})))
                         {:states states
                          :queue (vec (rest queue))
                          :transitions transitions
                          :edges edges}
                         symbols)]
        (recur (:states step) (:queue step) (:transitions step) (:edges step))))))

(defn lr0-states [g]
  (:states (lr0-automaton g)))

(defn initial-follow [g]
  (assoc (reduce (fn [m nt] (assoc m nt [])) {} (:nonterminals g))
         augmented-start
         [end-marker]))

(defn follow-prod-pass [g firsts follow prod]
  (loop [remaining (:rhs prod)
         acc follow]
    (if (empty? remaining)
      acc
      (let [sym (first remaining)
            beta (rest remaining)]
        (if (nonterminal? g sym)
          (let [beta-first (first-rhs firsts beta)
                direct (remove (fn [x] (= x epsilon)) beta-first)
                acc2 (assoc acc sym (sort-first-values (add-all (get acc sym []) direct)))
                acc3 (if (contains-value? beta-first epsilon)
                       (assoc acc2 sym (sort-first-values (add-all (get acc2 sym []) (get acc2 (:lhs prod) []))))
                       acc2)]
            (recur beta acc3))
          (recur beta acc))))))

(defn follow-pass [g firsts follow]
  (reduce (fn [acc prod] (follow-prod-pass g firsts acc prod))
          follow
          (:productions g)))

(defn follow-sets [g firsts]
  (loop [follow (initial-follow g)]
    (let [next-follow (follow-pass g firsts follow)]
      (if (= next-follow follow)
        follow
        (recur next-follow)))))

(defn put-action [table state sym action]
  (let [k [state sym]
        existing (get (:action table) k)]
    (if (nil? existing)
      (assoc table :action (assoc (:action table) k action))
      (if (= existing action)
        table
        (assoc table :conflicts
               (conj (:conflicts table)
                     {:state state
                      :symbol sym
                      :existing existing
                      :incoming action}))))))

(defn add-shift-and-goto [g table edge]
  (let [from (:from edge)
        sym (:symbol edge)
        to (:to edge)]
    (if (terminal? g sym)
      (put-action table from sym {:op :shift :state to})
      (if (nonterminal? g sym)
        (assoc table :goto (assoc (:goto table) [from sym] to))
        table))))

(defn add-reduce-actions [g follow table state-id item]
  (if (complete? g item)
    (let [prod (prod-at g (:prod item))
          lhs (:lhs prod)]
      (if (= lhs augmented-start)
        (put-action table state-id end-marker {:op :accept})
        (reduce (fn [acc lookahead]
                  (put-action acc state-id lookahead {:op :reduce :prod (:prod item)}))
                table
                (get follow lhs []))))
    table))

(defn add-state-reductions [g follow table pair]
  (let [state-id (first pair)
        state (second pair)]
    (reduce (fn [acc item] (add-reduce-actions g follow acc state-id item))
            table
            state)))

(defn build-table [spec]
  (let [g (grammar spec)
        firsts (first-sets g)
        follow (follow-sets g firsts)
        automaton (lr0-automaton g)
        shifted (reduce (fn [acc edge] (add-shift-and-goto g acc edge))
                        {:action {} :goto {} :conflicts []}
                        (:edges automaton))
        with-reduces (reduce (fn [acc pair] (add-state-reductions g follow acc pair))
                             shifted
                             (map-indexed vector (:states automaton)))]
    {:grammar g
     :first firsts
     :follow follow
     :states (:states automaton)
     :transitions (:transitions automaton)
     :action (:action with-reduces)
     :goto (:goto with-reduces)
     :conflicts (:conflicts with-reduces)}))
