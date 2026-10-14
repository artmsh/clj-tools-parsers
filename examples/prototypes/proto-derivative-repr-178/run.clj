;; Stepper driver for the clz#178 derivative-representation prototype.
;; Not a raw-keystroke TUI: true raw-terminal mode isn't something bb /
;; JVM Clojure / clz share portably (clz's tui/* builtins are clz-only,
;; not zero-dependency-portable), so — matching the precedent set by
;; clz#177's prototype/unicode-scalar-decode-177 stepper — this runs a
;; fixed sequence of hard cases and prints the full relevant state
;; (accept/reject, tree, pool-allocation stats) after each, exactly the
;; way LOGIC.md's "surface the state after every step" wants, just
;; driven by a script instead of keystrokes so it's runnable identically
;; via `clz run.clj`, `bb run.clj`, `clojure -M run.clj` with no branches.
;;
;; It is also the regression gate for clz#231: every mismatch, leaked
;; internal tree tag, or wrong tree yield throws, so the process exits
;; nonzero instead of printing a FAIL nobody reads.
;;
;; Run (from this directory — proto/derivative.clj must resolve via a
;; load path/classpath rooted here, identically in all three runtimes):
;;   clz -L . run.clj
;;   bb -cp . run.clj
;;   clojure -Scp ".:$(clojure -Spath)" -M run.clj

(require '[proto.derivative])

;; ---------------------------------------------------------------------
;; Tree assertions. Acceptance comes from `nullable?` alone and says
;; nothing about `delta`, so a broken extractor can still report the
;; right accept/reject verdict. These two checks are what actually
;; constrain the tree: no internal tag may leak, and the tree's yield
;; (its :terminal values, left to right) must reconstruct the input —
;; the check that separates "found *a* finite witness" from "found the
;; witness for THIS input".
;; ---------------------------------------------------------------------

(def ^:private known-tags
  #{:epsilon :terminal :sequence :choice :zero-or-more :nonterminal})

;; Pre-order, left-to-right, iterative (a recursive walk would be
;; depth-proportional to input length on long star chains — the very
;; hazard clz#198/#210 covered).
(defn- tree-nodes [tree]
  (loop [pending [tree] acc []]
    (if (empty? pending)
      acc
      (let [node (peek pending)
            more (pop pending)
            children (cond
                       (contains? node :child) [(:child node)]
                       (contains? node :children) (:children node)
                       :else [])
            pending' (reduce conj more (reverse children))]
        (recur pending' (conj acc node))))))

(defn- tree-yield [nodes]
  (apply str (map :value (filter (fn [n] (= :terminal (:tag n))) nodes))))

(defn- check-tree! [case-name input tree]
  (let [nodes (tree-nodes tree)]
    (doseq [node nodes]
      (when-not (contains? known-tags (:tag node))
        (throw (ex-info "tree leaked an internal tag"
                        {:case case-name :input input :tag (:tag node)}))))
    (let [y (tree-yield nodes)]
      (when-not (= y input)
        (throw (ex-info "tree yield does not reconstruct the input"
                        {:case case-name :input input :yield y}))))))

(defn- digit-grammar []
  (reduce (fn [acc d] (proto.derivative/choice acc (proto.derivative/terminal d)))
          (proto.derivative/terminal "0")
          ["1" "2" "3" "4" "5" "6" "7" "8" "9"]))

(defn- report [case-name grammar-expr inputs]
  (println "----------------------------------------------------------------")
  (println "CASE:" case-name)
  (let [compiled (proto.derivative/compile-grammar grammar-expr)]
    (println "  compiled base pool size:" (:next-id compiled))
    (doseq [[input expect] inputs]
      (let [stats (proto.derivative/parse-stats compiled input)
            tree (when (:accepted stats) (proto.derivative/parse compiled input))
            ok? (= (:accepted stats) expect)]
        (println (str "  " (if ok? "OK  " "FAIL") " input=" (pr-str input)
                       " expected=" expect
                       " accepted=" (:accepted stats)
                       " nodes-allocated=" (:nodes-allocated stats)
                       " final-pool=" (:final-pool-size stats)))
        (when tree
          (println "       tree:" (pr-str tree)))
        (when-not ok?
          (throw (ex-info "acceptance mismatch"
                          {:case case-name :input input :expected expect
                           :accepted (:accepted stats)})))
        (when tree
          (check-tree! case-name input tree))))))

;; ---------------------------------------------------------------------
;; Hard case 1 — DIRECT LEFT RECURSION: E -> E + E | digit
;; ---------------------------------------------------------------------
(let [E-body (proto.derivative/choice
              (proto.derivative/sequence-g
               (proto.derivative/reference :E)
               (proto.derivative/sequence-g (proto.derivative/terminal "+")
                                             (proto.derivative/reference :E)))
              (digit-grammar))
      E (proto.derivative/recursive :E E-body)]
  (report "left-recursive E -> E + E | digit" E
          [["1" true] ["1+2" true] ["1+2+3" true]
           ["+1" false] ["" false] ["1+" false]]))

;; ---------------------------------------------------------------------
;; Hard case 2 — RIGHT RECURSION: L -> a L | b
;; ---------------------------------------------------------------------
(let [L-body (proto.derivative/choice
              (proto.derivative/sequence-g (proto.derivative/terminal "a")
                                            (proto.derivative/reference :L))
              (proto.derivative/terminal "b"))
      L (proto.derivative/recursive :L L-body)]
  (report "right-recursive L -> a L | b" L
          [["b" true] ["ab" true] ["aaab" true]
           ["aaa" false] ["ba" false] ["" false]]))

;; ---------------------------------------------------------------------
;; Hard case 3 — MUTUAL RECURSION: EVEN -> eps | 1 ODD ; ODD -> 1 EVEN
;; (accepts strings of '1's with even length)
;; ---------------------------------------------------------------------
(let [MUTUAL (proto.derivative/recursive
              :EVEN
              (proto.derivative/choice
               (proto.derivative/epsilon)
               (proto.derivative/sequence-g
                (proto.derivative/terminal "1")
                (proto.derivative/recursive
                 :ODD
                 (proto.derivative/sequence-g (proto.derivative/terminal "1")
                                               (proto.derivative/reference :EVEN))))))]
  (report "mutual recursion EVEN/ODD — even-length runs of '1'" MUTUAL
          [["" true] ["11" true] ["1111" true]
           ["1" false] ["111" false]]))

;; ---------------------------------------------------------------------
;; Hard case 4 — AMBIGUOUS: S -> S S | a  (many splits of "aaa")
;; ---------------------------------------------------------------------
(let [AMBIG (proto.derivative/recursive
             :S
             (proto.derivative/choice
              (proto.derivative/sequence-g (proto.derivative/reference :S)
                                            (proto.derivative/reference :S))
              (proto.derivative/terminal "a")))]
  (report "ambiguous S -> S S | a" AMBIG
          [["a" true] ["aa" true] ["aaa" true] ["aaaa" true] ["" false]]))

;; ---------------------------------------------------------------------
;; Hard case 5 — DEEP MEMOIZATION / STACK STRESS: (a*) over a long run,
;; specifically probing clz's ~75-frame nested-CPS ceiling in delta's
;; tree-extraction walk over a long repetition chain.
;; ---------------------------------------------------------------------
(let [STAR (proto.derivative/zero-or-more (proto.derivative/terminal "a"))
      long-input (apply str (repeat 150 "a"))]
  (report "deep star: (a*) over 150 repetitions" STAR
          [["" true] ["aaaaa" true] [long-input true] ["aaab" false]])
  (let [compiled (proto.derivative/compile-grammar STAR)
        tree (proto.derivative/parse compiled long-input)
        n (count (:children tree))]
    (println "  150-rep tree child count:" n)
    (when-not (= n 150)
      (throw (ex-info "star chain lost repetitions" {:expected 150 :actual n})))))

;; ---------------------------------------------------------------------
;; clz#231 — nullable left recursion makes the derivative pool CYCLIC.
;; `delta` walks that graph, so without a cycle guard the minimal
;; grammar below overflows the stack on one scalar of input, on bb and
;; JVM Clojure alike (i.e. unbounded recursion, not a stack-size limit).
;; ---------------------------------------------------------------------
(let [G (proto.derivative/recursive
         :S
         (proto.derivative/choice
          (proto.derivative/epsilon)
          (proto.derivative/sequence-g
           (proto.derivative/reference :S)
           (proto.derivative/zero-or-more (proto.derivative/terminal "a")))))]
  ;; The 32-scalar input is not decoration. `derive-inner`'s nullable-
  ;; sequence rule nests one `:merge` per scalar, and `delta-result`
  ;; RECURSES on `:merge` — so extraction here is deep in input length,
  ;; unlike the star chain, which is flat by construction. A four-scalar
  ;; case cannot see that; 32 exercises a ~36-frame walk on every
  ;; runtime, including clz's ~75-frame nested-CPS ceiling (#198/#210).
  ;;
  ;; 32 is near the ceiling this prototype allows at all: the pool grows
  ;; quadratically for this grammar (~6.6n^2 nodes), so `parse`'s
  ;; pre-existing `:max-states 10000` guard rejects n>=40 — a separate,
  ;; pre-existing limitation, not something the cycle guard introduced.
  (report "#231 nullable left recursion: S -> epsilon | S a*" G
          [["" true] ["a" true] ["aaaa" true]
           [(apply str (repeat 32 "a")) true] ["b" false]]))

;; `delta` is also called MID-PARSE (from derive-inner, to build the
;; :eps-tree of a nullable left branch), so the same defect can strike
;; before any accept/reject verdict exists — on strings the grammar
;; accepts and on strings it rejects.
(let [G2 (proto.derivative/zero-or-more
          (proto.derivative/recursive
           :S
           (proto.derivative/choice
            (proto.derivative/sequence-g
             (proto.derivative/terminal "b")
             (proto.derivative/terminal "b"))
            (proto.derivative/sequence-g
             (proto.derivative/reference :S)
             (proto.derivative/zero-or-more
              (proto.derivative/choice
               (proto.derivative/sequence-g
                (proto.derivative/terminal "c")
                (proto.derivative/terminal "c"))
               (proto.derivative/terminal "b")))))))]
  (report "#231 cycle during mid-parse epsilon-tree extraction" G2
          [["bbc" false] ["bbcc" true] ["bbccc" false]]))

;; The second unguarded walk: `resolve-id` follows :alias chains, and a
;; placeholder that aliases into a cycle loops forever. Latent through
;; the public API, so assert against the private fn directly.
(let [resolve-id (ns-resolve 'proto.derivative 'resolve-id)
      caught (try
               (resolve-id {1 [:alias 2] 2 [:alias 1]} 1)
               nil
               (catch Exception e (ex-data e)))]
  (println "----------------------------------------------------------------")
  (println "CASE: #231 alias cycle is rejected, not followed forever")
  (println "  ex-data:" (pr-str caught))
  (when-not (= {:id 1 :cycle-at 1} caught)
    (throw (ex-info "alias cycle was not reported as expected"
                    {:ex-data caught}))))

(println "----------------------------------------------------------------")
(println "done.")
