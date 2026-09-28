(ns tools.parsers.combinators-test
  (:require [tools.parsers.combinators :as p]
            [clojure.test :refer [deftest is testing]]))

(deftest require-smoke
  (testing "namespace loads and exposes parse-prefix"
    (is (fn? p/parse-prefix))))

(deftest primitive-successes
  (testing "char consumes exactly one requested character"
    (is (= {:ok true :value \a :pos 1}
           (p/parse-prefix (p/char \a) "abc"))))
  (testing "string consumes an exact string"
    (is (= {:ok true :value "ab" :pos 2}
           (p/parse-prefix (p/string "ab") "abc"))))
  (testing "satisfy consumes a matching character"
    (is (= {:ok true :value \7 :pos 1}
           (p/parse-prefix (p/satisfy (fn [c] (= c \7)) "digit") "7x"))))
  (testing "eof succeeds at end of input"
    (is (= {:ok true :value nil :pos 0}
           (p/parse-prefix (p/eof) ""))))
  (testing "item consumes whitespace as a character"
    (is (= {:ok true :value \space :pos 1}
           (p/parse-prefix (p/item) " x")))))

(deftest primitive-failures
  (testing "char reports expected character"
    (is (= {:ok false :pos 0 :expected ["'a'"]}
           (p/parse-prefix (p/char \a) "xbc"))))
  (testing "item reports end of input"
    (is (= {:ok false :pos 0 :expected ["any character"]}
           (p/parse-prefix (p/item) ""))))
  (testing "parse requires full input"
    (is (= {:ok false :pos 1 :expected ["end of input"]}
           (p/parse (p/char \a) "ab"))))
  (testing "parse accepts full consumption"
    (is (= {:ok true :value \a :pos 1}
           (p/parse (p/char \a) "a")))))

(deftest composition
  (testing "bind sequences parsers based on the left value"
    (let [parser (p/bind (p/char \a)
                         (fn [c] (p/string (str c "b"))))]
      (is (= {:ok true :value "ab" :pos 3}
             (p/parse parser "aab")))))
  (testing "map transforms successful values"
    (is (= {:ok true :value "x" :pos 1}
           (p/parse (p/map str (p/char \x))
                    "x"))))
  (testing "then keeps the right value and skip keeps the left value"
    (is (= {:ok true :value \b :pos 2}
           (p/parse (p/then (p/char \a) (p/char \b)) "ab")))
    (is (= {:ok true :value \a :pos 2}
           (p/parse (p/skip (p/char \a) (p/char \b)) "ab"))))
  (testing "between returns the body value"
    (is (= {:ok true :value \x :pos 3}
           (p/parse (p/between (p/char \()
                               (p/char \x)
                               (p/char \)))
                    "(x)")))))

(deftest choice-and-repetition
  (testing "choice returns first successful parser"
    (is (= {:ok true :value \b :pos 1}
           (p/parse-prefix (p/choice (p/char \a) (p/char \b)) "b"))))
  (testing "choice merges expected labels on tied failure positions"
    (is (= {:ok false :pos 0 :expected ["'a'" "'b'"]}
           (p/parse-prefix (p/choice (p/char \a) (p/char \b)) "x"))))
  (testing "choice prefers the furthest failure"
    (let [parser (p/choice (p/then (p/char \a) (p/char \b))
                           (p/char \c))]
      (is (= {:ok false :pos 1 :expected ["'b'"]}
             (p/parse-prefix parser "ax")))))
  (testing "many parses zero or more values"
    (is (= {:ok true :value [\a \a] :pos 2}
           (p/parse-prefix (p/many (p/char \a)) "aab"))))
  (testing "many1 requires one value"
    (is (= {:ok false :pos 0 :expected ["'a'"]}
           (p/parse-prefix (p/many1 (p/char \a)) "b")))))

(deftest separators-and-loop-safety
  (testing "sep-by allows zero values"
    (is (= {:ok true :value [] :pos 0}
           (p/parse-prefix (p/sep-by (p/char \a) (p/char \,)) "x"))))
  (testing "sep-by1 parses separated values"
    (is (= {:ok true :value [\a \b \c] :pos 5}
           (p/parse (p/sep-by1 (p/satisfy #{\a \b \c} "letter")
                               (p/char \,))
                    "a,b,c"))))
  (testing "optional returns nil without consuming on failure"
    (is (= {:ok true :value nil :pos 0}
           (p/parse-prefix (p/optional (p/char \a)) "b"))))
  (testing "many stops when a parser succeeds without consuming"
    (is (= {:ok true :value [] :pos 0}
           (p/parse-prefix (p/many (p/pure :x)) "abc"))))
  (testing "many1 keeps the first non-consuming success and stops"
    (is (= {:ok true :value [:x] :pos 0}
           (p/parse-prefix (p/many1 (p/pure :x)) "abc")))))


;; Positions count Unicode scalars, not bytes (clz) or UTF-16 units (JVM/bb).
;; Non-ASCII chars come from `first` of a string: clz's char-literal lexer is
;; ASCII-only.
(deftest non-ascii-input
  (let [yi (first "ї")]
    (testing "a two-byte scalar is one element"
      (is (= {:ok true :value yi :pos 1}
             (p/parse-prefix (p/char yi) "їжак"))))
    (testing "string advances by scalars"
      (is (= {:ok true :value "їж" :pos 2}
             (p/parse-prefix (p/string "їж") "їжак"))))
    (testing "parse compares the end position against the scalar count"
      (is (= {:ok true :value [yi yi] :pos 2}
             (p/parse (p/many (p/char yi)) "її"))))
    (testing "failure positions are scalar offsets"
      (is (= {:ok false :pos 2 :expected ["\"ак\""]}
             (p/parse-prefix (p/then (p/string "їж") (p/string "ак")) "їжик"))))
    (testing "an astral scalar is one element on every host"
      ;; The element's type differs by host (clz char, JVM/bb string), so
      ;; only the position is asserted.
      (let [r (p/parse (p/then (p/item) (p/char \a)) "😀a")]
        (is (:ok r))
        (is (= 2 (:pos r)))))))
