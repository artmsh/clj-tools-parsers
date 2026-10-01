(ns tools.parsers.unicode
  "Unicode scalar decoding shared by every engine in this library
   (art/clz#177).

   JVM/bb strings are UTF-16 (`seq` yields code units, astral scalars
   arrive as a surrogate pair); clz strings are UTF-8 (`seq` yields whole
   decoded codepoints). Decoding yields one-scalar strings, so nothing
   downstream touches char literals or raw string walking.")

(defn- decode-scalars-seq
  "Split `s` into a vector of one-Unicode-scalar strings. `nil` and `\"\"`
   both decode to `[]`."
  [s]
  ;; JVM/bb walk UTF-16 units and combine paired surrogates below.
  ;; Older clz builds retain this portable fallback.
  (loop [cs (seq s) acc []]
    (if (nil? cs)
      acc
      (let [c (first cs)
            cp (int c)
            more (next cs)
            ;; A high surrogate is half a scalar and pairs with the NEXT
            ;; element — but ONLY when that element is a low surrogate. That
            ;; guard is load-bearing twice: an unpaired high surrogate at the
            ;; end of the string used to run past the end
            ;; (StringIndexOutOfBoundsException — a non-ex-info failure, and
            ;; so a hole in the library's typed-error contract), and one
            ;; followed by anything else used to fold that element into a
            ;; bogus two-unit "scalar", silently losing it. Unpaired halves
            ;; decode as single elements, which is what an unpaired LOW
            ;; surrogate has always done here. clz never takes this branch:
            ;; its elements are whole decoded codepoints, so `cp` is never in
            ;; the surrogate range and lone surrogates cannot be represented.
            paired? (and (>= cp 55296) (<= cp 56319)
                         (some? more)
                         (let [next-cp (int (first more))]
                           (and (>= next-cp 56320) (<= next-cp 57343))))]
        (if paired?
          (recur (next more) (conj acc (str c (first more))))
          (recur more (conj acc (str c))))))))

(def ^:private next-codepoint (resolve 'clojure.string/next-codepoint))

(defn decode-scalars
  "Split `s` into a vector of one-Unicode-scalar strings. `nil` and empty
   strings decode to `[]`. clz uses its incremental UTF-8 cursor (art/clz#403);
   JVM/bb use the UTF-16 sequence decoder."
  [s]
  (if (and next-codepoint (some? s))
    (loop [offset 0 acc []]
      (if-let [step (next-codepoint s offset)]
        (recur (second step) (conj acc (str (first step))))
        acc))
    (decode-scalars-seq s)))

(defn one-scalar-string?
  "True when `x` is a string holding exactly one Unicode scalar."
  [x]
  (and (string? x) (= 1 (count (decode-scalars x)))))

(defn scalar->char
  "The host character for `scalar`, a one-Unicode-scalar string, or `scalar`
   itself when the host has no single character for it. clz characters are
   whole scalars, so there it is always a character; JVM/bb characters are
   UTF-16 code units, so an astral scalar (a surrogate pair) stays a string."
  [scalar]
  (if (= 1 (count scalar)) (first scalar) scalar))

(defn scalar->codepoint
  "The Unicode codepoint of `scalar`, a one-Unicode-scalar string. On JVM/bb
   an astral scalar is a surrogate pair and is combined; an unpaired
   surrogate (JVM/bb only) yields its own code unit."
  [scalar]
  (let [cp (int (first scalar))]
    (if (= 1 (count scalar))
      cp
      (+ 65536 (* 1024 (- cp 55296)) (- (int (second scalar)) 56320)))))

(defn well-formed?
  "True when string `s` round-trips through `decode-scalars`. Always true on
   JVM/bb (a string is its UTF-16 units); false on clz for malformed UTF-8
   (e.g. from `slurp`), which clz decodes to U+FFFD per maximal subpart —
   re-encoding that is not the original bytes (art/clz#427, #436)."
  [s]
  (= s (apply str (decode-scalars s))))
