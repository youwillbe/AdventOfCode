(def test-inputs (slurp "test.txt"))

(def real-input (slurp "input.txt"))

(defn parse-input [input]
  (def peg ~{:main (split "," :fragment)
             :fragment (group (* (number :w+) "-" (number :w+)))})
  (peg/match peg input))

(defn convert-date [input]
  (flatten (map (fn [[start end]] (range start (+ 1 end))) input)))

(defn solve-a [xs]
  (defn is-invalid [x]
    (let [x-str (string x) len (length x-str)]
      (if (even? len)
        (= ;(partition (/ len 2) x-str))
        false)))
  (sum (filter is-invalid xs)))

(-> test-inputs
    parse-input
    convert-date
    solve-a)

(-> real-input
    parse-input
    convert-date
    solve-a)

(defn solve-b [xs]
  (defn is-invalid [x]
    (let [x-str (string x) len (length x-str) rng (range 1 (+ 1 (div len 2)))]
      (some (fn [y] (= ;(partition y x-str))) rng)))
  (sum (filter is-invalid xs)))

(-> test-inputs
    parse-input
    convert-date
    solve-b)

(-> real-input
    parse-input
    convert-date
    solve-b)
