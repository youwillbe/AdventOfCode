(def test-inputs (slurp "test.txt"))

(def real-input (slurp "input.txt"))

(defn parse-input [input]
  (def peg ~{:main (split "\n" :line)
             :line (group (* ':a (number :d+)))})
  (peg/match peg input))

(defn g [p d]
  (mod (+ p d) 100))

(defn solve-a [input]
  (defn f [[pos cnt] v]
    (let [next-pos (match v
                     ["L" n] (g pos (- n))
                     ["R" n] (g pos n))]
      [next-pos
       (if (= 0 next-pos) (+ 1 cnt) cnt)]))
  ((reduce f [50 0] (parse-input input)) 1))

(solve-a test-inputs)
(solve-a real-input)

(defn solve-b [input]
  (defn f [[pos cnt] v]
    (let [next-pos (match v
                     ["L" n] (g pos (- n))
                     ["R" n] (g pos n))]
      [next-pos
       (+ cnt (match v
                ["L" n] (div (+ n (mod (- 100 pos) 100)) 100)
                ["R" n] (div (+ pos n) 100)))]))
  ((reduce f [50 0] (parse-input input)) 1))

(solve-b test-inputs)
(solve-b real-input)
