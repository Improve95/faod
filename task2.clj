(ns task2)

(defn- last-char [s]
  (nth s (dec (count s)) nil))

(defn- extend-prefixes [prefixes alphabet]
  (loop [prefixes (seq prefixes)
         chars (seq alphabet)
         result []]
    (cond
      (nil? prefixes)
      result

      (nil? chars)
      (recur (next prefixes) (seq alphabet) result)

      :else
      (let [prefix (first prefixes)
            ch (first chars)]
        (recur prefixes
               (next chars)
               (if (= ch (last-char prefix))
                 result
                 (conj result (str prefix ch))))))))

(defn generate-strings
  "Возвращает строки длины n без одинаковых соседних символов."
  [chars n]
  (let [alphabet (loop [chars (seq chars) unique #{}]
                   (if chars
                     (recur (next chars) (conj unique (first chars)))
                     unique))]
    (loop [remaining n
           prefixes [""]]
      (if (or (zero? remaining) (empty? prefixes))
        prefixes
        (recur (dec remaining) (extend-prefixes prefixes alphabet))))))

(defn generate-strings-fp
  "Возвращает такие же строки с помощью функций высшего порядка."
  [chars n]
  (let [alphabet (set chars)]
    (reduce (fn [prefixes _]
              (if (empty? prefixes)
                (reduced prefixes)
                (into []
                      (mapcat (fn [prefix]
                                (let [last (last-char prefix)]
                                  (->> alphabet
                                       (remove #(= % last))
                                       (map #(str prefix %))))))
                      prefixes)))
            [""]
            (range n))))

(defn- number-token [tokens]
  (let [token (first tokens)]
    (if (number? token)
      token
      (throw (ex-info "Ожидалось число" {:token token})))))

(defn- operation-form [operator left right]
  (list (symbol "clojure.core" (name operator)) left right))

(defn- parse-product [tokens]
  (loop [form (number-token tokens)
         remaining (next tokens)]
    (let [[operator & operands] remaining]
      (if (#{'* '/} operator)
        (recur (operation-form operator form (number-token operands))
               (next operands))
        [form remaining]))))

(defn eval-expression
  "Вычисляет инфиксное выражение из чисел и операторов +, -, *, /."
  [expr]
  (let [[first-form remaining] (parse-product expr)]
    (loop [form first-form remaining remaining]
      (if (seq remaining)
        (let [[operator & operands] remaining]
          (when-not (#{'+ '-} operator)
            (throw (ex-info "Недопустимый оператор" {:operator operator})))
          (let [[right remaining] (parse-product operands)]
            (recur (operation-form operator form right) remaining)))
        (eval form)))))
