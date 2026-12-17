(ns task5)

(defn lazy-parallel-filter
  "Лениво фильтрует коллекцию параллельными блоками, сохраняя исходный порядок."
  [pred coll block-size]
  (when-not (and (integer? block-size) (pos? block-size))
    (throw (ex-info "Размер блока должен быть положительным целым" {:block-size block-size})))
  (let [max-pending (max 2 (min 8 (.availableProcessors (Runtime/getRuntime))))]
    (letfn [(results [remaining pending]
              (lazy-seq
                (loop [remaining remaining
                       pending pending]
                  (let [items (when (< (count pending) max-pending)
                                (seq remaining))]
                    (if items
                      (let [block (vec (take block-size items))
                            job (future (filterv pred block))]
                        (recur (drop block-size items) (conj pending job)))
                      (when (seq pending)
                        ;; Берём результаты в порядке запуска блоков.
                        (concat @(peek pending)
                                (results remaining (pop pending)))))))))]
      (results coll clojure.lang.PersistentQueue/EMPTY))))

(defn parallel-filter
  "Полностью вычисляет результат параллельной фильтрации и возвращает вектор."
  [pred coll block-size]
  (vec (lazy-parallel-filter pred coll block-size)))

(defn- prime? [^long n]
  (cond
    (< n 2) false
    (even? n) (= n 2)
    :else (let [limit (long (Math/sqrt n))]
            (loop [divisor 3]
              (cond
                (> divisor limit) true
                (zero? (rem n divisor)) false
                :else (recur (+ divisor 2)))))))

(defn demo
  "Показывает ленивую фильтрацию бесконечной последовательности и замер трёх версий."
  []
  (println "Первые 10 чётных чисел" (vec (take 10 (lazy-parallel-filter even? (range) 8))))
  (let [data (vec (range 10000000000001 10000000001537 2))
        block-size 24
        variants [["filter" #(vec (filter prime? data))]
                  ["parallel-filter" #(parallel-filter prime? data block-size)]
                  ["lazy-parallel-filter" #(vec (lazy-parallel-filter prime? data block-size))]]]
    (doseq [[_ run] variants]
      (run))
    (let [results (mapv (fn [[label run]]
                          (println label)
                          (time (run)))
                        variants)]
      (when-not (apply = results)
        (throw (ex-info "Результаты фильтрации различаются" {})))
      (println "Найдено простых чисел" (count (first results))))))
