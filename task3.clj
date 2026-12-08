(ns task3)

(def ^:private default-step 0.01)

(defn- trapezoid [width left-value right-value]
  (* width (+ (* 0.5 left-value) (* 0.5 right-value))))

(defn- next-sample [f step index [left left-value area]]
  (let [right (* index step)
        right-value (double (f right))]
    [right right-value (+ area (trapezoid (- right left) left-value right-value))]))

(defn- memoized-grid [f step origin]
  (let [cache (atom [])]
    (fn [index]
      (locking cache
        (loop [samples @cache]
          (if-let [sample (get samples index)]
            sample
            (let [sample (if (empty? samples)
                           @origin
                           (next-sample f step (count samples) (peek samples)))
                  extended (conj samples sample)]
              (reset! cache extended)
              (recur extended))))))))

(defn- lazy-grid [f step origin]
  (letfn [(samples-from [index sample]
            (cons sample
                  (lazy-seq
                    (samples-from (inc index)
                                  (next-sample f step (inc index) sample)))))]
    (let [samples (lazy-seq (samples-from 0 @origin))]
      (fn [index] (nth samples index)))))

(defn- grid-index [distance step]
  (let [index (int (Math/floor (/ distance step)))]
    ;; Округление частного у самого узла может сдвинуть индекс на единицу.
    (cond
      (> (* index step) distance) (dec index)
      (<= (* (inc index) step) distance) (inc index)
      :else index)))

(defn- integrator [make-grid f step]
  (let [step (double step)]
    (when-not (and (Double/isFinite step) (pos? step))
      (throw (ex-info "Шаг интегрирования должен быть конечным и положительным" {:step step})))
    (let [origin (delay [0.0 (double (f 0.0)) 0.0])
          positive-grid (make-grid f step origin)
          negative-grid (make-grid f (- step) origin)]
      (fn [x]
        (let [x (double x)]
          (when-not (Double/isFinite x)
            (throw (ex-info "Верхняя граница интегрирования должна быть конечной" {:x x})))
          (if (zero? x)
            0.0
            (let [grid (if (neg? x) negative-grid positive-grid)
                  [left left-value area] (grid (grid-index (Math/abs x) step))]
              (if (== left x)
                area
                (+ area (trapezoid (- x left) left-value (double (f x))))))))))))

(defn memoized-integral
  "Возвращает функцию интеграла от 0 до x с кэшем частичных сумм на сетке."
  ([f] (memoized-integral f default-step))
  ([f step] (integrator memoized-grid f step)))

(defn lazy-integral
  "Возвращает функцию интеграла от 0 до x с ленивыми частичными суммами на сетке."
  ([f] (lazy-integral f default-step))
  ([f step] (integrator lazy-grid f step)))
