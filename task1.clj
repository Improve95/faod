(ns task1 (:require [clojure.set :as set]))

(defn variable [x] [:var x])

(defn lambda [x body] [:lambda x body])

(defn app [f x] [:app f x])

(defn variable? [term] (= :var (first term)))

(defn lambda? [term] (= :lambda (first term)))

(defn app? [term] (= :app (first term)))

(defn free-vars
  "Возвращает множество символов свободных переменных терма."
  [term]
  (cond
    (variable? term) 
    #{(second term)}

    (lambda? term)
    (let [[_ parameter body] term]
      (disj (free-vars body) parameter))

    (app? term)
    (let [[_ function argument] term]
      (set/union (free-vars function) (free-vars argument)))

    :else
    (throw (ex-info "Неизвестный тип терма" {:term term}))))

(defn naive-substitute
  "Заменяет свободные вхождения x на replacement. Допускает захват переменных."
  [term x replacement]
  (cond
    (variable? term)
    (if (= (second term) x)
      replacement
      term)

    (lambda? term)
    (let [[_ parameter body] term]
      (if (= parameter x)
        term
        (lambda parameter (naive-substitute body x replacement))))

    (app? term)
    (let [[_ function argument] term]
      (app (naive-substitute function x replacement) (naive-substitute argument x replacement)))

    :else
    (throw (ex-info "Неизвестный тип терма" {:term term}))))
