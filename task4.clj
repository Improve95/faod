(ns task4)

(defn- operand-form [token resolve-variable]
  (cond
    (number? token) token
    (symbol? token) (resolve-variable token)
    :else (throw (ex-info "Ожидалось число или имя переменной" {:token token}))))

(defn- operation-form [operator left right]
  (list (symbol "clojure.core" (name operator)) left right))

(defn- parse-product [tokens resolve-variable]
  (loop [form (operand-form (first tokens) resolve-variable)
         remaining (next tokens)]
    (let [[operator & operands] remaining]
      (if (#{'* '/} operator)
        (recur (operation-form operator form (operand-form (first operands) resolve-variable))
               (next operands))
        [form remaining]))))

(defn- infix->prefix [expr resolve-variable]
  (when-not (sequential? expr)
    (throw (ex-info "Ожидалась последовательность операндов и операторов" {:expr expr})))
  (let [[first-form remaining] (parse-product expr resolve-variable)]
    (loop [form first-form
           remaining remaining]
      (if (seq remaining)
        (let [[operator & operands] remaining]
          (when-not (#{'+ '-} operator)
            (throw (ex-info "Недопустимый оператор" {:operator operator})))
          (let [[right remaining] (parse-product operands resolve-variable)]
            (recur (operation-form operator form right) remaining)))
        form))))

(defn eval-expression
  "Вычисляет инфиксное выражение через eval, подставляя значения из bindings."
  [expr bindings]
  (letfn [(resolve-variable [variable]
            (if-let [binding (find bindings variable)]
              (let [value (val binding)]
                (when-not (number? value)
                  (throw (ex-info "Значение переменной должно быть числом"
                                  {:variable variable :value value})))
                value)
              (throw (ex-info "Для переменной не задано значение" {:variable variable}))))]
    (eval (infix->prefix expr resolve-variable))))

(defmacro infix
  "Преобразует инфиксное выражение в префиксное с сохранением имён переменных."
  [expr]
  (infix->prefix expr identity))
