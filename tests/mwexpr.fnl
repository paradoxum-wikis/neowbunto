;; {{#expr:}} for the mock frame
;; follows ExprParser.php of mediawiki-extensions-ParserFunctions
;; so ^ is left assoc and round binds looser than + and -

(fn trunc [x]
  (if (< x 0) (math.ceil x) (math.floor x)))

(fn round [x digits]
  ;; half away from zero
  ;; %.15g as 1.005 * 100 is 100.49999999999999
  (let [m (^ 10 (trunc digits))
        scaled (tonumber (: "%.15g" :format (* x m)))]
    (/ (trunc (+ scaled (if (< x 0) -0.5 0.5))) m)))

(fn nonzero [x]
  (if (= x 0) (error "Division by zero." 0) x))

(fn bool [b]
  (if b 1 0))

(local unary {:neg #(- $1)
              :pos #$1
              :not #(bool (= $1 0))
              :sin math.sin
              :cos math.cos
              :tan math.tan
              :asin math.asin
              :acos math.acos
              :atan math.atan
              :exp math.exp
              :ln math.log
              :abs math.abs
              :floor math.floor
              :ceil math.ceil
              :trunc trunc
              :sqrt math.sqrt})

(local binary {:e #(* $1 (^ 10 $2))
               "^" #(^ $1 $2)
               "*" #(* $1 $2)
               "/" #(/ $1 (nonzero $2))
               :div #(/ $1 (nonzero $2))
               :mod #(math.fmod (trunc $1) (nonzero (trunc $2)))
               :fmod #(math.fmod $1 (nonzero $2))
               "+" #(+ $1 $2)
               "-" #(- $1 $2)
               :round round
               "=" #(bool (= $1 $2))
               "<>" #(bool (not= $1 $2))
               "!=" #(bool (not= $1 $2))
               "<" #(bool (< $1 $2))
               ">" #(bool (> $1 $2))
               "<=" #(bool (<= $1 $2))
               ">=" #(bool (>= $1 $2))
               :and #(bool (and (not= $1 0) (not= $2 0)))
               :or #(bool (or (not= $1 0) (not= $2 0)))})

(local precedence {})
(each [level ops (pairs {10 [:neg :pos :e]
                         8 ["^"]
                         7 ["*" "/" :div :mod :fmod]
                         6 ["+" "-"]
                         5 [:round]
                         4 ["=" "<>" "!=" "<" ">" "<=" ">="]
                         3 [:and]
                         2 [:or]
                         -1 ["("]})]
  (each [_ op (ipairs ops)]
    (set (. precedence op) level)))

(fn run [s]
  (let [operands []
        operators []]
    (var pos 1)
    (var operand? true)

    (fn apply []
      (let [op (table.remove operators)
            right (table.remove operands)
            f (. unary op)
            left (when (not f) (table.remove operands))]
        (when (not (and right (or f left)))
          (error (.. "Missing operand for " op ".") 0))
        (table.insert operands (if f (f right) ((. binary op) left right)))))

    (fn top-precedence []
      ;; functions are at 9
      (let [op (. operators (length operators))]
        (if op (or (. precedence op) 9) -2)))

    (fn expect [operand what]
      (when (not= operand? operand)
        (error (.. "Unexpected " what ".") 0)))

    (fn push-value [n]
      (expect true "number")
      (table.insert operands (+ n 0.0))
      (set operand? false))

    (fn push-operator [op]
      (expect false (.. op " operator"))
      (while (<= (. precedence op) (top-precedence))
        (apply))
      (table.insert operators op)
      (set operand? true))

    (fn close-bracket []
      (while (> (top-precedence) -1)
        (apply))
      (when (not (table.remove operators))
        (error "Unexpected closing bracket." 0))
      (set operand? false))

    (while (<= pos (length s))
      (let [token (or (s:match "^%s+" pos) (s:match "^[%d.]+" pos)
                      (s:match "^%a+" pos) (s:match "^[<>!][=>]" pos)
                      (s:sub pos pos))
            op (token:lower)]
        (set pos (+ pos (length token)))
        (if (token:find "^%s")
            nil
            (tonumber token)
            (push-value (tonumber token))
            (= op :pi)
            (push-value math.pi)
            (and operand? (= op :e))
            (push-value (math.exp 1))
            (and operand? (= op "-"))
            (table.insert operators :neg)
            (and operand? (= op "+"))
            (table.insert operators :pos)
            (or (= op "(") (. unary op))
            (do
              (expect true (.. op " operator"))
              (table.insert operators op))
            (= op ")")
            (close-bracket)
            (. binary op)
            (push-operator op)
            (token:find "^%a")
            (error (.. "Unrecognized word \"" op "\".") 0)
            (error (.. "Unrecognized punctuation character \"" op "\".") 0))))
    (while (> (length operators) 0)
      (when (= (. operators (length operators)) "(")
        (error "Unclosed bracket." 0))
      (apply))
    (: "%.14g" :format (. operands 1))))

(fn eval [s]
  (let [(ok res) (pcall run s)]
    (if ok
        res
        (.. "<strong class=\"error\">Expression error: " res "</strong>"))))

{:eval eval}
