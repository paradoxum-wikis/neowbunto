;; The lovely AST evaluator

(local config (require :config))
(local parser (require :parser))
(local {: scrape-number} (require :wikitable))

;; ties by name so pairs order cannot change output
(fn longer-first? [a b]
  (let [la (length a)
        lb (length b)]
    (or (> la lb) (and (= la lb) (< a b)))))

(local expr-memos (setmetatable {} {:__mode :k}))

(fn extract-number [v]
  ;; numbers, "1,000", {{Money|7500}} scrape, N/A -> 0 (stats tables)
  (if (= (type v) :number)
      v
      (let [lower (v:lower)]
        (if (or (= lower "n/a") (= lower "na") (= lower "-") (= lower ""))
            0
            (scrape-number v)))))

(fn unresolved [name]
  ;; missing keys hard error (NS0)
  (error (.. "unresolved identifier '" name "'")))

(var eval-node nil)

(fn eval-formula [ctx name]
  ;; $NAME$ met while evaluating
  ;; in cache cells or #expr bodies
  (let [stack ctx.ident-stack]
    (when (. stack name)
      (error (.. "eval: cyclic formula '" name "'")))
    ;; parse before flag and pcall after
    ;; so that no error leaves it set
    (let [ast (parser.parse-var name ctx.formula-env ctx.parse-cache [])]
      (set (. stack name) true)
      (let [(ok res) (pcall eval-node ctx ast)]
        (set (. stack name) nil)
        (if ok res (error res 0))))))

(fn cell-formula-name [v]
  ;; $NAME$ still sitting in a cached cell (maybe glued $DPS$$RREF$)
  (when (and (= (type v) :string) (v:find "$" 1 true))
    (var s v)
    (when (v:find "<ref" 1 true)
      (set s (pick-values 1 (v:gsub "<ref[^>]*>.-</ref>" "")))
      (set s (pick-values 1 (s:gsub "<ref[^>]*/>" ""))))
    (s:match "%$([A-Za-z][%w%-]*)%$")))

(fn with-row! [ctx row f a b c]
  ;; a b c optional
  ;; pcall(f, ...) avoids a fresh closure
  (let [saved ctx.row]
    (set ctx.row row)
    (let [(ok res) (pcall f a b c)]
      (set ctx.row saved)
      (if ok res (error res 0)))))

(fn resolve-cell-value [ctx v label]
  ;; row-lookup already handled nil and numbers
  (or (extract-number v)
      (let [name (cell-formula-name v)]
        (if (not name) (error (.. "eval: not a number for '" label "': " v))
            (. ctx.formula-env name) (eval-formula ctx name)))))

(fn row-field [row name rof?]
  ;; cache rows keep Header_ROF
  ;; live row-rof mutates in place
  (if rof?
      (let [rv (. row (.. name "_ROF"))]
        (if (not= rv nil) rv (. row name)))
      (. row name)))

(fn row-lookup [ctx name]
  ;; exact key then stripped dual-write
  ;; still-$token$ is eval'd
  ;; missing is nil, not $VAR$
  (let [row ctx.row
        rof? ctx.rof?
        direct (row-field row name rof?)
        v (if (not= direct nil)
              direct
              (when (name:find "%s")
                (row-field row (pick-values 1 (name:gsub "%s+" "")) rof?)))]
    ;; nil = unresolvable as callers hard-error or soft-ident
    (if (= v nil) (when (= name "Level") ctx.level)
        (= (type v) :number) v
        (resolve-cell-value ctx v name))))

(fn cache-get [cache level branch]
  (when cache
    (if (and branch (not= branch ""))
        (or (. cache (.. (tostring level) branch)) (. cache level))
        (. cache level))))

(fn table-lookup [ctx tname col]
  (let [tc ctx.table-cache
        entry (or (. tc tname) (. tc (tname:gsub "%s+" "")))
        row (cache-get entry ctx.level ctx.branch)]
    (when row
      (with-row! ctx row row-lookup ctx col))))

(fn array-index [level branch schema]
  ;; same (branch, level) -> flat walk as sum-series
  (let [lvl (or (tonumber level) 0)]
    (if (not schema)
        (when (>= lvl 0) (+ lvl 1))
        (let [trunk (or (. schema 1) "N")
              target (if (and branch (not= branch "")) branch trunk)]
          (var found nil)
          (var trunk-lvl 0)
          (local branch-lvls {})
          (each [i letter (ipairs schema) &until found]
            (if (= letter trunk)
                (do
                  (when (and (= target trunk) (= trunk-lvl lvl))
                    (set found i))
                  (set trunk-lvl (+ trunk-lvl 1)))
                (do
                  (when (not (. branch-lvls letter))
                    (set (. branch-lvls letter) trunk-lvl))
                  (when (and (= target letter) (= (. branch-lvls letter) lvl))
                    (set found i))
                  (set (. branch-lvls letter) (+ (. branch-lvls letter) 1)))))
          found))))

(fn sum-series [costs level branch schema]
  (let [lvl (or (tonumber level) 0)]
    (if (not schema)
        (let [cs (or costs [])]
          (var total 0)
          (var i 1)
          (while (and (not= (. cs i) nil) (<= (- i 1) lvl))
            (set total (+ total (. cs i)))
            (set i (+ i 1)))
          total)
        (let [trunk (or (. schema 1) "N")
              target (if (and branch (not= branch "")) branch trunk)]
          (var total 0)
          (var trunk-lvl 0)
          (local branch-lvls {})
          (each [i letter (ipairs schema)]
            (let [cost (or (. costs i) 0)]
              (if (= letter trunk)
                  (do
                    (if (= target trunk)
                        (when (<= trunk-lvl lvl)
                          (set total (+ total cost)))
                        (set total (+ total cost)))
                    (set trunk-lvl (+ trunk-lvl 1)))
                  (do
                    (when (not (. branch-lvls letter))
                      (set (. branch-lvls letter) trunk-lvl))
                    (when (and (= target letter)
                               (<= (. branch-lvls letter) lvl))
                      (set total (+ total cost)))
                    (set (. branch-lvls letter) (+ (. branch-lvls letter) 1))))))
          total))))

(fn expr-bindings [ctx ?s]
  (let [b {}]
    (each [k v (pairs ctx.row)]
      (when (= (type v) :number)
        (when (or (not ?s) (?s:find k 1 true))
          (set (. b k) v))
        (when (k:find "%s")
          (let [(stripped) (k:gsub "%s+" "")]
            (when (or (not ?s) (?s:find stripped 1 true))
              (set (. b stripped) v))))))
    ;; pin/series ctx.level overrides row Level for #expr
    (when (or (not ?s) (?s:find "Level" 1 true))
      (set b.Level ctx.level))
    b))

(fn ident-byte? [c]
  (and c (or (<= 48 c 57) (<= 65 c 90) (<= 97 c 122) (= c 95))))

(fn mid-multiword? [s a]
  ;; Damage tail i.e. "Critical Damage"
  ;; not the bare name after " + "
  (var i (- a 1))
  (while (and (> i 0) (= (s:byte i) 32))
    (set i (- i 1)))
  (and (> i 0) (let [c (s:byte i)]
                 (or (ident-byte? c) (= c 93)))))

;; 0 and -0 share a key but print differently, NaN is no key
(local num-strs {})
(fn num-str [n]
  (if (and (not= n 0) (= n n))
      (or (. num-strs n) (let [str (tostring n)]
                           (set (. num-strs n) str)
                           str))
      (tostring n)))

(fn materialize-ident [s name val]
  ;; skipped hits are copied along with the next replaced one
  (let [nl (length name)]
    (var a (s:find name 1 true))
    (if (not a)
        s
        (let [v (num-str val)]
          (var out nil)
          (var from 1)
          (while a
            (let [prev (s:byte (- a 1))
                  nxt (s:byte (+ a nl))]
              (when (and (not= prev 46) (not (ident-byte? prev))
                         (or (not= prev 32) (not (mid-multiword? s a)))
                         (not (ident-byte? nxt)))
                (set out (.. (or out "") (s:sub from (- a 1)) v))
                (set from (+ a nl))))
            (set a (s:find name (+ a nl) true)))
          (if out (.. out (s:sub from)) s)))))

(fn materialize-expr [source bindings]
  ;; #expr has no variables
  ;; Scribunto does not preprocess PF args
  (var s (or source ""))
  (when bindings
    (let [(k v) (next bindings)]
      (if (= (next bindings k) nil)
          (when (= (type v) :number)
            (set s (materialize-ident s k v)))
          (let [names []]
            (each [k v (pairs bindings)]
              (when (and (= (type v) :number) (s:find k 1 true))
                (table.insert names k)))
            (table.sort names longer-first?)
            (each [_ name (ipairs names)]
              (set s (materialize-ident s name (. bindings name))))))))
  s)

(fn remote-cell-number [ctx row v]
  ;; cache cells may still be $CDMG$ etc.
  (if (= (type v) :number)
      v
      (let [fname (cell-formula-name v)]
        (if fname
            ;; nil on fail
            ;; #expr then errors loud on the raw name
            (let [saved ctx.row]
              (set ctx.row row)
              (let [(ok res) (pcall eval-formula ctx fname)]
                (set ctx.row saved)
                (and ok (= (type res) :number) res)))
            (extract-number v)))))

(fn materialize-dotrefs [source ctx]
  ;; only tables named in the body
  ;; as page cache has every table
  (var s (tostring (or source "")))
  (let [tc ctx.table-cache
        keys []
        vals {}]
    (when tc
      (each [tname levels (pairs tc)]
        (when (and (= (type tname) :string) (= (type levels) :table)
                   (not (tname:find "|" 1 true)) (s:find tname 1 true)
                   (s:find (.. tname ".") 1 true))
          (let [row (cache-get levels ctx.level ctx.branch)]
            (when row
              (each [col _ (pairs row)]
                (when (and (= (type col) :string) (s:find col 1 true)
                           (not (col:match "_ROF$")))
                  (let [key (.. tname "." col)]
                    (when (and (= (. vals key) nil) (s:find key 1 true))
                      (let [n (remote-cell-number ctx row
                                                  (row-field row col ctx.rof?))]
                        ;; false = miss, not looked up again
                        (set (. vals key) (or n false))
                        (when n
                          (table.insert keys key))))))))))))
    (table.sort keys longer-first?)
    (each [_ key (ipairs keys)]
      (let [vs (tostring (. vals key))
            vlen (length vs)]
        (var from 1)
        (var done false)
        (while (not done)
          (let [(a b) (s:find key from true)]
            (if a
                (do
                  (set s (.. (s:sub 1 (- a 1)) vs (s:sub (+ b 1))))
                  (set from (+ a vlen)))
                (set done true)))))))
  s)

;; #expr is pure, $FNC-TOTAL-X$ repeats it per level per row
;; number kept too, tonumber per hit is slow
(fn parser-expr [frame expr]
  (let [memo (or (. expr-memos frame)
                 (let [m {}]
                   (set (. expr-memos frame) m)
                   m))
        hit (. memo expr)]
    (if (not= hit nil)
        hit
        (let [out (frame:callParserFunction {:name "#expr" :args [expr]})
              res [out (tonumber out)]]
          (set (. memo expr) res)
          res))))

(fn alpha-byte? [c]
  (and c (or (<= 65 c 90) (<= 97 c 122))))

(fn has-table-col? [expr]
  ;; lua find "." is too eager
  ;; %a%.%a tries every position
  (var a (expr:find "." 1 true))
  (var found false)
  (while (and a (not found))
    (set found (and (alpha-byte? (expr:byte (- a 1)))
                    (alpha-byte? (expr:byte (+ a 1)))))
    (set a (expr:find "." (+ a 1) true)))
  found)

(fn materialize-dollars [source ctx]
  (if (not (source:find "$" 1 true))
      source
      (pick-values 1 (source:gsub "%$([^%$]+)%$"
                                  (fn [name]
                                    (let [n (eval-formula ctx name)]
                                      (when (not= (type n) :number)
                                        (error (.. "eval: $" name
                                                   "$ in #expr is not a number")))
                                      (tostring n)))))))

(fn materialize-expr-body [source ctx]
  ;; Table.Col first as ltr expand may already put things on the row
  ;; i.e. Damage=n
  (let [src (materialize-dollars (tostring (or source "")) ctx)
        expr0 (if (has-table-col? src)
                  (materialize-dotrefs src ctx)
                  src)
        b (expr-bindings ctx expr0)]
    (materialize-expr expr0 b)))

(fn expand-inline-expr [text ctx]
  (pick-values 1 (text:gsub "{{#expr:(.-)}}"
                            (fn [body]
                              ;; #expr shows its own error on failed lookup
                              (let [(ok expr) (pcall materialize-expr-body body
                                                     ctx)]
                                (. (parser-expr ctx.frame
                                                (or (and ok expr) body))
                                   1))))))

(fn eval-mw-expr-node [source ctx]
  (let [expr (materialize-expr-body source ctx)
        [out n] (parser-expr ctx.frame expr)]
    (when (= n nil)
      ;; out is <strong class="error">Expression error: ...</strong>
      (error (.. "eval: #expr " expr ": " (out:gsub "<[^>]*>" ""))))
    n))

(fn substitute-row-keys [text row level]
  (var s (tostring (or text "")))
  (let [keys []]
    (each [k v (pairs (or row {}))]
      (when (= (type v) :number)
        (table.insert keys k)))
    (table.sort keys longer-first?)
    (when (and level (= (. row "Level") nil))
      (set s (pick-values 1 (s:gsub "Level" (tostring level)))))
    (each [_ k (ipairs keys)]
      (when (s:find k 1 true)
        (let [pat (k:gsub "([^%w])" "%%%1")]
          (set s (pick-values 1 (s:gsub pat (tostring (. row k))))))))
    (when (and level (s:find "Level" 1 true))
      (set s
           (pick-values 1
                        (s:gsub "Level" (tostring (or (. row "Level") level))))))
    s))

(fn eval-wikitext [raw ctx]
  ;; whole-string tonumber only
  ;; there shooould be no 1st digit scrape
  ;; #expr first so local Damage cannot eat Table.Damage
  (let [expanded (expand-inline-expr raw ctx)
        subbed (substitute-row-keys expanded ctx.row ctx.level)
        done (ctx.frame:preprocess subbed)]
    ;; tonumber skips whitespace around it
    (or (tonumber done) done)))

(fn eval-at-level [ctx lvl ast]
  (let [saved-level ctx.level
        row ctx.row
        saved-rl row.Level]
    (set ctx.level lvl)
    (set row.Level lvl)
    (let [(ok res) (pcall eval-node ctx ast)]
      (set ctx.level saved-level)
      (set row.Level saved-rl)
      (if ok res (error res 0)))))

(fn sum-formula-series [ctx name]
  (let [ast (parser.parse-var name ctx.formula-env ctx.parse-cache [])]
    (var total 0)
    (for [i 0 ctx.level]
      (let [n (eval-at-level ctx i ast)]
        (when (not= (type n) :number)
          (error (.. "eval: $" name "$ at level " (tostring i)
                     " is not a number: " (tostring n))))
        (set total (+ total n))))
    total))

(fn sum-total [ctx name]
  ;; number list or name of formula to sum
  (var series (. ctx.series name))
  (when (not series)
    (let [key (config.get-array-var-key ctx.vars ctx.prefix name)
          raw (or (. ctx.vars key) "")]
      (set series
           (if (config.is-numeric-array-body raw)
               (config.parse-number-list raw)
               (raw:find "%S")
               ;; $PVP-EXP$ on PVP tab instead of $EXP$
               (key:sub 2 -2)
               (error (.. "eval: $FNC-TOTAL-" name
                          "$ has no numeric series or formula at " key))))
      (set (. ctx.series name) series)))
  (if (= (type series) :table)
      (sum-series series ctx.level ctx.branch ctx.schema)
      (sum-formula-series ctx series)))

(fn binop [op lv rv]
  (case op
    "+" (+ lv rv)
    "-" (- lv rv)
    "*" (* lv rv)
    "/" (if (= rv 0)
            (error "eval: division by zero")
            (/ lv rv))
    "%" (if (= rv 0)
            (error "eval: modulo by zero")
            (% lv rv))
    _ (error (.. "eval: unknown binop " (tostring op)))))

;; dispatch table are cheaper than Fennel's `match` on every node
(local node-handlers {})

(fn node-handlers.num [_ctx node]
  (. node 2))

(fn node-handlers.ident [ctx node]
  (or (row-lookup ctx (. node 2)) (unresolved (. node 2))))

(fn node-handlers.soft-ident [ctx node]
  ;; lone ident use column first
  ;; else display text ($Hello$ = World)
  (or (row-lookup ctx (. node 2)) (. node 2)))

(fn node-handlers.dotref [ctx node]
  (let [v (table-lookup ctx (. node 2) (. node 3))]
    (if (= v nil)
        (error (.. "eval: unresolved table lookup '" (. node 2) "." (. node 3)
                   "'"))
        v)))

(fn node-handlers.binop [ctx node]
  (binop (. node 2) (eval-node ctx (. node 3)) (eval-node ctx (. node 4))))

(fn node-handlers.pow [ctx node]
  (^ (eval-node ctx (. node 2)) (eval-node ctx (. node 3))))

(fn node-handlers.unop [ctx node]
  (- (eval-node ctx (. node 3))))

(fn node-handlers.pin [ctx [_ lvl br ast]]
  (let [saved-level ctx.level
        saved-branch ctx.branch
        names ctx.branch-map]
    (set ctx.level lvl)
    (when br
      (set ctx.branch (or (. names br) (. names (br:gsub "%s+" "")) br)))
    (let [(ok res) (pcall eval-node ctx ast)]
      (set ctx.level saved-level)
      (set ctx.branch saved-branch)
      (if ok res (error res 0)))))

(fn node-handlers.intrinsic [ctx node]
  (case (. node 2)
    :totalprice (sum-series ctx.costs ctx.level ctx.branch ctx.schema)
    :total (sum-total ctx (. node 3))
    _ (error (.. "eval: unknown intrinsic " (tostring (. node 2))))))

(fn node-handlers.array [ctx [_ elements]]
  (or (. elements (array-index ctx.level ctx.branch ctx.schema))
      (error (.. "eval: array index out of range at level "
                 (tostring ctx.level)))))

(fn node-handlers.literal [_ctx node]
  (. node 2))

(fn node-handlers.mw-expr [ctx node]
  (eval-mw-expr-node (. node 2) ctx))

(fn node-handlers.wikitext [ctx node]
  (eval-wikitext (. node 2) ctx))

(fn node-handlers.varref [_ctx node]
  (error (.. "eval: unspliced $VAR$ left in tree: $" (. node 2)
             "$ (config keys are not formula-evaluable)")))

(set eval-node
     (fn [ctx node]
       (let [tag (and (= (type node) :table) (. node 1))
             h (and tag (. node-handlers tag))]
         (if h
             (h ctx node)
             (error (.. "eval: unhandled node tag " (tostring tag)))))))

(fn eval-string [s ctx var-env]
  (let [ast (if (and var-env (next var-env))
                (let [(a _) (parser.parse-with-env s var-env)] a)
                (parser.parse-string s))]
    (eval-node ctx ast)))

{:eval-node eval-node
 :eval-string eval-string
 :cache-get cache-get
 :sum-series sum-series
 :sum-total sum-total
 :expr-bindings expr-bindings
 :expand-inline-expr expand-inline-expr}
