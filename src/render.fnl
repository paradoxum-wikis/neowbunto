;; Page render

(local config (require :config))
(local parser (require :parser))
(local eval (require :eval))
(local wikitable (require :wikitable))
(local tablecache (require :tablecache))

(local {: byte : find : sub} string)

(local ws-byte {32 true 9 true 10 true 11 true 12 true 13 true})

(fn trim [s]
  (let [str (tostring (or s ""))]
    (if (or (. ws-byte (byte str 1)) (. ws-byte (byte str -1)))
        (let [a (or (str:find "%S") (+ (length str) 1))]
          (var b (length str))
          (while (and (>= b a) (str:find "^%s" b))
            (set b (- b 1)))
          (str:sub a b))
        str)))

(fn each-line [text]
  (var pos 1)
  (fn []
    (when pos
      (let [nl (text:find "\n" pos true)
            line (text:sub pos (- (or nl (+ (length text) 1)) 1))]
        (set pos (and nl (+ nl 1)))
        line))))

;; $VAR$ names left raw on this page
(var failed {})

(fn warn! [name reason ctx]
  ;; only shows above edit preview
  ;; bad formula fails on every row
  ;; so its first error is enough
  (when (not (. failed name))
    (set (. failed name) true)
    (let [place (if ctx.where (.. " at level " ctx.level ctx.where) "")]
      (mw.addWarning (.. "'''Neowbunto''': "
                         (mw.text.nowiki (.. "$" name "$" place ": " reason)))))))

;; formatNum is a PHP bridge
;; warm once per page
(var cached-format-num false)
(var format-memo {})
(local format-strs {2 "%.2f" 3 "%.3f"})

(fn warm-format-num! []
  (when (= cached-format-num false)
    (let [lang (and mw mw.language (mw.language.getContentLanguage))]
      (set cached-format-num (if (and lang lang.formatNum)
                                 (fn [n] (lang:formatNum n))
                                 nil))))
  cached-format-num)

(fn strip-zeros [raw]
  (if (= (byte raw -1) 48)
      (pick-values 1 (raw:gsub "%.?0+$" ""))
      raw))

(fn fmt [n dec]
  (if (not= (type n) :number)
      (tostring n)
      (do
        (when (= cached-format-num false)
          (warm-format-num!))
        (let [d (or dec 2)
              raw (: (or (. format-strs d) (.. "%." d "f")) :format n)]
          (if cached-format-num
              (or (. format-memo raw)
                  (let [out (cached-format-num (tonumber (strip-zeros raw)))]
                    (set (. format-memo raw) out)
                    out))
              (tostring (tonumber (strip-zeros raw))))))))

(fn extract-prefix [pre-text]
  (var last "")
  (local text (tostring (or pre-text "")))
  (each [name (text:gmatch "|%s*([^|\n]+)%s*")]
    (let [raw (trim name)]
      (when (and (not (raw:match "^%-*$")) (not (raw:match "=%s*$")))
        (let [(n) (raw:gsub "[^%a%d]+" "")]
          (when (and (not= n "") (not= (n:lower) "tabber"))
            (set last n))))))
  (when (and (= last "") (text:find "-" 1 true) (text:find "=" 1 true))
    (each [name (text:gmatch "%-?%-%s*|?%s*([^|\n<>={}\t/]+)%s*=%s*")]
      (let [(n) (: (trim name) :gsub "[^%a%d]+" "")]
        (when (not= n "")
          (set last n)))))
  last)

(fn new-toggle-builder [?seed]
  (when ?seed
    (math.randomseed ?seed))
  (when (and (not ?seed) os os.clock)
    (math.randomseed (math.floor (* (os.clock) 777777777))))
  {:id (.. "rofbug-" (tostring (math.random 100000 999999)))
   :classes []
   :cell-count 0})

(fn next-cell-toggle! [builder]
  (let [cell-id (.. builder.id "-c" builder.cell-count)]
    (set builder.cell-count (+ builder.cell-count 1))
    (table.insert builder.classes (.. "mw-customtoggle-" cell-id "-off"))
    (table.insert builder.classes (.. "mw-customtoggle-" cell-id "-on"))
    cell-id))

(fn rof-cell-html [cell-id v-norm v-rof]
  (.. "<span class=\"mw-collapsible mw-collapsed\" id=\"mw-customcollapsible-"
      cell-id "-off\">" v-norm "</span>"
      "<span class=\"mw-collapsible\" id=\"mw-customcollapsible-" cell-id
      "-on\">" v-rof "</span>"))

(fn history-page? []
  ;; never show .open-se on /History
  ;; not until I add historical data support for SE, at least
  (let [title (and mw mw.title (mw.title.getCurrentTitle))
        page-name (or (and title title.text) "")]
    (and (not= page-name "") (page-name:find "/History" 1 true) true)))

(fn make-editor-btn-html [is-fse]
  (if (or (not is-fse) (history-page?))
      nil
      (let [title (and mw mw.title (mw.title.getCurrentTitle))
            page-name (or (and title title.text) "TestPage")
            enc (if (and mw mw.uri mw.uri.encode)
                    (mw.uri.encode page-name "PATH")
                    page-name)]
        ;; see [[MediaWiki:Shared.css]] for class
        (.. "<div class=\"wds-button open-se\">" "[https://se.tds.wiki/tower/"
            enc " Open in Statistics Editor]" "</div>"))))

(fn wrap-rofbug [table-out builder is-fse]
  (let [label-id (.. builder.id "-label")
        classes []]
    (each [_ c (ipairs builder.classes)]
      (table.insert classes c))
    (table.insert classes (.. "mw-customtoggle-" label-id "-off"))
    (table.insert classes (.. "mw-customtoggle-" label-id "-on"))
    (let [btn-classes (table.concat classes " ")
          btn (.. "<div class=\"wds-button " btn-classes "\">"
                  "<span class=\"mw-collapsible\" id=\"mw-customcollapsible-"
                  label-id "-on\">Disable Rate of Fire Bug</span>"
                  "<span class=\"mw-collapsible mw-collapsed\" id=\"mw-customcollapsible-"
                  label-id "-off\">Enable Rate of Fire Bug</span>" "</div>")
          editor (or (make-editor-btn-html is-fse) "")
          body (.. "<div>\n" table-out "\n</div>")]
      (.. "<div class=\"rofbug-wrapper\">" btn editor body "</div>"))))

(fn formula-name-evaluable? [name formula-env]
  ;; $Base Stats.Damage@3$ needs no var
  (let [(base pin-lvl) (parser.parse-pin-parts name)]
    (or (. formula-env base) (= base "FNC-TOTALPRICE")
        (base:find "^FNC%-TOTAL%-.") (and pin-lvl (base:find "." 1 true)))))

;; free fn pcall(f, ...) so we do not alloc a closure per $VAR$
(fn eval-known-var [name ctx]
  (eval.eval-node ctx
                  (parser.parse-var name ctx.formula-env ctx.parse-cache [])))

(fn eval-var-name [name ctx]
  ;; unknown -> nil (leave token)
  ;; known still pcall so one bad cell
  ;; (N/A, wikilinks) does not abort the whole page
  (let [ast (. ctx.parse-cache name)
        (ok res) (if ast
                     (pcall eval.eval-node ctx ast)
                     (formula-name-evaluable? name ctx.formula-env)
                     (pcall eval-known-var name ctx)
                     ;; typo unless config key or prose between two $
                     (and (name:find "^%a[%w@-]*$")
                          (not (config.config-name? name)))
                     (values false "not defined in <var>")
                     true)]
    (if ok
        res
        ;; "Module:Neowbunto:1: eval: division by zero" -> "division by zero"
        (let [(msg) (res:gsub "^[^\n']-:%d+: " "")
              (reason) (msg:gsub "^%l+: " "")]
          (warn! name reason ctx)))))

(fn gsub-dollars [s env f]
  ;; gsub "%$([^%$]+)%$" by hand
  ;; so $500 cannot pair with $DPS$
  ;; while known $50REF$ still counts
  (var out nil)
  (var from 1)
  (var a (find s "$" 1 true))
  (while a
    (let [b (find s "$" (+ a 1) true)
          name (and b (sub s (+ a 1) (- b 1)))]
      (if (and b (or (. env name) (find name "^%a")))
          (let [r (f name)]
            (when r
              (set out (.. (or out "") (sub s from (- a 1)) r))
              (set from (+ b 1)))
            (set a (find s "$" (+ b 1) true)))
          (set a b))))
  (if out (.. out (sub s from)) s))

;; module-level so gsub-dollars gets one shared callback
;; only safe while eval never calls back into render
(var xd-ctx nil)
(local xd-active {})

(fn expand-token [name]
  ;; $A$ = {{Foo|$A$}} never ends
  ;; so the inner $A$ stays raw
  (if (. xd-active name)
      (warn! name "refers back to itself" xd-ctx)
      (let [r (eval-var-name name xd-ctx)]
        (if (not= (type r) :string)
            (and r (fmt r))
            (find r "$" 1 true)
            (do
              (set (. xd-active name) true)
              (let [out (gsub-dollars r xd-ctx.formula-env expand-token)]
                (set (. xd-active name) nil)
                out))
            r))))

(fn expand-dollars [text ctx]
  ;; replacements are not scanned again
  ;; so expand-token recurses into them
  (set xd-ctx ctx)
  (gsub-dollars text ctx.formula-env expand-token))

(fn hide-failed [name]
  ;; finalize-output would retry $NAME$ at level 0
  ;; so build-out turns \1 back into $ after it
  (when (. failed name)
    (.. "\1" name "\1")))

(fn coerce-row-value [v]
  (or (wikitable.scrape-number v) v))

(fn tab-ctx [cfg prefix parse-cache frame page-cache]
  ;; everything that eval reads
  ;; COST/SCHEMA once per tab
  (let [vars cfg.vars
        costs (. vars (config.get-var-key vars prefix "COST"))]
    {:row {}
     :level 0
     :branch ""
     :ident-stack {}
     :vars vars
     :prefix prefix
     :formula-env cfg.formula-env
     :parse-cache parse-cache
     :frame frame
     ;; tab-scope cache so same title e.g. Regular/PVP do not collide
     :table-cache (tablecache.scope-page-cache page-cache prefix)
     :branch-map (config.build-branch-map vars prefix)
     :costs (config.parse-number-list (or costs ""))
     :schema (config.parse-schema (. vars
                                     (config.get-var-key vars prefix "SCHEMA")))}))

(fn set-row-field! [row header stripped value]
  (set (. row header) value)
  (when (not= stripped header)
    (set (. row stripped) value))
  value)

;; reused, a fresh {} rehashes as keys go in
(fn clear-row! [row]
  (each [k _ (pairs row)]
    (set (. row k) nil))
  row)

(fn process-table [tbl parsed ctx-n ctx-r cfg builder rc-names]
  ;; ctx-r reads ROF bugged values
  ;; and is nil without ROFBUG
  (let [headers []
        header-keys []
        out []
        recursion {}
        line-cells parsed.line-cells
        ;; shared with the page cache rows, never write into it
        outc []
        formula-env ctx-n.formula-env
        rof-cols cfg.rof-cols
        row-rof (and ctx-r {})
        has-rc (next rc-names)
        branch (wikitable.detect-branch parsed.title ctx-n.branch-map)
        where (if parsed.title
                  (.. " in \"" parsed.title "\"")
                  " in an untitled table")]
    (each [_ ctx (ipairs [ctx-n ctx-r])]
      (set ctx.branch branch)
      (set ctx.where where))
    (var level -1)
    (var col-idx 1)
    ;; lines must be classified exactly like parse-table or li drifts
    (var li 0)
    (var row-norm {})
    (var spare-norm {})
    (var bound-norm nil)
    (var rc? false)

    (fn take-rc [name]
      (when (. rc-names name)
        (set rc? true)
        ""))

    (fn bind-row! []
      (set bound-norm row-norm)
      (set ctx-n.row row-norm)
      ;; no Level column means level 0 like free text
      (set ctx-n.level (math.max level 0))
      (when ctx-r
        (set ctx-r.row row-rof)
        (set ctx-r.level ctx-n.level)))

    ;; ctx still has last row of previous table
    (bind-row!)
    (each [line (each-line tbl)]
      ;; split-row-cells trims the cells
      (let [t (if (. ws-byte (byte line 1)) (trim line) line)
            b (byte t 1)]
        (if (and (= b 124) (= (byte t 2) 45))
            (do
              (set col-idx 1)
              ;; a header line after |- still evals against the bound row,
              ;; so swap in the spare instead of clearing it
              (if (= bound-norm row-norm)
                  (let [old row-norm]
                    (set row-norm (clear-row! spare-norm))
                    (set spare-norm old))
                  (clear-row! row-norm))
              (when ctx-r
                (clear-row! row-rof))
              (when (>= level 0)
                (set-row-field! row-norm "Level" "Level" level)
                (when ctx-r
                  (set-row-field! row-rof "Level" "Level" level)))
              (table.insert out line))
            (and (= b 33) (not (: (t:lower) :find "colspan" 1 true)))
            (do
              (set li (+ li 1))
              (if (t:find "$" 1 true)
                  (let [body (t:sub 2)
                        (norm) (body:gsub "%|%|" "!!")]
                    (each [cell (: (.. norm "!!") :gmatch "([^!]*)!!")]
                      (let [hc (trim cell)]
                        (when (not= hc "")
                          (let [temp (expand-dollars hc ctx-n)
                                clean (wikitable.clean-header-text temp)]
                            (when (not= clean "")
                              (table.insert headers clean)
                              (table.insert header-keys
                                            (pick-values 1
                                                         (clean:gsub "%s+" "")))))))))
                  (each [_ h (ipairs (. line-cells li))]
                    (table.insert headers h)
                    (table.insert header-keys (pick-values 1 (h:gsub "%s+" "")))))
              (table.insert out line))
            (and (= b 124) (not= (byte t 2) 125))
            (do
              (set li (+ li 1))
              (local cells (. line-cells li))
              (bind-row!)
              (each [ci cell0 (ipairs cells)]
                (var cell cell0)
                (when has-rc
                  (set rc? false)
                  (let [content (gsub-dollars cell formula-env take-rc)]
                    (if (not rc?)
                        (set (. recursion col-idx) nil)
                        (do
                          (when (content:find "%S")
                            (set (. recursion col-idx) (trim content)))
                          (set cell (or (. recursion col-idx) ""))))))
                (let [h (. headers col-idx)
                      h-key (. header-keys col-idx)]
                  (when (= h "Level")
                    (let [keys (wikitable.parse-level-keys (wikitable.split-attrs cell))]
                      (if (> (length keys) 0)
                          (let [k0 (. keys 1)
                                k0s (tostring k0)
                                from-str (k0s:match "^%d+")]
                            (set level
                                 (or (and (= (type k0) :number) k0)
                                     (and from-str (tonumber from-str))
                                     (+ level 1))))
                          (set level (or (tonumber cell) (+ level 1)))))
                    (set-row-field! row-norm "Level" "Level" level)
                    (when ctx-r
                      (set-row-field! row-rof "Level" "Level" level))
                    (bind-row!))
                  (var v-norm cell)
                  (var v-rof cell)
                  ;; dual expand only with ROF as formulas may read things like Firerate_ROF
                  (when (cell:find "$" 1 true)
                    (set v-norm (expand-dollars cell ctx-n))
                    (when ctx-r
                      (set v-rof (expand-dollars cell ctx-r))))
                  (when (v-norm:find "{{#expr:" 1 true)
                    (set v-norm (eval.expand-inline-expr v-norm ctx-n)))
                  (when (and ctx-r (v-rof:find "{{#expr:" 1 true))
                    (set v-rof (eval.expand-inline-expr v-rof ctx-r)))
                  ;; most cells are plain numbers
                  (local num (tonumber v-norm))
                  (local (value attrs)
                         (if num v-norm (wikitable.split-attrs v-norm)))
                  (local norm (or num (coerce-row-value value)))
                  (var rof norm)
                  (when ctx-r
                    (if (= v-rof v-norm)
                        (set v-rof value)
                        (do
                          (set v-rof (wikitable.split-attrs v-rof))
                          (set rof (coerce-row-value v-rof)))))
                  (when h
                    (set-row-field! row-norm h h-key norm)
                    (when ctx-r
                      (set-row-field! row-rof h h-key rof)))
                  (when (and ctx-r h (. rof-cols h) (= (type norm) :number))
                    (let [rv (tablecache.rof-bug norm cfg.rof-offset)]
                      (set-row-field! row-rof h h-key rv)
                      (set v-rof (fmt rv 3))))
                  (if (and ctx-r (not= value v-rof))
                      ;; attrs only work outside of spans
                      (set (. outc ci)
                           (.. (or attrs "")
                               (rof-cell-html (next-cell-toggle! builder) value
                                              v-rof)))
                      (set (. outc ci) v-norm))
                  (set col-idx (+ col-idx 1))))
              (var row (table.concat outc "||" 1 (length cells)))
              (when (next failed)
                (set row (gsub-dollars row formula-env hide-failed)))
              ;; glued |- |+ |} are row / caption / end instead of cell
              (table.insert out (.. (if (row:find "^[-+}]") "| " "|") row)))
            (table.insert out line))))
    (table.concat out "\n")))

(fn get-attr [attrs attr-name]
  (or (attrs:match (.. attr-name "%s*=%s*\"([^\"]+)\""))
      (attrs:match (.. attr-name "%s*=%s*'([^']+)'"))
      (attrs:match (.. attr-name "%s*=%s*([^%s\"'/>]+)"))))

(fn finalize-output [o ctx]
  ;; free-text $VAR$ (Help: "... is $EQ$!") + leftovers after table expand
  ;; same $...$ scan as expand-dollars
  ;; repeated <ref> is full once then <ref name/>
  (let [uses {}
        named {}]
    (gsub-dollars o ctx.formula-env
                  (fn [name]
                    (set (. uses name) (+ (or (. uses name) 0) 1))))
    (gsub-dollars o ctx.formula-env
                  (fn [name]
                    (let [r (eval-var-name name ctx)]
                      (if (= r nil)
                          ;; unevaluable FNC-* config keys are not display text
                          (when (name:find "^FNC%-") "")
                          (= (type r) :number)
                          (fmt r)
                          (let [(attrs body) (when (> (. uses name) 1)
                                               (r:match "^%s*<ref%s*([^>]*)>(.-)</ref>%s*$"))]
                            (if attrs
                                (let [group (get-attr attrs "group")
                                      group-attr (if group
                                                     (.. " group=\"" group "\"")
                                                     "")
                                      ref-name (or (get-attr attrs "name")
                                                   (: (name:gsub "[^%a%d]" "")
                                                      :lower))
                                      tag (.. "<ref" group-attr " name=\""
                                              ref-name "\"")]
                                  (if (. named name)
                                      (.. tag "/>")
                                      (do
                                        (set (. named name) true)
                                        (.. tag ">" body "</ref>"))))
                                (find r "$" 1 true)
                                (expand-dollars (.. "$" name "$") ctx)
                                r))))))))

(fn build-out [content cfg frame builder]
  (let [spans (wikitable.find-table-spans content)
        parsed []
        prefixes []
        pres []
        rc-names (collect [k v (pairs cfg.vars)]
                   (when (= v "$FNC-RECURSION$")
                     (values (k:sub 2 -2) true)))
        result []]
    ;; $FNC-RECURSION$ works without alias too
    (when (content:find "$FNC-RECURSION$" 1 true)
      (set (. rc-names "FNC-RECURSION") true))
    ;; prefixes while parsing
    ;; register needs them before process-table
    (var cursor 1)
    (var prefix "")
    (each [_ span (ipairs spans)]
      (let [pre (content:sub cursor (- span.start 1))
            tab (extract-prefix pre)]
        (when (not= tab "")
          (set prefix tab))
        (table.insert pres pre)
        (table.insert parsed (wikitable.parse-table span.text {} true))
        (table.insert prefixes prefix)
        (set cursor (+ span.stop 1))))
    (let [parse-cache {}
          page-cache (tablecache.build-page-cache parsed
                                                  {:table-prefixes prefixes
                                                   :index-overrides cfg.index
                                                   :rof-cols cfg.rof-cols
                                                   :rof-offset cfg.rof-offset})
          tabs {}]
      (each [i span (ipairs spans)]
        ;; free text kept raw until finalize-output (needs ref counts)
        (table.insert result (. pres i))
        (let [prefix (. prefixes i)]
          (when (not (. tabs prefix))
            (let [ctx-n (tab-ctx cfg prefix parse-cache frame page-cache)
                  ctx-r (when (next cfg.rof-cols)
                          (collect [k v (pairs ctx-n)] k v))]
              (when ctx-r
                (set ctx-r.rof? true))
              (set (. tabs prefix) [ctx-n ctx-r])))
          (let [[ctx-n ctx-r] (. tabs prefix)]
            (table.insert result
                          (process-table span.text (. parsed i) ctx-n ctx-r cfg
                                         builder rc-names)))))
      (table.insert result (content:sub cursor))
      (let [ctx (tab-ctx cfg cfg.prefix parse-cache frame page-cache)
            o (trim (finalize-output (table.concat result) ctx))]
        (if (next failed)
            (pick-values 1 (o:gsub "\1" "$"))
            o)))))

(fn blank-byte? [b]
  (or (= b 32) (= b 9)))

(fn strip-var-blocks [content]
  ;; gsub "[ \t]*<var>.-</var>[ \t]*\n?" by hand, the pattern tries every char
  (let [c (tostring (or content ""))
        out []]
    (var cursor 1)
    (var pos 1)
    (var more true)
    (while more
      (let [p (c:find "<var>" pos true)
            q (and p (c:find "</var>" (+ p 5) true))]
        (if (not q)
            (set more false)
            (do
              (var s p)
              (while (and (> s cursor) (blank-byte? (byte c (- s 1))))
                (set s (- s 1)))
              (var e (+ q 6))
              (while (blank-byte? (byte c e))
                (set e (+ e 1)))
              (when (= (byte c e) 10)
                (set e (+ e 1)))
              (table.insert out (c:sub cursor (- s 1)))
              (set cursor e)
              (set pos e)))))
    (table.insert out (c:sub cursor))
    (table.concat out)))

(fn render-page [content frame ?opts]
  (let [opts (or ?opts {})
        _ (do
            (set cached-format-num false)
            (set format-memo {})
            (set failed {})
            (warm-format-num!))
        (cfg is-fse) (config.parse-page-config content (or opts.prefix ""))
        body (strip-var-blocks content)
        has-rof (next cfg.rof-cols)
        builder (new-toggle-builder opts.seed)
        out (build-out body cfg frame builder)
        fse? (or is-fse opts.is-fse)]
    ;; FSE-only where empty wrapper shell + body sibling
    (if has-rof
        (wrap-rofbug out builder fse?)
        fse?
        (let [editor (or (make-editor-btn-html true) "")]
          (.. "<div class=\"rofbug-wrapper\">" editor "</div>\n" out))
        out)))

{:fmt fmt
 :extract-prefix extract-prefix
 :new-toggle-builder new-toggle-builder
 :next-cell-toggle! next-cell-toggle!
 :rof-cell-html rof-cell-html
 :make-editor-btn-html make-editor-btn-html
 :history-page? history-page?
 :wrap-rofbug wrap-rofbug
 :process-table process-table
 :build-out build-out
 :strip-var-blocks strip-var-blocks
 :render-page render-page
 :finalize-output finalize-output
 :expand-dollars expand-dollars}
