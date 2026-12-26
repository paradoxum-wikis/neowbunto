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

;; $VAR$ names that warned on this page
(var failed {})

(fn warn! [name reason ctx ?text]
  ;; only shows above edit preview
  ;; bad formula fails on every row
  ;; so its first error is enough
  (when (not (. failed name))
    (set (. failed name) true)
    (let [place (if ctx.where (.. " at level " ctx.level ctx.where) "")]
      (mw.addWarning (.. "'''Neowbunto''': "
                         (mw.text.nowiki (.. "$" name "$" place ": " reason)))
                     ;; only the Statistics Editor reads these
                     name ?text))))

(local content-lang (mw.language.getContentLanguage))
(local format-memo {})

(fn strip-zeros [raw]
  (if (= (byte raw -1) 48)
      (pick-values 1 (raw:gsub "%.?0+$" ""))
      raw))

(fn fmt [n ?pattern]
  ;; formatNum is a PHP bridge
  ;; so once per distinct number
  (let [raw (: (or ?pattern "%.2f") :format n)]
    (when (not (. format-memo raw))
      (set (. format-memo raw)
           (content-lang:formatNum (tonumber (strip-zeros raw)))))
    (. format-memo raw)))

(fn next-tab! [text tabs]
  ;; {{Tabber}} is the outer tab and <tabber> the inner one
  ;; since MediaWiki ends <tabber> at the first </tabber>
  (each [at (text:gmatch "()[|<{]")]
    (let [inner (or (text:match "^|%-|([^=]*)=" at)
                    (text:match "^<tabber[^>]*>([^|=]*)=" at)
                    (text:match "^</tabber(%s*)>" at))
          outer (or (text:match "^{{%s*[Tt]abber(%s*)|" at)
                    (and tabs.outer (text:match "^|([^|=<{\n]+)\n%s*|" at)))]
      (when (or inner outer)
        (set tabs.inner (or inner "")))
      (when outer
        (set tabs.outer outer))))
  (let [(outer) (: (or tabs.outer "") :gsub "[^%a%d]+" "")
        (inner) (tabs.inner:gsub "[^%a%d]+" "")]
    (: (.. outer "|" inner) :match "^|?(.-)|?$")))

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

(fn toggle-cell [builder value v-rof attrs]
  ;; attrs only work outside of spans
  (.. (or attrs "") (rof-cell-html (next-cell-toggle! builder) value v-rof)))

(fn history-page? []
  ;; never show .open-se on /History
  ;; not until I add historical data support for SE, at least
  (let [title (mw.title.getCurrentTitle)]
    (title.text:find "/History" 1 true)))

(fn make-editor-btn-html [is-fse]
  (when (and is-fse (not (history-page?)))
    (let [title (mw.title.getCurrentTitle)]
      ;; see [[MediaWiki:Shared.css]] for class
      (.. "<div class=\"wds-button open-se\">" "[https://se.tds.wiki/tower/"
          (mw.uri.encode title.text "PATH") " Open in Statistics Editor]"
          "</div>"))))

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
              (reason) (msg:gsub "^%l+: " "")
              body (. ctx.formula-env name)
              ;; variables are macros so a failed one still pastes its text
              ;; but lists and #expr hold none
              paste? (and body (not (. ctx.vars "$FNC-STRICT$"))
                          (not (body:find ";" 1 true))
                          (not (parser.mw-expr-body? body)))
              ;; only what parsed is cached
              text? (and paste? (= (. ctx.parse-cache name) nil)
                         (or (msg:find "^lexer: ")
                             (msg:find "^parser: unexpected token")
                             (msg:find "^parser: empty formula"))
                         true)]
          ;; no row to calculate from so $BG$ = rgba(0, 0, 0) is just text
          (when (not (and paste? (= (next ctx.row) nil)))
            (warn! name reason ctx text?))
          (when paste? body)))))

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
            (and r (fmt r xd-ctx.pattern))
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

(fn hide-name [name]
  (when (. failed name)
    (.. "\1" name "\1")))

(fn hide-failed [text formula-env]
  ;; finalize-output would retry $NAME$ at level 0
  ;; so finish turns \1 back into $ after it
  (if (next failed)
      (gsub-dollars text formula-env hide-name)
      text))

(fn join-row [cells n formula-env]
  (let [row (hide-failed (table.concat cells "||" 1 n) formula-env)]
    ;; glued |- |+ |} are row / caption / end instead of cell
    (.. (if (row:find "^[-+}]") "| " "|") row)))

(fn new-toggle-builder [?seed]
  (when ?seed
    (math.randomseed ?seed))
  (when (and (not ?seed) os os.clock)
    (math.randomseed (math.floor (* (os.clock) 777777777))))
  {:id (.. "rofbug-" (tostring (math.random 100000 999999)))
   :classes []
   :cell-count 0
   :cell toggle-cell
   :row join-row})

(fn coerce-row-value [v]
  (or (wikitable.scrape-number v) v))

(fn tab-ctx [cfg prefix parse-cache frame page-cache]
  ;; everything that eval reads
  ;; SCHEMA once per tab
  (let [vars cfg.vars]
    {:row {}
     :level 0
     :branch ""
     :ident-stack {}
     :series {}
     :vars vars
     :prefix prefix
     :formula-env cfg.formula-env
     :parse-cache parse-cache
     :frame frame
     ;; tab-scope cache so same title e.g. Regular/PVP do not collide
     :table-cache (tablecache.scope-page-cache page-cache prefix)
     :branch-map (config.build-branch-map vars prefix)
     :schema (config.parse-schema (. vars
                                     (config.get-var-key vars prefix "FNC-"
                                                         "SCHEMA")))}))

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

(fn enter-table! [ctx parsed row]
  ;; no Level column means level 0 like free text
  (set ctx.level 0)
  (set ctx.row row)
  (set ctx.branch (wikitable.detect-branch parsed.title ctx.branch-map))
  (set ctx.where (if parsed.title
                     (.. " in \"" parsed.title "\"")
                     " in an untitled table")))

(fn name-headers! [parsed ctx cfg]
  ;; $B1$x Boost may read other tables so their cache comes first
  (var renamed false)
  (each [i cell (ipairs parsed.header-cells)]
    (when (find cell "$" 1 true)
      (let [h (wikitable.clean-header-text (expand-dollars cell ctx))]
        (when (not= h (. parsed.headers i))
          (set (. parsed.headers i) h)
          (set renamed true)))))
  (when renamed
    (tablecache.build-table-cache parsed parsed.index-col cfg)))

(fn process-table [tbl parsed ctx-n ctx-r cfg builder rc-names]
  ;; ctx-r reads ROF bugged values
  ;; and is nil without ROFBUG
  (let [{: headers : header-keys : line-cells} parsed
        out []
        recursion {}
        formula-env ctx-n.formula-env
        rof-cols cfg.rof-cols
        ;; write here since line-cells are shared with page cache
        outc []
        row-rof (and ctx-r {})
        has-rc (next rc-names)
        row-norm {}]
    (enter-table! ctx-n parsed row-norm)
    (set ctx-n.pattern builder.pattern)
    (when ctx-r
      (enter-table! ctx-r parsed row-rof)
      (set ctx-r.pattern builder.pattern))
    (var level -1)
    (var col-idx 1)
    ;; lines must be classified exactly like parse-table or li drifts
    (var li 0)
    (var rc? false)

    (fn take-rc [name]
      (when (. rc-names name)
        (set rc? true)
        ""))

    (each [line (each-line tbl)]
      ;; split-row-cells trims the cells
      (let [t (if (. ws-byte (byte line 1)) (trim line) line)
            (b b2) (byte t 1 2)]
        (if (and (= b 124) (= b2 45))
            (do
              (set col-idx 1)
              (clear-row! row-norm)
              (when ctx-r
                (clear-row! row-rof))
              (when (>= level 0)
                (set row-norm.Level level)
                (when ctx-r
                  (set row-rof.Level level)))
              (table.insert out line))
            (and (= b 124) (not= b2 125) (not= b2 43))
            (do
              (set li (+ li 1))
              (local cells (. line-cells li))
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
                    ;; 3-5 is 3 and 2A is 2
                    ;; blank is previous + 1
                    (let [[key] (wikitable.parse-level-keys (wikitable.split-attrs cell))]
                      (set level
                           (or (tonumber key)
                               (and key (tonumber (key:match "^%d+")))
                               (+ level 1))))
                    (set row-norm.Level level)
                    (set ctx-n.level level)
                    (when ctx-r
                      (set row-rof.Level level)
                      (set ctx-r.level level)))
                  (var v-norm cell)
                  (var v-rof cell)
                  ;; half of all cells are plain numbers
                  ;; and have nothing to expand
                  (var num (tonumber cell))
                  (when (not num)
                    ;; dual expand only with ROF as formulas may read things like Firerate_ROF
                    (when (find cell "$" 1 true)
                      (set v-norm (expand-dollars cell ctx-n))
                      (when ctx-r
                        (set v-rof (expand-dollars cell ctx-r))))
                    (when (find v-norm "{{#expr:" 1 true)
                      (set v-norm (eval.expand-inline-expr v-norm ctx-n)))
                    (when (and ctx-r (find v-rof "{{#expr:" 1 true))
                      (set v-rof (eval.expand-inline-expr v-rof ctx-r)))
                    (set num (tonumber v-norm)))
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
                      (set v-rof (fmt rv "%.3f"))))
                  (if (and ctx-r (not= value v-rof))
                      (set (. outc ci) (builder:cell value v-rof attrs))
                      (set (. outc ci) v-norm))
                  (set col-idx (+ col-idx 1))))
              (table.insert out (builder.row outc (length cells) formula-env)))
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

(fn finish [text ctx]
  (let [out (finalize-output text ctx)]
    (if (next failed)
        (pick-values 1 (out:gsub "\1" "$"))
        out)))

(fn walk-page [content cfg frame builder]
  (set failed {})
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
    (local tabs {:inner ""})
    (each [_ span (ipairs spans)]
      (let [pre (content:sub cursor (- span.start 1))
            prefix (next-tab! pre tabs)
            ast (wikitable.parse-table span.text)]
        (set ast.index (config.index-overrides cfg.vars prefix))
        (table.insert pres pre)
        (table.insert parsed ast)
        (table.insert prefixes prefix)
        (set cursor (+ span.stop 1))))
    (let [parse-cache {}
          page-cache (tablecache.build-page-cache parsed prefixes cfg)
          tabs {}]
      (each [i ast (ipairs parsed)]
        (let [prefix (. prefixes i)]
          (when (not (. tabs prefix))
            (let [ctx-n (tab-ctx cfg prefix parse-cache frame page-cache)
                  ctx-r (when (next cfg.rof-cols)
                          (collect [k v (pairs ctx-n)] k v))]
              (when ctx-r
                (set ctx-r.rof? true))
              (set (. tabs prefix) [ctx-n ctx-r])))
          (let [[ctx] (. tabs prefix)]
            (enter-table! ctx ast ctx.row)
            (name-headers! ast ctx cfg))))
      (each [i span (ipairs spans)]
        ;; free text kept raw until finalize-output (needs ref counts)
        (table.insert result (. pres i))
        (let [[ctx-n ctx-r] (. tabs (. prefixes i))]
          (table.insert result
                        (process-table span.text (. parsed i) ctx-n ctx-r cfg
                                       builder rc-names))))
      (table.insert result (content:sub cursor))
      (values (table.concat result)
              (tab-ctx cfg cfg.prefix parse-cache frame page-cache) parsed))))

(fn build-out [content cfg frame builder]
  (let [(text ctx) (walk-page content cfg frame builder)]
    (trim (finish text ctx))))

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
 :new-toggle-builder new-toggle-builder
 :next-cell-toggle! next-cell-toggle!
 :rof-cell-html rof-cell-html
 :make-editor-btn-html make-editor-btn-html
 :wrap-rofbug wrap-rofbug
 :hide-failed hide-failed
 :finish finish
 :walk-page walk-page
 :build-out build-out
 :strip-var-blocks strip-var-blocks
 :render-page render-page}
