;; Level -> row table cache

(local {: parse-level-keys : split-attrs : scrape-number : trim}
       (require :wikitable))

(fn rof-bug [n offset]
  ;; 2019 / 2020 are fixed offset, not sure how true it is
  ;; but Mentin said so, so we'll go with that
  (if (<= n 0)
      n
      offset
      (+ n offset)
      (let [raw (* n 60)
            fr (math.floor (+ raw 0.5))
            frames (if (< (math.abs (- raw fr)) 1e-9)
                       (+ fr 1.5)
                       (+ (math.ceil raw) 1))]
        (/ (math.floor (+ (* (/ frames 60) 1000) 0.5)) 1000))))

(fn strip-html [s]
  (var t (tostring (or s "")))
  (when (t:find "<" 1 true)
    (set t (pick-values 1 (t:gsub "<ref[^>]*>.-</ref>" "")))
    (set t (pick-values 1 (t:gsub "<ref[^>]*/>" "")))
    (set t (pick-values 1 (t:gsub "<[^>]+>" ""))))
  (trim t))

(fn coerce-cell [cell]
  (or (tonumber cell) (let [text (strip-html (split-attrs cell))]
                        (or (tonumber text) text))))

(fn set-row-field [row header stripped value]
  (set (. row header) value)
  (when (not= stripped header)
    (set (. row stripped) value))
  value)

(fn level-keys [v]
  ;; 1e14 prints as 1e+14, which parse-level-keys reads as 1..14
  (if (and (= (type v) :number) (>= v 0) (< v 1e14) (= v (math.floor v)))
      [v]
      (parse-level-keys v)))

(fn build-table-cache [table-ast ?index-col cfg]
  ;; fills the same cache again after a header got its real name
  ;; bugged ROF values live as Header_ROF on the same entry
  ;; other columns have none since eval falls back to Header
  (let [headers table-ast.headers
        header-keys (icollect [_ header (ipairs headers)]
                      (and header (pick-values 1 (header:gsub "%s+" ""))))
        index-col (or ?index-col (. headers 1))
        cache (or table-ast.cache {})]
    (set table-ast.header-keys header-keys)
    (set table-ast.cache cache)
    (when index-col
      (let [index-key (pick-values 1 (index-col:gsub "%s+" ""))]
        (each [_ cells (ipairs table-ast.rows)]
          (let [row {}]
            (for [i 1 (math.min (length headers) (length cells))]
              (let [header (. headers i)
                    header-key (. header-keys i)
                    value (coerce-cell (. cells i))
                    n (and (. cfg.rof-cols header) (scrape-number value))]
                (when header
                  (set-row-field row header header-key value))
                (when n
                  (set-row-field row (.. header "_ROF") (.. header-key "_ROF")
                                 (rof-bug n cfg.rof-offset)))))
            (let [keys (level-keys (or (. row index-col) (. row index-key)))]
              ;; down to 1 as that takes row itself
              (for [i (length keys) 1 -1]
                (let [key (. keys i)
                      entry (if (= i 1) row (collect [k v (pairs row)] k v))]
                  (when (= (type key) :number)
                    (set entry.Level key))
                  (set (. cache key) entry))))))))
    cache))

(fn scopes [prefix]
  ;; PVP|Spike is in the page then PVP then PVP|Spike
  (let [out [""]]
    (each [at (: (.. prefix "|") :gmatch "()|")]
      (table.insert out (prefix:sub 1 (- at 1))))
    out))

(fn register-cache [page-cache table-name cache prefix]
  ;; same title under Regular/PVP
  ;; outer scopes keep the first one
  (each [_ scope (ipairs (scopes prefix))]
    (let [names (or (. page-cache scope) {})]
      (set (. page-cache scope) names)
      (each [_ name (ipairs [table-name
                             (pick-values 1 (table-name:gsub "%s+" ""))])]
        (when (or (= scope prefix) (not (. names name)))
          (set (. names name) cache))))))

(fn scope-page-cache [page-cache prefix]
  ;; every table by bare name while those nearest to this tab win
  (let [view {}]
    (each [_ scope (ipairs (scopes prefix))]
      (each [name cache (pairs (. page-cache scope))]
        (set (. view name) cache)))
    view))

(fn build-page-cache [tables prefixes cfg]
  ;; untitled later tab inherits first tab title at the same slot
  ;; nested tabs share the slots of their outer tab
  (let [page {"" {}}
        n-by-tab {}
        first-titles {}]
    (var first-tab nil)
    (each [i table-ast (ipairs tables)]
      (let [pfx (. prefixes i)
            tab (pfx:match "^[^|]*")
            slot (+ (or (. n-by-tab tab) 0) 1)
            name (or table-ast.title
                     (and first-tab (not= tab first-tab) (. first-titles slot))
                     (.. "Table" i))
            idx (. table-ast.index (pick-values 1 (name:gsub "%s+" "")))
            cache (build-table-cache table-ast idx cfg)]
        (set table-ast.index-col idx)
        (set (. n-by-tab tab) slot)
        ;; "" is notes before the tabber and not a tab as "" is truthy
        (when (and (not first-tab) (not= tab ""))
          (set first-tab tab))
        (when (= tab first-tab)
          (set (. first-titles slot) name))
        (register-cache page name cache pfx)))
    page))

{:rof-bug rof-bug
 :build-table-cache build-table-cache
 :build-page-cache build-page-cache
 :scope-page-cache scope-page-cache}
