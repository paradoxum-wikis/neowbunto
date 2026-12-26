;; Level -> row table cache

(local {: parse-level-keys : split-attrs : scrape-number : trim : index-col}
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

(fn build-table-cache [table-ast index-col cfg]
  ;; bugged ROF values live as Header_ROF on the same entry
  ;; other columns have none since eval falls back to Header
  (let [headers table-ast.headers
        header-keys (icollect [_ header (ipairs headers)]
                      (pick-values 1 (header:gsub "%s+" "")))
        cache {}]
    (when index-col
      (let [index-key (pick-values 1 (index-col:gsub "%s+" ""))]
        (each [_ cells (ipairs table-ast.rows)]
          (let [row {}]
            (for [i 1 (math.min (length headers) (length cells))]
              (let [header (. headers i)
                    header-key (. header-keys i)
                    value (coerce-cell (. cells i))
                    n (and (. cfg.rof-cols header) (scrape-number value))]
                (set-row-field row header header-key value)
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

(fn register-cache [page-cache table-name cache prefix]
  ;; same title under Regular/PVP
  ;; bare key keeps first while rest is name|Prefix
  (let [prefix (or prefix "")
        key (if (not= prefix "")
                (.. table-name "|" prefix)
                table-name)]
    (set (. page-cache key) cache)
    (set (. page-cache (key:gsub "%s+" "")) cache)
    (when (not (. page-cache table-name))
      (set (. page-cache table-name) cache))
    (let [(stripped) (table-name:gsub "%s+" "")]
      (when (not (. page-cache stripped))
        (set (. page-cache stripped) cache)))
    page-cache))

(fn scope-page-cache [page-cache prefix]
  ;; collapse Name|tab onto bare Name for this tab
  (when page-cache
    (let [prefix (or prefix "")]
      (if (= prefix "")
          page-cache
          (let [view {}
                suffix (.. "|" prefix)
                slen (length suffix)]
            (each [k v (pairs page-cache)]
              (when (and (= (type k) :string) (not (k:find "|" 1 true)))
                (set (. view k) v)))
            (each [k v (pairs page-cache)]
              (when (and (= (type k) :string) (> (length k) slen)
                         (= (k:sub (- slen)) suffix))
                (let [base (k:sub 1 (- (length k) slen))]
                  (set (. view base) v)
                  (let [(stripped) (base:gsub "%s+" "")]
                    (when (not= stripped base)
                      (set (. view stripped) v))))))
            view)))))

(fn table-name-of [table-ast fallback-index]
  (or table-ast.title
      (and fallback-index (.. "Table" (tostring fallback-index))) "Table"))

(fn build-page-cache [tables prefixes cfg]
  ;; untitled later tab inherits first tab title at the same slot
  (let [page {}
        n-by-pfx {}
        first-titles {}]
    (var first-pfx nil)
    (each [i table-ast (ipairs tables)]
      (let [pfx (. prefixes i)
            slot (+ (or (. n-by-pfx pfx) 0) 1)
            t table-ast.title
            name (or (and t (not= t "") t)
                     (and first-pfx (not= pfx first-pfx) (. first-titles slot))
                     (table-name-of table-ast i))
            idx (index-col table-ast cfg.index)
            cache (build-table-cache table-ast idx cfg)]
        (set (. n-by-pfx pfx) slot)
        ;; "" is notes before the tabber and not a tab as "" is truthy
        (when (and (not first-pfx) (not= pfx ""))
          (set first-pfx pfx))
        (when (= pfx first-pfx)
          (set (. first-titles slot) name))
        (register-cache page name cache pfx)))
    page))

{:rof-bug rof-bug
 :build-table-cache build-table-cache
 :build-page-cache build-page-cache
 :scope-page-cache scope-page-cache}
