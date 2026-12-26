;; Statistics Editor entry

(local config (require :config))
(local render (require :render))
(local {: prepare-content} (require :init))
(local {: split-attrs} (require :wikitable))

(fn evaluate [text ?digits]
  (let [frame (mw.getCurrentFrame)
        content (prepare-content text)
        cfg (config.parse-page-config content "")
        warnings []
        plain []
        bugged []
        builder {:pattern (when (= ?digits 10) "%.10f")
                 :cell (fn [_ value v-rof] [value v-rof])
                 :row (fn [cells n]
                        (for [i 1 n]
                          (let [cell (. cells i)
                                [value v-rof] (if (= (type cell) :table)
                                                  cell
                                                  [(split-attrs cell)])]
                            (table.insert plain value)
                            (table.insert bugged (or v-rof value))))
                        "")}]
    (set mw.addWarning
         (fn [message name text]
           (table.insert warnings {: message : name : text})))
    (let [(page ctx tables) (render.walk-page (render.strip-var-blocks content)
                                              cfg frame builder)]
      (fn show [s ?formula-env]
        ;; only cells have a level at which a name can fail
        (if (s:find "$" 1 true)
            (let [text (if ?formula-env
                           (render.hide-failed s ?formula-env)
                           s)]
              (frame:preprocess (render.finish text ctx)))
            (frame:preprocess s)))

      (fn rows-from [cells]
        ;; cells are in page order so rows only need their lengths
        (var at 0)
        (fn [{: rows}]
          (icollect [_ row (ipairs rows)]
            (icollect [_ _ (ipairs row)]
              (do
                (set at (+ at 1))
                (show (. cells at) cfg.formula-env))))))

      ;; only for the warnings of free text
      (render.finish page ctx)
      (let [plain-rows (rows-from plain)
            bugged-rows (rows-from bugged)]
        {:tables (icollect [_ ast (ipairs tables)]
                   {:title (show (or ast.title-cell ""))
                    :headers (icollect [_ cell (ipairs ast.header-cells)]
                               (show (pick-values 1 (split-attrs cell))))
                    :rows (plain-rows ast)
                    :rof (when (next cfg.rof-cols) (bugged-rows ast))})
         :warnings warnings}))))

{: evaluate}
