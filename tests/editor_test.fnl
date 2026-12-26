;; entry of the Statistics Editor

(local {: suite : assert-eq : parse-tables} (require :test_util))
(local {: evaluate} (require :editor))
(local {: render-page} (require :render))
(local {: split-attrs} (require :wikitable))
(local {: list-towers} (require :corpus_test))

(fn joined [tables]
  ;; a value may hold || itself so compare whole rows
  (icollect [_ t (ipairs tables)]
    (icollect [_ row (ipairs t)]
      (table.concat (icollect [_ cell (ipairs row)]
                      (pick-values 1 (split-attrs cell)))
                    "||"))))

(fn wiki-rows [page side]
  (let [frame (mw.getCurrentFrame)
        toggle (.. "<span class=\"mw%-collapsible mw%-collapsed\" id=\"mw%-customcollapsible%-rofbug%-%d+%-c%d+%-off\">(.-)</span>"
                   "<span class=\"mw%-collapsible\" id=\"mw%-customcollapsible%-rofbug%-%d+%-c%d+%-on\">(.-)</span>")
        (text) (: (frame:preprocess (render-page page frame {:seed 1})) :gsub
                  toggle side)]
    (joined (icollect [_ t (ipairs (parse-tables text))]
              t.rows))))

(fn differences [page]
  (let [{: tables} (evaluate page)
        out []]
    (fn compare [side cells]
      (let [wiki (wiki-rows page side)
            editor (joined cells)]
        (when (not= (length wiki) (length editor))
          (table.insert out (.. "tables " (length wiki) " " (length editor))))
        (each [i rows (ipairs wiki)]
          (for [r 1 (math.max (length rows) (length (. editor i)))]
            (when (not= (. rows r) (. editor i r))
              (table.insert out
                            (.. side " table " i " row " r "\n  wiki   "
                                (tostring (. rows r)) "\n  editor "
                                (tostring (. editor i r)))))))))

    (compare "%1" (icollect [_ t (ipairs tables)] t.rows))
    (compare "%2" (icollect [_ t (ipairs tables)] (or t.rof t.rows)))
    (table.concat out "\n")))

(fn table-page [vars header row]
  (.. "<var>\n" vars "\n</var>\n{|\n! " header "\n|-\n| " row "\n|}"))

(fn run []
  (suite "tower cells equal the wiki with ROF off and on")
  (each [_ name (ipairs (list-towers))]
    (let [f (io.open (.. "tests/towers/" name) "r")
          page (f:read "*a")]
      (f:close)
      (assert-eq (differences page) "" name)))
  (suite "shape of a page")
  (assert-eq (evaluate "<var>
$N$ = 2
$NOTE$ = <ref>a note</ref>
$DPS$ = Damage / Firerate
$ROFBUG$ = Firerate
</var>
{|
|+ a caption
! colspan=\"4\" | [[Gun]] $N$$NOTE$
|-
! Level !! [[File:Icon.png|20px]] !! !! style=\"width:9px\" | Firerate !! Damage$NOTE$
! DPS$NOTE$
|-
| 0 || || x || style=\"color:red\" | 0.5
| 1,000 || {{Money|$DPS$}}
|}
{|
|}") {:tables [{:title "[[Gun]] 2<ref>a note</ref>"
                             :headers ["Level"
                                       "[[File:Icon.png|20px]]"
                                       ""
                                       "Firerate"
                                       "Damage<ref>a note</ref>"
                                       "DPS<ref>a note</ref>"]
                             :rows [["0" "" "x" "0.5" "1,000" "{{Money|2000}}"]]
                             :rof [["0"
                                    ""
                                    "x"
                                    "0.525"
                                    "1,000"
                                    "{{Money|1904.76}}"]]}
                            {:title "" :headers [] :rows [] :rof []}]
                   :warnings []}
             "titles and headers and rows and rof")
  (suite "entities are unescaped like on the wiki")
  (assert-eq (. (evaluate "&lt;var&gt;\n$A$ = 3\n&lt;/var&gt;\n{|\n! A\n|-\n| $A$ &amp;lt;\n|}")
                :tables 1 :rows) [["3 &lt;"]] "escaped var block")
  (suite "digits")
  (let [page (table-page "$DPS$ = Damage / Firerate\n$TWICE$ = DPS * 2\n$FAR$ = Table1.DPS * 3\n$ROFBUG$ = Firerate"
                         "Level !! Damage !! Firerate !! DPS !! Twice !! Far !! N"
                         "0 || 2 || 0.3 || $DPS$ || $TWICE$ || $FAR$ || {{#expr:1/3}}")
        cells (fn [digits] (. (evaluate page digits) :tables 1))]
    (let [{: rows : rof} (cells 2)]
      (assert-eq (table.concat (. rows 1) " " 3 6) "0.3 6.67 13.34 20" "2 off")
      (assert-eq (table.concat (. rof 1) " " 3 6) "0.325 6.15 12.3 18.46"
                 "2 on"))
    (let [{: rows : rof} (cells 10)]
      (assert-eq (table.concat (. rows 1) " " 3 6)
                 "0.3 6.6666666667 13.3333333334 20" "10 off")
      (assert-eq (table.concat (. rof 1) " " 3 6)
                 "0.325 6.1538461538 12.3076923076 18.4615384615" "10 on"))
    (assert-eq (cells nil) (cells 2) "2 is the default"))
  (suite "digits leave header names alone")
  (let [{: tables} (evaluate (table-page "$T$ = 1 / 3\n$X$ = Table1.Boost 0.33 * 2"
                                         "Level !! Boost $T$ !! X"
                                         "0 || 5 || $X$")
                             10)]
    (assert-eq (. tables 1 :headers 2) "Boost 0.33" "text")
    (assert-eq (. tables 1 :rows 1 3) "10" "Table.Col"))
  (suite "failed names stay raw on a strict page")
  (let [page (table-page "$FNC-STRICT$ =\n$DPS$ = Firerat * 2\n$FNC-COST$ = 1"
                         "Level !! Damage !! DPS$HREF$"
                         "3 || $DPS$ || {{Money|$DPS$}} $FNC-COST$ $5")
        {: tables : warnings} (evaluate (.. page "\n$FREE$"))]
    (assert-eq (. tables 1 :rows 1) ["3" "$DPS$" "{{Money|$DPS$}}  $5"] "cell")
    (assert-eq (. tables 1 :headers 3) "DPS$HREF$" "header")
    (assert-eq warnings
               [{:name "HREF"
                 :message "'''Neowbunto''': $HREF$ at level 0 in an untitled table: not defined in <var>"}
                {:name "DPS"
                 :message "'''Neowbunto''': $DPS$ at level 3 in an untitled table: unresolved identifier 'Firerat'"
                 :text false}
                {:name "FREE"
                 :message "'''Neowbunto''': $FREE$: not defined in <var>"}]
               "warnings")
    (assert-eq (evaluate "{|\n! A\n|-\n| 1\n|}")
               {:tables [{:title "" :headers ["A"] :rows [["1"]]}]
                :warnings []} "the next page starts clean"))
  (suite "warning tells text from a broken formula")
  (each [body text (pairs {"Slows (30%)" true
                           "2 Damage" true
                           "$HREF$ $HREF$ Hidden" true
                           "Damage / Firerat" false
                           "(Damage / 2" false
                           "Damage *" false
                           "Damage / 0" false
                           "{{#expr:Damage / Firerat}}" false})]
    (let [row (fn [strict]
                (. (evaluate (table-page (.. strict "$HREF$ = [[A]]\n$X$ = "
                                             body)
                                         "Level !! Damage !! X" "0 || 5 || $X$"))
                   :warnings))
          [{: name &as warning} more] (row "")]
      (assert-eq [name (or warning.text false) more] ["X" text] body)
      (assert-eq (. (row "$FNC-STRICT$ =\n") 1 :text) false
                 (.. body " on a strict page"))))
  true)

{: run : differences}
