;; structural wikitable (Harvester, Thorns || typo, Electroshocker)

(local {: suite : assert-eq : assert-true : parse-tables} (require :test_util))
(local {: parse-level-keys
        : clean-header-text
        : split-attrs
        : scrape-number
        : split-header-cells
        : split-row-cells
        : parse-table
        : find-table-spans
        : detect-branch} (require :wikitable))

(local electroshocker-table "{| class=\"wikitable stats-table\"
! Level !! Total Price !! Damage !! Firerate !! Range !! Chain Range !! Max Hits !! Shock Time !! Defense Drop !! DPS$DREF$ !! Max DPS$MREF$ !! Cost Efficiency
|-
| 0 || {{Money|$TP$}} || 2 || 0.75 || 11 || 7 || 1 || 0.05 || 5% || $DPS$ || $MDPS$ || {{Money|$CE$}}
|-
| 1 || {{Money|$TP$}} || 3 || 0.75 || 12.5 || 7 || 1 || 0.05 || 5% || $DPS$ || $MDPS$ || {{Money|$CE$}}
|-
| 5 || {{Money|$TP$}} || 200 || 2.25 || 17 || 10 || 3 || 0.3 || 25% || $DPS$ || $MDPS$ || {{Money|$CE$}}
|}")

(local harvester-table "{| class=\"wikitable stats-table\"
! colspan=\"8\" |Harvester Stats
|-
! Level !! Total Price !! Damage !! Firerate !! Range !! Projectile Speed !! DPS !! Cost Efficiency
|-
| 0 || {{Money|$TP$}} || 20 || 1.4 || 20 || 50 || $DPS$ || {{Money|$CE$}}
|-
| 1 || {{Money|$TP$}} || 20 || 1.2 || 20 || 50 || $DPS$ || {{Money|$CE$}}
|}")

;; Thorns used || before Cost Efficiency which used to merge last two cols
(local thorns-table "{| class=\"wikitable stats-table\"
! colspan=\"10\" |Thorns Stats
|-
! Level !! Total Price !! Thorns Damage !! Thorns Range !! Thorns Duration !! Thorns Slowdown !! Thorns Tick !! Total Elapsed Damage$TREF$ !! Thorns DPS$DREF$ || Cost Efficiency
|-
| 0 || {{Money|2,000}} || 2 || 12  || 8 || 20% || 0.25 || $TED$ || $TDPS$ || {{Money|$TCE$}}
|-
| 1 || {{Money|2,625}} || 4 || 12 || 8 || 20% || 0.25 || $TED$ || $TDPS$ || {{Money|$TCE$}}
|}")

(local harvester-page (.. "<var>\n$DPS$ = Damage / Firerate\n</var>\n"
                          "<div class=\"overflow-box\">\n" harvester-table
                          "\n</div>\n\n" "<div class=\"overflow-box\">\n"
                          thorns-table "\n</div>\n"))

(fn cell [t row header]
  (var value nil)
  (each [i h (ipairs t.headers)]
    (when (= h header)
      (set value (. t.rows row i))))
  value)

(fn run []
  (suite "parse-level-keys singles and ranges")
  (assert-eq (parse-level-keys "3") [3] "single")
  (assert-eq (parse-level-keys "1-3") [1 2 3] "numeric range")
  (assert-eq (parse-level-keys "1/3") [1 3] "slash list")
  (assert-eq (parse-level-keys "2A") ["2A"] "branch key")
  (assert-eq (parse-level-keys "1A-3A") ["1A" "2A" "3A"] "branch range")
  (assert-eq (parse-level-keys "1A/3B") ["1A" "3B"] "mixed slash")
  (assert-eq (parse-level-keys "  2 A  ") ["2A"] "whitespace stripped")
  (assert-eq (parse-level-keys "") [] "empty")
  (suite "clean-header-text strips refs and vars")
  (assert-eq (clean-header-text "DPS$DREF$") "DPS" "var suffix")
  (assert-eq (clean-header-text "Thorns DPS$DREF$") "Thorns DPS" "multi-word")
  (assert-eq (clean-header-text "[[Splash Damage]]") "Splash Damage" "wikilink")
  (assert-eq (clean-header-text "Foo<ref>x</ref>") "Foo" "ref")
  (assert-eq (clean-header-text "[[File:Range Buff.png|16px]]Beams") "Beams"
             "file link is chrome")
  (assert-eq (clean-header-text "[[Image:QuestsIcon.png|12px]] Name") "Name"
             "image link is chrome")
  (suite "split-header-cells treats || as !!")
  (let [cells (split-header-cells "! Level !! Damage || Cost Efficiency")]
    (assert-eq cells ["Level" "Damage" "Cost Efficiency"]
               "|| typo yields three headers"))
  (suite "Thorns header || typo does not merge last columns")
  (let [t (parse-table thorns-table)]
    (assert-eq t.title "Thorns Stats" "title")
    (assert-eq (length t.headers) 10 "10 headers including Cost Efficiency")
    (assert-eq (. t.headers 9) "Thorns DPS" "9th is Thorns DPS not merged")
    (assert-eq (. t.headers 10) "Cost Efficiency" "10th Cost Efficiency")
    (assert-eq (length t.rows) 2 "two data rows")
    (assert-eq (cell t 1 "Level") "0" "L0")
    (assert-eq (cell t 1 "Thorns Damage") "2" "by-header")
    (assert-eq (cell t 1 "Cost Efficiency") "{{Money|$TCE$}}"
               "last cell under correct header")
    (assert-eq (cell t 1 "Thorns DPS") "$TDPS$" "Thorns DPS cell"))
  (suite "Electroshocker table structure")
  (let [t (parse-table electroshocker-table)]
    (assert-eq t.title nil "no colspan title")
    (assert-eq (length t.headers) 12 "12 columns")
    (assert-eq (. t.headers 1) "Level" "Level")
    (assert-eq (. t.headers 10) "DPS" "DPS cleaned of $DREF$")
    (assert-eq (. t.headers 11) "Max DPS" "Max DPS")
    (assert-eq (length t.rows) 3 "3 rows in fixture")
    (assert-eq (cell t 1 "Damage") "2" "L0 damage")
    (assert-eq (cell t 3 "Damage") "200" "L5 damage")
    (assert-eq (cell t 1 "Firerate") "0.75" "firerate")
    (assert-true (: (cell t 1 "Total Price") :find "%$TP%$")
                 "TP var preserved raw"))
  (suite "Harvester titled table + branch map")
  (let [bmap {"Harvester Stats" "N"
              ; not a real branch letter usage
              "Thorns Stats" "T"
              "Top Path Stats" "A"}
        t (parse-table harvester-table)]
    (assert-eq t.title "Harvester Stats" "title")
    (assert-eq (detect-branch t.title bmap) "N" "branch from map")
    (assert-eq (length t.headers) 8 "8 cols")
    (assert-eq (cell t 1 "Damage") "20" "damage")
    (assert-eq (cell t 1 "DPS") "$DPS$" "formula cell raw"))
  (suite "detect-branch")
  (assert-eq (detect-branch "Top Path Stats" {"Top Path Stats" "A"}) "A"
             "exact")
  (assert-eq (detect-branch "TopPathStats"
                            {"Top Path Stats" "A" "TopPathStats" "A"})
             "A" "stripped key")
  (assert-eq (detect-branch "Nope" {"A" "A"}) "" "miss")
  (suite "tables on Harvester page")
  (let [tables (parse-tables harvester-page)]
    (assert-eq (length tables) 2 "two parsed")
    (assert-eq (. tables 1 :title) "Harvester Stats" "first title")
    (assert-eq (. tables 2 :title) "Thorns Stats" "second title")
    (assert-eq (length (. tables 2 :headers)) 10 "thorns headers fixed"))
  (suite "row-level-keys")
  (let [t (parse-table electroshocker-table)]
    (assert-eq (parse-level-keys (cell t 1 "Level")) [0] "L0 key")
    (assert-eq (parse-level-keys (cell t 3 "Level")) [5] "L5 key"))
  (let [t (parse-table "{| \n! colspan=\"2\" |Sentry Stats\n|-\n! Level !! Alt\n|-\n| 1 || 2A\n|}")]
    (assert-eq (parse-level-keys (cell t 1 "Alt")) ["2A"] "branch key"))
  (suite "split-row-cells")
  (assert-eq (split-row-cells "| 0 || 1 || $DPS$") ["0" "1" "$DPS$"]
             "three cells")
  (suite "range level keys on a row")
  (let [t (parse-table "{|\n! Level !! Damage\n|-\n| 1-3 || 9\n|}")]
    (assert-eq (parse-level-keys (cell t 1 "Level")) [1 2 3] "1-3 expands"))
  (suite "split-attrs")
  (assert-eq (split-attrs "style=\"width:50px\" | 7") "7" "style")
  (assert-eq (split-attrs "rowspan=2|$DPS$") "$DPS$" "unquoted")
  (assert-eq (split-attrs "7") "7" "plain")
  (assert-eq (split-attrs "{{Money|a=7}}") "{{Money|a=7}}" "template arg")
  (assert-eq (split-attrs "[[File:A.png|link=B]] 7") "[[File:A.png|link=B]] 7"
             "file link")
  (let [t (parse-table "{|\n! Level !! style=\"width:50px\" | Damage\n|}")]
    (assert-eq t.headers ["Level" "Damage"] "header attrs"))
  (suite "blank header keeps its slot")
  (let [t (parse-table "{|\n! Level !! [[File:A.png|20px]] !! !! Wow! !! Damage\n|}")]
    (assert-eq t.headers ["Level" false false "Wow!" "Damage"]
               "image and empty"))
  (let [t (parse-table "{|\n! colspan=\"2\" | [[File:A.png]]\n|}")]
    (assert-true (not t.title) "title of only an image is no name"))
  (suite "scrape-number")
  (each [text n (pairs {"5" 5
                        "-5%" -5
                        "{{Money|7,500}}" 7500
                        "{{Red|-1,000.5}}" -1000.5
                        "N-5" 5
                        "1-3" 1
                        "$DPS2$ 4s" 4})]
    (assert-eq (scrape-number text) n text))
  (assert-eq (scrape-number "$DPS2$") nil "formula name")
  (assert-eq (scrape-number "None") nil "text")
  (suite "|}} closes a template and not the table")
  (let [tbl "{|\n! Level !! A\n|-\n| 0 || {{Foo|}}\n|-\n| 1 || {{{1|}}}\n|-\n| 2 || {{Foo\n|a=1\n|}}\n|}"]
    (assert-eq (icollect [_ span (ipairs (find-table-spans (.. "a " tbl
                                                               " b {|\n| 3\n|} c")))]
                 span.text) [tbl "{|\n| 3\n|}"]
               "both tables whole"))
  true)

{:run run}
