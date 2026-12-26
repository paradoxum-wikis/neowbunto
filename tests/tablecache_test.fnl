;; table cache build + cache-get

(local {: suite
        : assert-eq
        : assert-near
        : assert-true
        : make-ctx
        : parse-with-env
        : parse-tables} (require :test_util))

(local {: parse-table} (require :wikitable))
(local {: build-table-cache : build-page-cache : rof-bug : scope-page-cache}
       (require :tablecache))

(local {: eval-node : cache-get} (require :eval))
(local {: parse-page-config} (require :config))

(local electroshocker-table "{| class=\"wikitable stats-table\"
! Level !! Total Price !! Damage !! Firerate !! Range !! Chain Range !! Max Hits !! Shock Time !! Defense Drop !! DPS !! Max DPS !! Cost Efficiency
|-
| 0 || 375 || 2 || 0.75 || 11 || 7 || 1 || 0.05 || 5% || $DPS$ || $MDPS$ || $CE$
|-
| 1 || 575 || 3 || 0.75 || 12.5 || 7 || 1 || 0.05 || 5% || $DPS$ || $MDPS$ || $CE$
|-
| 2 || 1275 || 6 || 0.65 || 12.5 || 7 || 1 || 0.08 || 10% || $DPS$ || $MDPS$ || $CE$
|}")

(local harvester-page "<var>
$DPS$ = Damage / Firerate
$TDPS$ = Thorns Damage / Thorns Tick
$TP$ = $FNC-TOTALPRICE$
$FNC-COST$ = 2000; 625; 1500
$FNC-ROFBUG$ = Firerate
</var>
{| class=\"wikitable stats-table\"
! colspan=\"4\" |Harvester Stats
|-
! Level !! Damage !! Firerate !! DPS
|-
| 0 || 20 || 1.4 || $DPS$
|-
| 1 || 20 || 1.2 || $DPS$
|}
{| class=\"wikitable stats-table\"
! colspan=\"5\" |Thorns Stats
|-
! Level !! Thorns Damage !! Thorns Tick !! Thorns DPS || Extra
|-
| 0 || 2 || 0.25 || $TDPS$ || x
|-
| 1 || 4 || 0.25 || $TDPS$ || y
|}")

(fn page-cache-of [tables prefixes cfg]
  (each [_ t (ipairs tables)]
    (set t.index {}))
  (build-page-cache tables prefixes cfg))

(fn run []
  (suite "rof-bug modern and offset modes")
  (assert-eq (rof-bug 0 nil) 0 "zero")
  (assert-eq (rof-bug -1 nil) -1 "neg")
  (assert-eq (rof-bug 1 0.05) 1.05 "2019 offset")
  (assert-eq (rof-bug 1 0.03) 1.03 "2020 offset")
  (assert-true (> (rof-bug 0.75 nil) 0.75) "modern rounds firerate up-ish")
  (suite "build-table-cache numeric cells (default resolver)")
  (let [ast (parse-table electroshocker-table)
        cache (build-table-cache ast "Level" {:rof-cols {}})]
    (assert-eq (. (cache-get cache 0 "") "Damage") 2 "L0 damage")
    (assert-eq (. (cache-get cache 0 "") "Firerate") 0.75 "L0 firerate")
    (assert-eq (. (cache-get cache 0 "") "Level") 0 "Level field")
    (assert-eq (. (cache-get cache 1 "") "Damage") 3 "L1 damage")
    (assert-eq (. (cache-get cache 2 "") "Total Price") 1275 "L2 TP number")
    (assert-eq (. (cache-get cache 0 "") "DPS") "$DPS$"
               "unresolved formula kept")
    (assert-eq (. (cache-get cache 0 "") "TotalPrice") 375 "stripped key"))
  (suite "cache-get branch key form")
  (let [ast (parse-table "{|\n! Level !! DPS\n|-\n| 2A || 99\n|-\n| 2 || 1\n|}")
        cache (build-table-cache ast "Level" {:rof-cols {}})]
    (assert-eq (. cache "2A" "DPS") 99 "branch key")
    (assert-eq (. (cache-get cache 2 "A") "DPS") 99 "cache-get level+branch")
    (assert-eq (. (cache-get cache 2 "") "DPS") 1 "trunk level 2"))
  (suite "range index expands to multiple keys")
  (let [ast (parse-table "{|\n! Level !! Damage\n|-\n| 1-3 || 9\n|}")
        cache (build-table-cache ast "Level" {:rof-cols {}})]
    (assert-eq (. cache 1 "Damage") 9 "key 1")
    (assert-eq (. cache 2 "Damage") 9 "key 2")
    (assert-eq (. cache 3 "Damage") 9 "key 3"))
  (suite "ROF cols store Header_ROF")
  (let [ast (parse-table electroshocker-table)
        cache (build-table-cache ast "Level"
                                 {:rof-cols {"Firerate" true} :rof-offset 0.05})]
    (assert-eq (. (cache-get cache 0 "") "Firerate") 0.75 "norm firerate")
    (assert-near (. (cache-get cache 0 "") "Firerate_ROF") 0.80 1e-9
                 "rof = +0.05")
    (assert-eq (. (cache-get cache 0 "") "Damage_ROF") nil "others have none"))
  (suite "ROF col holding a $Name2$ formula is not rof-bug(2)")
  (let [ast (parse-table "{|
! Level !! Firerate
|-
| 0 || $Firerate2$
|}")
        cache (build-table-cache ast "Level"
                                 {:rof-cols {"Firerate" true} :rof-offset 0.05})]
    (assert-eq (. (cache-get cache 0 "") "Firerate_ROF") nil
               "left for the remote re-eval"))
  (suite "level range next to a branch key")
  (let [ast (parse-table "{|\n! Level !! Damage\n|-\n| 1-2/3A || 9\n|}")
        cache (build-table-cache ast "Level" {:rof-cols {}})]
    (assert-eq (. cache 1 "Level") 1 "own level")
    (assert-eq (. cache 2 "Level") 2 "own level")
    (assert-eq (. cache "3A" "Level") "1-2/3A" "branch key keeps the text"))
  (suite "build-page-cache multi-table + titles")
  (let [tables (parse-tables harvester-page)
        page (scope-page-cache (page-cache-of tables ["" ""]
                                              {:rof-cols {"Firerate" true}})
                               "")]
    (assert-true (not= (. page "Harvester Stats") nil) "harvester named")
    (assert-true (not= (. page "Thorns Stats") nil) "thorns named")
    (assert-true (not= (. page "HarvesterStats") nil) "stripped name")
    (assert-eq (. (cache-get (. page "Harvester Stats") 0 "") "Damage") 20
               "harvester L0")
    (assert-eq (. (cache-get (. page "Thorns Stats") 1 "") "Thorns Damage") 4
               "thorns L1")
    (assert-eq (. (cache-get (. page "Thorns Stats") 0 "") "Extra") "x"
               "|| header fix"))
  (suite "same title under Regular/PVP keeps both caches")
  (let [t-reg (parse-table "{| \n! colspan=\"2\" |Sentry Stats\n|-\n! Level !! Damage\n|-\n| 0 || 2\n|}")
        t-pvp (parse-table "{| \n! colspan=\"2\" |Sentry Stats\n|-\n! Level !! Damage\n|-\n| 0 || 8\n|}")
        page (page-cache-of [t-reg t-pvp] ["Regular" "PVP"] {:rof-cols {}})
        view-r (scope-page-cache page "Regular")
        view-p (scope-page-cache page "PVP")
        view0 (scope-page-cache page "")]
    (assert-eq (. (cache-get (. view0 "Sentry Stats") 0 "") "Damage") 2
               "bare name keeps first (Regular)")
    (assert-eq (. (cache-get (. view-r "Sentry Stats") 0 "") "Damage") 2
               "scope Regular")
    (assert-eq (. (cache-get (. view-p "Sentry Stats") 0 "") "Damage") 8
               "scope PVP"))
  (suite "nested tabs see the tables of their outer tab first")
  (let [table-of (fn [title n]
                   (parse-table (.. "{|\n! colspan=2 |" title
                                    "\n|-\n! Level !! Damage\n|-\n| 0 || " n
                                    "\n|}")))
        page (page-cache-of [(table-of "Spikes" 1)
                             (table-of "Mines" 2)
                             (table-of "Spikes" 3)
                             (table-of "Mines" 4)
                             (parse-table "{|\n! Level !! Damage\n|-\n| 0 || 5\n|}")]
                            ["Regular|Spike"
                             "Regular|Mine"
                             "PVP|Spike"
                             "PVP|Mine"
                             "Bar|Mine"]
                            {:rof-cols {}})
        damage (fn [prefix title]
                 (. (scope-page-cache page prefix) title 0 "Damage"))]
    (assert-eq (damage "Regular|Mine" "Spikes") 1 "Regular")
    (assert-eq (damage "PVP|Mine" "Spikes") 3 "PVP")
    (assert-eq (damage "PVP|Mine" "Mines") 4 "own")
    (assert-eq (damage "" "Spikes") 1 "page keeps the first one")
    (assert-eq (damage "Bar|Mine" "Spikes") 5
               "untitled takes the title at the same slot of the first outer tab"))
  (suite "untitled later tab inherits first tab title at the same slot")
  (let [t-a (parse-table "{| \n! colspan=\"2\" |Warden Stats\n|-\n! Level !! Swingrate\n|-\n| 4 || 0.45\n|}")
        t-b (parse-table "{| \n! Level !! Swingrate\n|-\n| 4 || 0.5\n|}")
        page (page-cache-of [t-a t-b] ["Foo" "Bar"] {:rof-cols {}})
        view-a (scope-page-cache page "Foo")
        view-b (scope-page-cache page "Bar")]
    (assert-eq (. (cache-get (. view-a "Warden Stats") 4 "") "Swingrate") 0.45
               "first tab keeps its own rows")
    (assert-eq (. (cache-get (. view-b "Warden Stats") 4 "") "Swingrate") 0.5
               "untitled later tab is still Warden Stats"))
  (suite "pre-tabber table does not steal first-tab titles")
  (let [t-notes (parse-table "{| \n! colspan=\"2\" |Notes\n|-\n! Level !! Damage\n|-\n| 0 || 1\n|}")
        t-reg (parse-table "{| \n! colspan=\"2\" |Warden Stats\n|-\n! Level !! Swingrate\n|-\n| 4 || 0.45\n|}")
        t-pvp (parse-table "{| \n! Level !! Swingrate\n|-\n| 4 || 0.5\n|}")
        page (page-cache-of [t-notes t-reg t-pvp] ["" "Regular" "PVP"]
                            {:rof-cols {}})
        view-p (scope-page-cache page "PVP")]
    (assert-eq (. (cache-get (. view-p "Notes") 0 "") "Damage") 1
               "pre-tabber table keeps its own name")
    (assert-eq (. (cache-get (. view-p "Warden Stats") 4 "") "Swingrate") 0.5
               "untitled PVP still inherits Regular"))
  (suite "build-page-cache end-to-end")
  (let [page (scope-page-cache (page-cache-of (parse-tables harvester-page)
                                              ["" ""] {:rof-cols {}})
                               "")]
    (assert-eq (. (cache-get (. page "Harvester Stats") 1 "") "Firerate") 1.2
               "from text"))
  (suite "eval dotref against built page cache")
  (let [page (page-cache-of (parse-tables "{| \n! colspan=\"2\" |Base Stats\n|-\n! Level !! Damage\n|-\n| 0 || 10\n|-\n| 1 || 15\n|}")
                            [""] {:rof-cols {}})
        ctx (make-ctx {:level 1
                       :table-cache (scope-page-cache page "")
                       :row {}})]
    (assert-eq (eval-node ctx [:dotref "Base Stats" "Damage"]) 15
               "dotref via page cache"))
  (suite "Electroshocker page: config + cache + CE via row numbers")
  (let [wiki (.. "<var>\n$CE$ = Total Price / DPS\n$DPS$ = Damage / Firerate\n$FNC-COST$ = 375; 200; 700\n</var>\n"
                 electroshocker-table)
        (cfg _) (parse-page-config wiki "")
        ast (parse-table electroshocker-table)
        cache (build-table-cache ast "Level" {:rof-cols {}})
        row (cache-get cache 0 "")
        _ (set row.DPS (/ row.Damage row.Firerate))
        env cfg.formula-env
        (ce-ast _) (parse-with-env (. env "CE") env)
        ctx (make-ctx {:config cfg :level 0 :row row})]
    (assert-near (eval-node ctx ce-ast) (/ 375 (/ 2 0.75)) 1e-9
                 "CE at L0 from cached row"))
  true)

{:run run}
