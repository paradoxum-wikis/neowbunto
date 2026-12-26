;; ROF chrome, refs, nested $DPSREF$ footnotes

(local {: suite : assert-eq : assert-true} (require :test_util))
(local {: new-toggle-builder
        : next-cell-toggle!
        : rof-cell-html
        : make-editor-btn-html
        : wrap-rofbug
        : build-out
        : strip-var-blocks
        : render-page
        : fmt} (require :render))

(local {: parse-page-config} (require :config))
(local {: parse-table} (require :wikitable))

(fn first-leftover-var [s]
  ;; catches $DPSGUN$ still sitting in footnotes
  (s:match "%$([A-Za-z][%w%-]*)%$"))

(fn assert-no-leftover-vars [out label]
  (let [name (first-leftover-var out)]
    (assert-true (= name nil)
                 (.. (or label "no leftover $VAR$")
                     (if name (.. " (found $" name "$)") "")))))

(fn run []
  (suite "fmt strips trailing zeros")
  (assert-eq (fmt 1.5) "1.5" "1.5")
  (assert-eq (fmt 2) "2" "2")
  (assert-eq (fmt 0.125 "%.3f") "0.125" "3 digits")
  (suite "toggle builder allocates cell ids and classes")
  (let [b (new-toggle-builder 42)
        id1 (next-cell-toggle! b)
        id2 (next-cell-toggle! b)]
    (assert-true (b.id:find "^rofbug%-") "id prefix")
    (assert-eq id1 (.. b.id "-c0") "first cell")
    (assert-eq id2 (.. b.id "-c1") "second cell")
    (assert-eq (length b.classes) 4 "two pairs of classes")
    (assert-true (: (. b.classes 1) :find "mw-customtoggle-" 1 true)
                 "customtoggle class"))
  (suite "rof-cell-html collapsible pair (off collapsed by default)")
  (let [html (rof-cell-html "rofbug-1-c0" "0.75" "0.8")]
    (assert-true (html:find "mw-collapsible mw-collapsed" 1 true)
                 "collapsed off")
    (assert-true (html:find "id=\"mw-customcollapsible-rofbug-1-c0-off\"" 1
                            true) "off id")
    (assert-true (html:find "id=\"mw-customcollapsible-rofbug-1-c0-on\"" 1 true)
                 "on id")
    (assert-true (html:find ">0.75<" 1 true) "norm value")
    (assert-true (html:find ">0.8<" 1 true) "rof value")
    ;; off span collapsed = normal firerate when ROF off
    (assert-true (html:find "class=\"mw-collapsible mw-collapsed\" id=\"mw-customcollapsible-rofbug-1-c0-off\""
                            1 true)
                 "off is collapsed by default"))
  (suite "wrap-rofbug button structure for wiki CSS")
  (let [b (new-toggle-builder 1)
        _ (next-cell-toggle! b)
        html (wrap-rofbug "| table |" b false)]
    (assert-true (html:find "class=\"rofbug-wrapper\"" 1 true) "wrapper")
    ;; ROF is .wds-button not .open-se
    (assert-true (html:find "class=\"wds-button " 1 true) "wds-button")
    (assert-true (not (html:find "wds-button open-se" 1 true))
                 "no open-se without FSE")
    (assert-true (html:find "Disable Rate of Fire Bug" 1 true) "disable label")
    (assert-true (html:find "Enable Rate of Fire Bug" 1 true) "enable label")
    (assert-true (html:find "mw-collapsed" 1 true) "enable starts collapsed")
    (assert-true (html:find "mw-customtoggle-" 1 true) "label toggles")
    (assert-true (html:find (.. "mw-customtoggle-" b.id "-c0-off") 1 true)
                 "cell toggle on button")
    (assert-true (html:find ">\n| table |\n<" 1 true) "table body"))
  (suite "wrap-rofbug with FSE adds .wds-button.open-se sibling")
  (let [b (new-toggle-builder 2)
        html (wrap-rofbug "X" b true)]
    (assert-true (html:find "class=\"wds-button open-se\"" 1 true)
                 "open-se sibling after ROF btn")
    (assert-true (html:find "Open in Statistics Editor" 1 true) "editor label")
    (assert-true (html:find "se.tds.wiki/tower/" 1 true) "editor url")
    (let [i-btn (html:find "class=\"wds-button " 1 true)
          i-se (html:find "class=\"wds-button open-se\"" 1 true)]
      (assert-true (and i-btn i-se (< i-btn i-se)) "ROF button before open-se")))
  (suite "FSE-only: wrapper is button-only, content is sibling")
  (let [out (render-page "<var>\n$FSE-CATEGORY$ = X\n$FNC-COST$ = 1\n</var>\nBODY"
                         nil {})]
    (assert-true (out:find "rofbug-wrapper" 1 true) "has wrapper")
    (assert-true (out:find "open-se" 1 true) "has open-se")
    ;; wrapper then BODY sibling not wrapping BODY
    (assert-true (out:find "</div>\nBODY" 1 true) "BODY after closed wrapper"))
  (suite "/History never gets Open in Statistics Editor (FSE or not)")
  (let [title mw.title.getCurrentTitle
        _ (set mw.title.getCurrentTitle (fn [] {:text "Juggernaut/History"}))
        out (render-page "<var>\n$FSE-CATEGORY$ = X\n$FNC-COST$ = 1\n</var>\nBODY"
                         nil {})]
    (set mw.title.getCurrentTitle title)
    (assert-true (not (out:find "open-se" 1 true)) "no open-se")
    (assert-true (not (out:find "Open in Statistics Editor" 1 true))
                 "no editor label")
    ;; empty wrapper shell still present
    ;; BODY is sibling
    (assert-true (out:find "<div class=\"rofbug-wrapper\"></div>" 1 true)
                 "empty wrapper shell")
    (assert-true (out:find "</div>\nBODY" 1 true) "BODY sibling"))
  (suite "make-editor-btn-html alone")
  (assert-eq (make-editor-btn-html false) nil "no fse")
  (assert-true (: (make-editor-btn-html true) :find "open-se" 1 true) "fse")
  (suite "process-table ROF collapsible on Firerate column")
  (let [wiki "<var>
$FNC-ROFBUG$ = Firerate
$FNC-COST$ = 100
</var>
{| class=\"wikitable\"
! Level !! Firerate !! Damage
|-
| 0 || 0.75 || 2
|-
| 1 || 0.65 || 3
|}"
        (cfg _) (parse-page-config wiki "")
        body (strip-var-blocks wiki)
        builder (new-toggle-builder 99)
        out (build-out body cfg (mw._makeFrame) builder)]
    (assert-true (out:find "mw-customcollapsible-" 1 true) "has collapsibles")
    (assert-true (out:find "0.75" 1 true) "norm firerate present")
    (assert-true (> builder.cell-count 0) "cells toggled")
    (assert-true (out:find "||2" 1 true) "damage raw-ish"))
  (suite "render-page wraps when ROFBUG present")
  (let [wiki "<var>
$FNC-ROFBUG$ = Firerate
$FNC-COST$ = 375
$DPS$ = Damage / Firerate
</var>
{| class=\"wikitable\"
! Level !! Firerate !! Damage !! DPS
|-
| 0 || 0.75 || 2 || $DPS$
|}"
        html (render-page wiki (mw._makeFrame) {:seed 7})]
    (assert-true (html:find "rofbug-wrapper" 1 true) "wrapper")
    (assert-true (html:find "wds-button" 1 true) "button")
    (assert-true (html:find "Disable Rate of Fire Bug" 1 true) "label")
    (assert-true (html:find "mw-collapsible" 1 true)
                 "cell or label collapsible"))
  (suite "render-page without ROF is plain tables")
  (let [wiki "<var>
$FNC-COST$ = 1
$DPS$ = Damage / Firerate
</var>
{| class=\"wikitable\"
! Level !! Damage !! Firerate !! DPS
|-
| 0 || 20 || 1.4 || $DPS$
|}"
        out (render-page wiki (mw._makeFrame) {:seed 1})]
    (assert-true (not (out:find "rofbug-wrapper" 1 true)) "no wrapper")
    (assert-true (out:find "20" 1 true) "damage")
    (assert-true (or (out:find "14.29" 1 true) (out:find "14.285" 1 true)
                     (out:find "14.2" 1 true)) "DPS expanded"))
  (suite "free-text $VAR$ outside tables (HelpNeowtext EQ)")
  (let [wiki "<var>
$EQ$ = 5 + 5 - 2**5
</var>
5 + 5 - 2^5 is $EQ$!"
        out (render-page wiki nil {})]
    (assert-true (out:find "is -22!" 1 true) "EQ expanded in prose")
    (assert-true (not (out:find "%$EQ%$")) "no raw $EQ$"))
  (suite "free-text alias to plain text resolves")
  (let [wiki "<var>
$Hello$ = World
$Alias$ = $Hello$
</var>
Hey there, $Alias$!"
        out (render-page wiki nil {})]
    (assert-true (out:find "Hey there, World!" 1 true) "alias -> World")
    (assert-no-leftover-vars out "text alias"))
  (suite "table-cell alias to plain text resolves")
  (let [wiki "<var>
$Hello$ = World
$Alias$ = $Hello$
$FNC-COST$ = 1
</var>
{| class=\"wikitable\"
! Level !! Col
|-
| 0 || $Alias$
|}"
        out (render-page wiki nil {})]
    (assert-true (out:find "||World" 1 true) "cell alias -> World")
    (assert-no-leftover-vars out "table text alias"))
  (suite "bare VAR in $DPS$ = 1 + VAR is not $VAR$")
  (let [wiki "<var>
$VAR$ = 1
$DPS$ = 1 + VAR
</var>
$DPS$"
        out (render-page wiki nil {})]
    (assert-eq out "1 + VAR" "shows what it holds"))
  (suite "$DPS$ = 1 + $VAR$ still expands")
  (let [wiki "<var>
$VAR$ = 1
$DPS$ = 1 + $VAR$
</var>
$DPS$"
        out (render-page wiki nil {})]
    (assert-true (out:find "2" 1 true) "1 + $VAR$ -> 2")
    (assert-no-leftover-vars out "dollar paste"))
  (suite "lone VAR is display text, not $VAR$")
  (let [wiki "<var>
$VAR$ = 1
$FOO$ = VAR
</var>
$FOO$"
        out (render-page wiki nil {})]
    (assert-true (out:find "VAR" 1 true) "soft-ident stays VAR")
    (assert-true (not (out:match "^%s*1%s*$")) "not 1")
    (assert-no-leftover-vars out "soft-ident VAR"))
  (suite "bare single-ident formula still resolves column first")
  (let [wiki "<var>
$Alias$ = Damage
$FNC-COST$ = 1
</var>
{| class=\"wikitable\"
! Level !! Damage
|-
| 0 || 20
|-
| 1 || 30 || $Alias$
|}"
        out (render-page wiki nil {})]
    (assert-true (out:find "||30" 1 true) "column wins over text")
    (assert-no-leftover-vars out "column ident"))
  (suite "ref dedup: first full, later self-closing")
  (let [wiki "<var>
$DREF$ = <ref name=\"dpsnote\">Assumes one enemy.</ref>
$FNC-COST$ = 1
</var>
Text $DREF$ and again $DREF$."
        out (render-page wiki nil {})]
    (assert-true (out:find "<ref name=\"dpsnote\">Assumes one enemy.</ref>" 1
                           true) "first defining ref")
    (assert-true (out:find "<ref name=\"dpsnote\"/>" 1 true)
                 "second self-closing")
    (assert-true (not (out:find "%$DREF%$")) "no raw token left"))
  (suite "nested $VAR$ inside $DPSREF$ fully evaluates (not tokens/formula text)")
  (let [wiki "<var>
$DPS$ = $DPSGUN$ + $DPSPOISON$
$DPSGUN$ = (Damage * Burst Count) / (Cooldown + (Firerate * Burst Count))
$DPSPOISON$ = (Poison Damage / Tick)
$DPSREF$ = <ref>$DPSGUN$ Gun DPS + $DPSPOISON$ Poison DPS</ref>
$FNC-COST$ = 525; 200; 800
</var>
{| class=\"wikitable\"
! Level !! Damage !! Poison Damage !! Burst Count !! Firerate !! Tick !! Cooldown !! DPS
|-
| 0 || 1 || 1 || 4 || 0.12 || 1 || 1.2 || $DPS$$DPSREF$
|-
| 1 || 1 || 1 || 4 || 0.12 || 1 || 0.6 || $DPS$$DPSREF$
|}"
        out (render-page wiki (mw._makeFrame) {:seed 3})
        has-num-ref (or (out:find "2.38 Gun DPS + 1 Poison DPS" 1 true)
                        (out:find "2.381 Gun DPS + 1 Poison DPS" 1 true))
        has-l1 (or (out:find "3.7 Gun DPS + 1 Poison DPS" 1 true)
                   (out:find "3.70 Gun DPS + 1 Poison DPS" 1 true))]
    (assert-no-leftover-vars out "nested DPSREF")
    (assert-true (not (out:find "(Damage" 1 true)) "no bare Damage in output")
    (assert-true (not (out:find "(1 * 4)" 1 true)) "no formula-text footprint")
    (assert-true has-num-ref "L0 footnote fully numeric")
    (assert-true has-l1 "L1 footnote fully numeric")
    (assert-true (or (out:find "||3.38" 1 true) (out:find "3.38" 1 true))
                 "L0 total DPS ≈ 3.38"))
  ;; inline ref path not only the $DPSREF$ recurse path
  (suite "inline <ref>$DPSGUN$...</ref> fully evaluates (source4 first era)")
  (let [wiki "<var>
$DPS$ = $DPSGUN$ + $DPSPOISON$
$DPSGUN$ = (Damage * Burst Count) / (Cooldown + (Firerate * Burst Count))
$DPSPOISON$ = (Poison Damage / Tick)
$FNC-COST$ = 525
</var>
{| class=\"wikitable\"
! Level !! Damage !! Poison Damage !! Burst Count !! Firerate !! Tick !! Cooldown !! DPS
|-
| 0 || 1 || 1 || 4 || 0.12 || 1 || 1.2 || $DPS$<ref>$DPSGUN$ Gun DPS + $DPSPOISON$ Poison DPS</ref>
|}"
        out (render-page wiki (mw._makeFrame) {:seed 5})
        has-ref (or (out:find "2.38 Gun DPS + 1 Poison DPS" 1 true)
                    (out:find "2.381 Gun DPS + 1 Poison DPS" 1 true))]
    (assert-no-leftover-vars out "inline ref")
    (assert-true (out:find "<ref>" 1 true) "ref tag kept")
    (assert-true has-ref "inline footnote fully numeric")
    (assert-true (or (out:find "3.38" 1 true) (out:find "||3.38" 1 true))
                 "total DPS numeric"))
  ;; ROF dual path: 0.1 vs 0.125 firerate both fully numeric footnotes
  (suite "ROF + nested $DPSREF$ expands both collapsible footnote numbers")
  (let [wiki "<var>
$FNC-ROFBUG$ = Firerate
$DPS$ = $DPSGUN$ + $DPSPOISON$
$DPSGUN$ = (Damage * Burst Count) / (Cooldown + (Firerate * Burst Count))
$DPSPOISON$ = (Poison Damage / Tick)
$DPSREF$ = <ref>$DPSGUN$ Gun DPS + $DPSPOISON$ Poison DPS</ref>
$FNC-COST$ = 525; 200
</var>
{| class=\"wikitable\"
! Level !! Damage !! Poison Damage !! Burst Count !! Firerate !! Tick !! Cooldown !! DPS
|-
| 0 || 1 || 1 || 4 || 0.1 || 1 || 1.2 || $DPS$$DPSREF$
|}"
        out (render-page wiki (mw._makeFrame) {:seed 11})
        has-norm (out:find "2.5 Gun DPS + 1 Poison DPS" 1 true)
        has-rof (or (out:find "2.35 Gun DPS + 1 Poison DPS" 1 true)
                    (out:find "2.353 Gun DPS + 1 Poison DPS" 1 true))]
    (assert-true (out:find "rofbug-wrapper" 1 true) "ROF wrapper")
    (assert-true (out:find "mw-collapsible" 1 true) "collapsible cells")
    (assert-no-leftover-vars out "ROF nested DPSREF")
    (assert-true (not (out:find "(1 * 4)" 1 true))
                 "no half-subbed formula text")
    (assert-true has-norm "norm-path footnote 2.5 Gun DPS")
    (assert-true has-rof "ROF-path footnote ~2.35 Gun DPS")
    (assert-true (out:find "3.5" 1 true) "norm total DPS 3.5")
    (assert-true (or (out:find "3.35" 1 true) (out:find "3.353" 1 true))
                 "ROF total DPS ~3.35"))
  (suite "strip-var-blocks removes var section")
  (assert-eq (strip-var-blocks "<var>\n$X$ = 1\n</var>\n{| table") "{| table"
             "stripped")
  ;; last same title table used to win
  ;; Regular CDPS pulled PVP sentry
  (suite "tabber-scoped Table.Col (Regular vs PVP Sentry)")
  (let [wiki "<var>
$DPS$ = Damage / Firerate
$CDPS$ = DPS + Sentry Stats.DPS * Max Units
$FNC-COST$ = 1; 1
</var>
<div class=\"mobile-tabber\"><tabber>
|-|Regular =
{| class=\"wikitable\"
! colspan=\"6\" |Engineer Stats
|-
! Level !! Damage !! Firerate !! Max Units !! DPS !! Combined DPS
|-
| 0 || 4 || 1.4 || 1 || $DPS$ || $CDPS$
|-
| 5 || 80 || 0.75 || 3 || $DPS$ || $CDPS$
|-
| 6 || 90 || 0.6 || 4 || $DPS$ || $CDPS$
|}
{| class=\"wikitable\"
! colspan=\"4\" |Sentry Stats
|-
! Level !! Damage !! Firerate !! DPS
|-
| 0–1 || 2 || 1 || $DPS$
|-
| 4–5 || 3 || 0.15 || $DPS$
|-
| 6 || 3 || 0.125 || $DPS$
|}
|-|PVP =
{| class=\"wikitable\"
! colspan=\"6\" |Engineer Stats
|-
! Level !! Damage !! Firerate !! Max Units !! DPS !! Combined DPS
|-
| 5 || 30 || 0.75 || 3 || $DPS$ || $CDPS$
|-
| 6 || 50 || 0.6 || 3 || $DPS$ || $CDPS$
|}
{| class=\"wikitable\"
! colspan=\"4\" |Sentry Stats
|-
! Level !! Damage !! Firerate !! DPS
|-
| 5 || 6 || 0.15 || $DPS$
|-
| 6 || 8 || 0.1 || $DPS$
|}
</tabber></div>"
        out (render-page wiki (mw._makeFrame) {:seed 1})]
    (assert-true (out:find "4.86" 1 true) "Regular L0 CDPS ~4.86")
    (assert-true (out:find "166.67" 1 true) "Regular L5 CDPS 166.67")
    ;; gun only fixture (no $SDPS$ splash) so L6 is 246 not full Engineer 366
    (assert-true (out:find "246" 1 true) "Regular L6 CDPS 246")
    (assert-true (out:find "160" 1 true) "PVP L5 CDPS 160")
    (assert-true (out:find "323.33" 1 true) "PVP L6 CDPS ~323.33")
    (assert-true (not (out:find "226.67" 1 true)) "not cross-tab 226.67")
    (assert-true (not (out:find "526" 1 true)) "not cross-tab 526"))
  ;; Table.Col $SDPS$ must re-eval with remote Firerate_ROF
  (suite "ROF Combined DPS uses Sentry Stats.DPS with ROF firerate")
  (let [wiki "<var>
$DPS$ = Damage / Firerate
$MDPS$ = Splash Damage * Rocket Count / Rocket Firerate
$SDPS$ = $DPS$ + $MDPS$
$CDPS$ = DPS + Sentry Stats.DPS * Max Units
$FNC-ROFBUG$ = Firerate
</var>
{| class=\"wikitable\"
! colspan=\"6\" |Engineer Stats
|-
! Level !! Damage !! Firerate !! Max Units !! DPS !! Combined DPS
|-
| 6 || 50 || 0.6 || 4 || $DPS$ || $CDPS$
|}
{| class=\"wikitable\"
! colspan=\"7\" |Sentry Stats
|-
! Level !! Damage !! Splash Damage !! Rocket Count !! Firerate !! Rocket Firerate !! DPS
|-
| 6 || 8 || 35 || 2 || 0.12 || 4 || $SDPS$
|}"
        out (render-page wiki (mw._makeFrame) {:seed 1})]
    (assert-true (out:find "420" 1 true) "no-ROF CDPS 420")
    (assert-true (out:find "363.33" 1 true) "ROF CDPS 363.33")
    (assert-true (not (out:find "416.67" 1 true)) "not unbugged-sentry 416.67")
    (assert-true (out:find "84.17" 1 true) "sentry DPS no-ROF")
    (assert-true (out:find "70.83" 1 true) "sentry DPS ROF")
    (assert-true (out:find "83.33" 1 true) "engineer DPS no-ROF")
    (assert-true (out:find ">80<" 1 true) "engineer DPS ROF"))
  (suite "$COST$ / $PVP-COST$ explicit; TOTAL-COST follows the tab")
  (let [wiki "<var>
$TP$ = $FNC-TOTAL-COST$
$COST$ = 100; 200; 300
$PVP-COST$ = 10; 20; 30
</var>
<div class=\"mobile-tabber\"><tabber>
|-|Regular =
{| class=\"wikitable\"
! Level !! Cost !! Total Cost
|-
| 0 || $COST$ || $TP$
|-
| 2 || $COST$ || $TP$
|}
|-|PVP =
{| class=\"wikitable\"
! Level !! Cost !! Total Cost
|-
| 0 || $PVP-COST$ || $TP$
|-
| 2 || $PVP-COST$ || $TP$
|}
</tabber></div>"
        out (render-page wiki nil {})]
    (assert-true (out:find "||100||" 1 true) "Regular L0 cost")
    (assert-true (out:find "||300||600" 1 true) "Regular L2 cost+total")
    (assert-true (out:find "||10||" 1 true) "PVP L0 cost")
    (assert-true (out:find "||30||60" 1 true) "PVP L2 cost+total")
    (assert-true (not (out:find "||400" 1 true)) "not mixed 100+200+10+...")
    (assert-no-leftover-vars out "cost tabs"))
  (suite "$FNC-PVP-INDEX$ only applies to the PVP tab")
  (let [tables "{|
! colspan=3 |Units
|-
! Level !! Unlock !! Damage
|-
| 1 || 2 || 10
|-
| 2 || 1 || 20
|}
{|
! Level !! Got
|-
| 1 || $D$
|}
"
        out (render-page (.. "<var>
$D$ = Units.Damage
$FNC-PVP-INDEX$ = Units.Unlock
</var>
<tabber>
|-|Regular =
" tables "|-|PVP =
" tables "</tabber>") (mw._makeFrame) {})
        (regular pvp) (out:match "Got\n|%-\n|1||(%d+).*Got\n|%-\n|1||(%d+)")]
    (assert-eq regular "10" "Regular by Level")
    (assert-eq pvp "20" "PVP by Unlock"))
  (suite "$FNC-INDEX$ finds an untitled table by its inherited title")
  (let [out (render-page "<var>
$D$ = Units.Damage
$FNC-INDEX$ = Units.Unlock
</var>
<tabber>
|-|Regular =
{|
! colspan=3 |Units
|-
! Level !! Unlock !! Damage
|-
| 1 || 1 || 10
|}
|-|PVP =
{|
! Level !! Unlock !! Damage
|-
| 1 || 2 || 20
|-
| 2 || 1 || 30
|}
{|
! Level !! Got
|-
| 1 || $D$
|}
</tabber>" (mw._makeFrame) {})]
    (assert-true (out:find "Got\n|-\n|1||30" 1 true) "PVP Units by Unlock"))
  (suite "tables outside of any tab and {{Tabber}} on its own")
  (let [vars "<var>
$TP$ = $FNC-TOTAL-COST$
$COST$ = 1; 2
$PVP-COST$ = 10; 20
</var>
"
        tbl "{|
! Level !! Total
|-
| 1 || $TP$
|}
"
        totals (fn [body]
                 (icollect [n (: (render-page (.. vars body) (mw._makeFrame) {})
                                 :gmatch "|1||(%d+)")]
                   n))]
    (assert-eq (totals (.. tbl "</tabber>
<tabber>
|-|Regular =
" tbl "|-|PVP =
" tbl "</tabber>
</tabber>")) ["3" "3" "30"] "before the tabber and a stray end")
    (assert-eq (totals (.. "{{Tabber
|Regular
|
" tbl "|PVP
|
<div>
" tbl "</div>
}}")) ["3" "30"] "{{Tabber}} on its own"))
  (suite "<tabber> inside of {{Tabber}} keeps the outer tab")
  (let [tab (fn [spikes]
              (.. "|<tabber>
|-|Spike =
{|
! colspan=2 |Spikes
|-
! Level !! Traps
|-
| 1 || " spikes "
|}
|-|Mine =
{|
! Level !! Total !! Traps
|-
| 1 || $TP$ || $TRAP$
|}
</tabber>
"))
        out (render-page (.. "<var>
$TP$ = $FNC-TOTAL-COST$
$TRAP$ = Spikes.Traps
$COST$ = 100; 200
$PVP-COST$ = 10; 20
</var>
{{Tabber
|Regular
" (tab 7) "|PVP
" (tab 6) "}}
<tabber>Mine=
{|
! Level !! Total
|-
| 0 || $TP$
|}
</tabber>") (mw._makeFrame) {})]
    (assert-true (out:find "|1||300||7" 1 true) "Regular Mine")
    (assert-true (out:find "|1||30||6" 1 true) "PVP Mine"))
  (suite "array pin in a cell")
  (let [wiki "<var>
$COST$ = 100; 200; 300
$NOTE$ = 120; n/a; hey
</var>
{| class=\"wikitable\"
! Level !! Cost !! Note
|-
| 0 || $COST@1$ || $NOTE@1$
|}"
        out (render-page wiki nil {})]
    (assert-true (out:find "||200||" 1 true) "COST@1")
    (assert-true (out:find "n/a" 1 true) "NOTE@1")
    (assert-no-leftover-vars out "array pin cell"))
  ;; $ACE$ = Total Price / Top Path Stats.DPS
  ;; DPS cell is still $ADPS$ (ammo DPS), not $DPS$ (pump)
  (suite "Enforcer ACE via Top Path Stats.DPS ($ADPS$)")
  (let [wiki "<var>
$DPS$ = Damage * Pellet Count / (Firerate + Pump Time)
$ADPS$ = Damage * Pellet Count * Ammo / (Ammo * Firerate + Reload Time)
$ACE$ = Total Price / Top Path Stats.DPS
$TP$ = $FNC-TOTALPRICE$
$FNC-SCHEMA$ = N; N; N; N; N; A; A; A; B; B; B
$FNC-BRANCH$ = Top Path Stats; Bottom Path Stats
$FNC-COST$ = 3000; 750; 2650; 4600; 7250; 12000; 20000; 31500; 12000; 15000; 20000
</var>
{| class=\"wikitable\"
! colspan=\"9\" |Top Path Stats
|-
! Level !! Total Price !! Damage !! Pellet Count !! Firerate !! Ammo !! Reload Time !! DPS !! ACE
|-
| 5 || {{Money|$TP$}} || 14 || 4 || 0.2 || 25 || 1.5 || $ADPS$ || $ACE$
|-
| 6 || {{Money|$TP$}} || 14 || 6 || 0.2 || 60 || 1.5 || $ADPS$ || $ACE$
|}"
        out (render-page wiki (mw._makeFrame) {:seed 1})]
    (assert-true (or (out:find "215.38" 1 true) (out:find "215.4" 1 true))
                 "L5 ADPS")
    (assert-true (or (out:find "140.45" 1 true) (out:find "140.4" 1 true))
                 "L5 ACE")
    (assert-no-leftover-vars out "Enforcer ACE"))
  (suite "Table.Col into a $DPS2$ cell re-evals the formula")
  (let [wiki "<var>
$DPS2$ = Damage * 3
$X$ = Gun Stats.DPS2 + 0
</var>
{| class=\"wikitable\"
! colspan=\"2\" | Gun Stats
|-
! Level !! Damage !! DPS2
|-
| 0 || 10 || $DPS2$
|}
{| class=\"wikitable\"
! colspan=\"2\" | Other
|-
! Level !! Via
|-
| 0 || $X$
|}"
        out (render-page wiki (mw._makeFrame) {:seed 1})]
    (assert-true (out:find "|0||30
" 1 true) "Gun Stats.DPS2 = 30")
    (assert-no-leftover-vars out "DPS2 Table.Col"))
  (suite "first cell starting with - or + is not glued to the pipe")
  (let [wiki "<var>
$NEG$ = 0 - 5
</var>
{| class=\"wikitable\"
! Level !! Damage
|-
| 0
| -5
|-
| 1
| -
|-
| 2
| +5%
|-
| 3
| $NEG$
|}"
        out (render-page wiki (mw._makeFrame) {:seed 1})]
    (assert-true (out:find "|0\n| -5\n" 1 true) "negative")
    (assert-true (out:find "|1\n| -\n" 1 true) "dash")
    (assert-true (out:find "|2\n| +5%\n" 1 true) "plus")
    (assert-true (out:find "|3\n| -5\n" 1 true) "computed negative"))
  (suite "cell attributes are not the value")
  (let [wiki "<var>
$X$ = Damage * 2
$Y$ = Gun Stats.Damage * 3
</var>
{| class=\"wikitable\"
! colspan=\"4\" | Gun Stats
|-
! Level !! style=\"width:10%\" | Damage !! X !! Y
|-
| rowspan=\"1\" | 4 || style=\"width:50px\" | 7 || $X$ || $Y$
|}"
        out (render-page wiki (mw._makeFrame) {:seed 1})]
    (assert-true (out:find "||style=\"width:50px\" | 7||14||21" 1 true)
                 "row and Table.Col read 7 and attrs are kept")
    (assert-no-leftover-vars out "cell attrs"))
  (suite "ROF toggle goes inside the cell attributes")
  (let [out (render-page "<var>
$FNC-ROFBUG$ = Firerate
</var>
{|
! Level !! Firerate
|-
| 0 || style=\"width:50px\" | 1
|}" (mw._makeFrame) {:seed 1})]
    (assert-true (out:find "||style=\"width:50px\" | <span" 1 true)
                 "attrs first")
    (assert-true (out:find "\">1</span>" 1 true) "normal value")
    (assert-true (out:find "\">1.025</span>" 1 true) "bugged value"))
  (suite "minus sign survives a unit or a template")
  (let [wiki "<var>
$X$ = Mod * 2
$Y$ = Gun Stats.Mod * 2
</var>
{| class=\"wikitable\"
! colspan=\"4\" | Gun Stats
|-
! Level !! Mod !! X !! Y
|-
| 0 || -5% || $X$ || $Y$
|-
| 1 || {{Red|-1,000}} || $X$ || $Y$
|-
| 2 || N-5 || $X$ || $Y$
|-
| 3 || 1-3 || $X$ || $Y$
|}"
        out (render-page wiki (mw._makeFrame) {:seed 1})]
    ;; row and Table.Col have to agree
    (assert-true (out:find "||-5%||-10||-10\n" 1 true) "unit")
    (assert-true (out:find "||{{Red|-1,000}}||-2000||-2000\n" 1 true)
                 "in a template")
    (assert-true (out:find "||N-5||10||10\n" 1 true) "hyphen is not a sign")
    (assert-true (out:find "||1-3||2||2\n" 1 true) "range takes the first"))
  (suite "money does not pair up with a later $VAR$")
  (let [wiki "<var>
$DPS$ = 5 * 2
$50REF$ = <ref>half</ref>
$RC$ = $FNC-RECURSION$
</var>
Costs $500 now. DPS is $DPS$ and see $50REF$.
{| class=\"wikitable\"
! Level !! Note
|-
| 0 || $500 and dps $DPS$ $RC$
|-
| 1 || $RC$
|}"
        out (render-page wiki (mw._makeFrame) {:seed 1})]
    (assert-true (out:find "Costs $500 now. DPS is 10 and see <ref>half</ref>."
                           1 true) "free text")
    (assert-true (out:find "|0||$500 and dps 10\n" 1 true) "cell")
    (assert-true (out:find "|1||$500 and dps 10\n" 1 true) "recursion"))
  (suite "self-referencing template var does not take the page down")
  (let [wiki "<var>
$A$ = {{Foo|$A$}}
$B$ = {{Foo|$C$}}
$C$ = {{Bar|$B$}}
$OK$ = 2 + 2
</var>
$A$ and $B$ and $OK$
{| class=\"wikitable\"
! Level !! Note
|-
| 0 || $A$ then $OK$
|}"
        out (render-page wiki (mw._makeFrame) {:seed 1})]
    (assert-true (out:find "{{Foo|$A$}} and {{Foo|{{Bar|$B$}}}} and 4\n" 1 true)
                 "free text")
    (assert-true (out:find "|0||{{Foo|$A$}} then 4\n" 1 true) "cell"))
  (suite "failed cell stays raw instead of showing the level 0 value")
  (let [wiki "<var>
$C$ = 1; 2
$FNC-ROFBUG$ = Firerate
</var>
{| class=\"wikitable\"
! Level !! Firerate !! C
|-
| 1 || 1 || $C$
|-
| 5 || 1 || $C$ $FNC-SCHEMA$
|}
Free: $C$"
        out (render-page wiki (mw._makeFrame) {:seed 1})]
    (assert-true (out:find "||2\n" 1 true) "level 1")
    (assert-true (out:find "||$C$ \n" 1 true) "level 5 has no element")
    (assert-true (out:find "Free: 1" 1 true) "free text is level 0")
    (assert-true (not (out:find "\1" 1 true)) "no marker left"))
  (suite "table without a Level column is level 0")
  (let [out (render-page "<var>\n$C$ = 7; 8\n$L$ = Level + 1\n</var>\n{|\n! Name !! Cost !! L\n|-\n| a || $C$ || $L$\n|}"
                         (mw._makeFrame) {:seed 1})]
    (assert-true (out:find "|a||7||1\n" 1 true) "first element and Level = 0"))
  (suite "$Table.Col@N$ pins a level without a var")
  (let [out (render-page "<var>
$FNC-SCHEMA$ = N; N; A
$FNC-BRANCH$ = Top Path
$R$ = Damage / $Base Stats.Damage@0$
$E$ = {{#expr:$Base Stats.Damage@1$ + 1}}
</var>
{|
! colspan=\"2\" | Base Stats
|-
! Level !! Damage
|-
| 0 || 10
|-
| 1 || 15
|-
| 2A || 40
|}
{|
! Level !! Damage !! Ratio !! First !! Expr
|-
| 1 || 30 || $R$ || $Base Stats.Damage@0$ || $E$
|}
Text: $Base Stats.Damage@1$ and $BaseStats.Damage@2@A$ and $Base Stats.Damage@2@Top Path$ and $Base Stats.Nope@1$ and me@1.com costs $5"
                         (mw._makeFrame) {:seed 1})]
    (assert-true (out:find "|1||30||3||10||16\n" 1 true)
                 "formula and cell and #expr")
    (assert-true (out:find "Text: 15 and 40 and 40 and $Base Stats.Nope@1$ and me@1.com costs $5"
                           1 true) "free text"))
  (suite "$FNC-RECURSION$ copies down without an alias")
  (let [out (render-page "<var>
$TP$ = Level * 100
</var>
{|
! Level !! Cost
|-
| 4 || {{Money|$TP$}}$FNC-RECURSION$
|-
| 5 || $FNC-RECURSION$
|-
| 6 || none
|-
| 7 || $FNC-RECURSION$
|}" (mw._makeFrame) {:seed 1})]
    (assert-true (out:find "|4||{{Money|400}}\n" 1 true) "source cell")
    (assert-true (out:find "|5||{{Money|500}}\n" 1 true)
                 "copied with own level")
    (assert-true (out:find "|7||\n" 1 true) "chain is broken by a plain cell"))
  (suite "footnote in a title does not hide its branch")
  (let [out (render-page "<var>
$FNC-SCHEMA$ = N; A
$FNC-BRANCH$ = Top Path
$COST$ = 10; 25
$REF$ = <ref>note</ref>
</var>
{|
! colspan=\"2\" | Top Path$REF$
|-
! Level !! Cost
|-
| 1 || $COST$
|}" (mw._makeFrame) {:seed 1})]
    (assert-true (out:find "|1||25\n" 1 true) "branch A at level 1"))
  (suite "headers do not see the row of the previous table")
  (let [out (render-page "<var>
$H$ = Level + 0
$X$ = Cost0 * 2
</var>
{|
! Level !! Damage
|-
| 3 || 7
|}
{|
! Level !! Cost$H$ !! X
|-
| 0 || 5 || $X$
|}" (mw._makeFrame) {:seed 1})]
    (assert-true (out:find "||5||10\n" 1 true) "header is Cost0"))
  (suite "blank header does not shift the columns after it")
  (let [out (render-page "<var>
$DPS$ = Damage / Firerate
</var>
{|
! colspan=\"5\" | Stats
|-
! Level !! [[File:Icon.png|20px]] !! Damage !! Firerate !! DPS
|-
| 0 || 3 || 10 || 2 || $DPS$
|-
| 1 || 4 || 30 || 2 || $DPS$
|}
$Stats.Damage@1$" (mw._makeFrame) {:seed 1})]
    (assert-true (out:find "||10||2||5\n" 1 true) "level 0")
    (assert-true (out:find "||30||2||15\n" 1 true) "level 1")
    (assert-true (out:find "\n30$") "Stats.Damage@1"))
  (suite "Table.Col finds headers made of variables")
  (let [out (render-page "<var>
$B1$ = 4
$B2$ = $Counts.Amount@1$
$SUM$ = Boosts.DPS x4 + Boosts.DPS x9
$WIKI$ = {{#expr:Boosts.DPS x4 * 2}}
$REF$ = <ref>note</ref>
</var>
{|
! Level !! Sum !! Wiki
|-
| 1 || $SUM$ || $WIKI$
|}
{|
! colspan=\"3\" | Boosts
|-
! Level !! DPS x$B1$$REF$ !! DPS x$B2$
|-
| 1 || 20 || 45
|}
{|
! colspan=\"2\" | Counts
|-
! Level !! Amount
|-
| 1 || 9
|}" (mw._makeFrame) {:seed 1})]
    (assert-true (out:find "|1||65||40\n" 1 true)
                 "tables above and below and a name from a third table"))
  (suite "Table.Col finds a header that starts with a digit")
  (let [out (render-page "<var>
$B1$ = 4
$SUM$ = Boosts.4x Boost DPS + 1
$WIKI$ = {{#expr:Boosts.4x Boost DPS * 2}}
</var>
{|
! colspan=\"4\" | Boosts
|-
! Level !! $B1$x Boost DPS !! Sum !! Wiki
|-
| 1 || 20 || $SUM$ || $WIKI$
|}" (mw._makeFrame) {:seed 1})]
    (assert-true (out:find "|1||20||21||40\n" 1 true) "formula and #expr"))
  (suite "caption is not a row")
  (let [out (render-page "<var>
$N$ = 7
$COST$ = 50; 60
$RC$ = $FNC-RECURSION$
</var>
{|
|+ $N$ guns
! Name !! Level !! Cost
|+ again
| a$RC$ || || $COST$
|-
| $RC$ || || $COST$
|}" (mw._makeFrame) {:seed 1})]
    (assert-true (out:find "{|\n|+ 7 guns\n!" 1 true) "caption is kept")
    (assert-true (out:find "\n|+ again\n|a||||50\n|-\n|a||||60\n" 1 true)
                 "the first row is level 0"))
  (let [{: rows} (parse-table "{|\n! Level !! A\n|+ b\n| 0 || 5\n|}")]
    (assert-eq rows [["0" "5"]] "nor in the table cache"))
  (suite "TOTAL of a formula follows the tab")
  (let [tbl "{|
! Level !! Total
|-
| 3 || $TE$
|}"
        out (render-page (.. "<var>
$EXP$ = {{#expr:Level * 1}}
$PVP-EXP$ = {{#expr:Level * 100}}
$TE$ = $FNC-TOTAL-EXP$
</var>
<tabber>
|-|Regular=
" tbl "
|-|PVP=
" tbl "
</tabber>") (mw._makeFrame) {:seed 1})]
    (assert-true (out:find "|3||6\n" 1 true) "Regular sums $EXP$")
    (assert-true (out:find "|3||600\n" 1 true) "PVP sums $PVP-EXP$"))
  (suite "failed variable shows its text unless the page is strict")
  (let [page (fn [vars cell]
               (render-page (.. "<var>\n$BG$ = rgba(0, 0, 0)\n$ICON$ = [[File:A.png]]\n$S$ = <b style=\"color: red\">\n"
                                vars
                                "\n</var>\n{|\n! Level !! $BG$ !! Damage\n|-\n| 0 || "
                                cell " || 2\n|}")
                            (mw._makeFrame) {:seed 1}))
        header "{|\n! Level !! rgba(0, 0, 0) !! Damage\n|-\n|0||"]
    (each [body shown (pairs {"Slows (30%)" "Slows (30%)"
                              "Offense - Defense" "Offense - Defense"
                              "N/A" "N/A"
                              "(Level / 2" "(Level / 2"
                              "$ICON$ $S$ Hidden Detection" "[[File:A.png]] <b style=\"color: red\"> Hidden Detection"
                              "{{#expr:1 / 0}}" "$X$"
                              "Level + 1" "1"})]
      (assert-eq (page (.. "$X$ = " body) "$X$") (.. header shown "||2\n|}")
                 body))
    (assert-eq (page "$X$ = N/A" "$X$ $NOPE$") (.. header "N/A $NOPE$||2\n|}")
               "undefined stays raw")
    (each [_ line (ipairs ["$FNC-STRICT$ =" "$FNC-STRICT$ = false"])]
      (assert-eq (page (.. line "\n$X$ = Slows (30%)") "$X$")
                 "{|\n! Level !! $BG$ !! Damage\n|-\n|0||$X$||2\n|}" line)))
  (suite "bad $FNC-COST$ does not take the page down")
  (assert-eq (render-page "<var>\n$FNC-COST$ = 100; abc\n</var>\n{|\n! Level !! T !! X\n|-\n| 0 || $FNC-TOTALPRICE$ || {{#expr:1 + 1}}\n|}"
                          (mw._makeFrame) {:seed 1})
             "{|\n! Level !! T !! X\n|-\n|0||$FNC-TOTALPRICE$||2\n|}"
             "only its cell")
  true)

{:run run}
