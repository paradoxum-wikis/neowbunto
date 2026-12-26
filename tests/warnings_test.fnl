;; mw.addWarning preview messages

(local {: suite : assert-eq} (require :test_util))
(local {: render-page} (require :render))

(fn warnings-of [src]
  (let [got []
        saved mw.addWarning]
    (set mw.addWarning (fn [text] (table.insert got text)))
    (render-page src (mw._makeFrame) {:seed 1})
    (set mw.addWarning saved)
    got))

(fn page [vars rows]
  (.. "<var>\n" vars "\n</var>\n{|\n! colspan=\"3\" | Gun Stats\n|-\n"
      "! Level !! Damage !! DPS\n" rows "|}"))

(fn run []
  (suite "failed formula says why and where only once")
  (assert-eq (warnings-of (page "$DPS$ = Damage / Firerat"
                                "|-\n| 3 || 5 || $DPS$\n|-\n| 4 || 6 || $DPS$\n"))
             ["'''Neowbunto''': $DPS$ at level 3 in \"Gun Stats\": unresolved identifier 'Firerat'"]
             "typo in a formula")
  (suite "one line per name")
  (assert-eq (warnings-of (page "$DPS$ = 5 / Damage\n$A$ = {{Foo|$A$}}"
                                "|-\n| 0 || N/A || $DPS$\n|-\n| 1 || 5 || $DSP$\n|-\n| 2 || 5 || $A$\n"))
             ["'''Neowbunto''': $DPS$ at level 0 in \"Gun Stats\": division by zero"
              "'''Neowbunto''': $DSP$ at level 1 in \"Gun Stats\": not defined in <var>"
              "'''Neowbunto''': $A$ at level 2 in \"Gun Stats\": refers back to itself"]
             "div by zero and undefined and self reference")
  (suite "outside of a table there is no place to name")
  (assert-eq (warnings-of "$DSP$ and $DSP$")
             ["'''Neowbunto''': $DSP$: not defined in <var>"] "free text")
  (suite "good pages and money and config keys are quiet")
  (assert-eq (warnings-of (page "$DPS$ = Damage * 2\n$FNC-COST$ = 1; 2"
                                "|-\n| 0 || 5 || $DPS$\n")) []
             "good page")
  (assert-eq (warnings-of "<var>\n$FSE-META$ = Custom\n</var>\nCosts $5 and $10. a $b c$ d $FNC-COST$ $FSE-META$")
             [] "prose")
  (suite "warning text is escaped since it is parsed as wikitext")
  (let [saved mw.text.nowiki]
    (set mw.text.nowiki (fn [s] (.. "[" s "]")))
    (let [got (warnings-of "$Nope$")]
      (set mw.text.nowiki saved)
      (assert-eq got ["'''Neowbunto''': [$Nope$: not defined in <var>]"]
                 "through mw.text.nowiki")))
  (suite "table without a Level column")
  (assert-eq (warnings-of "<var>\n$C$ = 7; 8\n$X$ = Damage / Firerat\n</var>\n{|\n! Name !! Damage !! C !! X\n|-\n| a || 5 || $C$ || $X$\n|}")
             ["'''Neowbunto''': $X$ at level 0 in an untitled table: unresolved identifier 'Firerat'"]
             "$C$ shows its level 0 element")
  (suite "pinned Table.Col that is not there")
  (assert-eq (warnings-of "$Base Stats.Nope@1$")
             ["'''Neowbunto''': $Base Stats.Nope@1$: unresolved table lookup 'Base Stats.Nope'"]
             "names the lookup")
  (suite "failed #expr gives MediaWiki's reason")
  (assert-eq (warnings-of (page "$DPS$ = {{#expr:5 / Damage}}"
                                "|-\n| 0 || 0 || $DPS$\n"))
             ["'''Neowbunto''': $DPS$ at level 0 in \"Gun Stats\": #expr 5 / 0: Expression error: Division by zero."]
             "division by zero")
  (suite "formula that does not parse is not reported as a cycle")
  (assert-eq (warnings-of "<var>\n$BAD$ = 2 * (3\n$A$ = {{#expr:$BAD$ + 1}}\n$B$ = {{#expr:$BAD$ + 2}}\n</var>\n$A$ $B$")
             ["'''Neowbunto''': $A$: missing closing ')'"
              "'''Neowbunto''': $B$: missing closing ')'"]
             "same reason twice")
  (suite "text outside of rows is quiet unless the page is strict")
  (let [vars "$BG$ = rgba(0, 0, 0)\n$ROLE$ = Offense - Defense"
        body "\n</var>\n{|\n! $BG$ $ROLE$\n|}\n$ROLE$"]
    (assert-eq (warnings-of (.. "<var>\n" vars body)) [] "lax")
    (assert-eq (warnings-of (.. "<var>\n$FNC-STRICT$ =\n" vars body))
               ["'''Neowbunto''': $BG$ at level 0 in an untitled table: unexpected token type=lparen"
                "'''Neowbunto''': $ROLE$ at level 0 in an untitled table: unresolved identifier 'Offense'"]
               "strict"))
  (suite "bad cost list is named")
  (assert-eq (warnings-of (page "$FNC-COST$ = 100; abc"
                                "|-\n| 0 || 5 || $FNC-TOTALPRICE$\n"))
             ["'''Neowbunto''': $FNC-TOTALPRICE$ at level 0 in \"Gun Stats\": not a number in list: `abc`"]
             "in the cell that sums it")
  true)

{:run run}
