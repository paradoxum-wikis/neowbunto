;; local Scribunto mw + frame mock

(local mwexpr (require :mwexpr))

(fn unstrip-no-wiki [s]
  s)

(fn get-content-language []
  {:formatNum (fn [_self n] (tostring n))})

(fn create-html [tag]
  (local children [])
  (local classes [])
  (local attrs {})
  (var text "")
  (let [node {}]
    (fn node.addClass [_ c]
      (table.insert classes c)
      node)

    (fn node.css [_ k v]
      (set (. attrs k) v)
      node)

    (fn node.attr [_ k v]
      (set (. attrs k) v)
      node)

    (fn node.wikitext [_ t]
      (set text (.. text (tostring (or t ""))))
      node)

    (fn node.done [_]
      node)

    (fn node.tag [_ t]
      (let [child (create-html t)]
        (table.insert children child)
        child))

    (fn node.tostring [_]
      (.. "<" tag ">" text (table.concat (icollect [_ c (ipairs children)]
                                           (c:tostring))
                                         "") "</"
          tag ">"))

    node))

(fn make-frame [args]
  (let [frame {:args (or args {})}]
    (fn frame.getParent [_]
      nil)

    (fn frame.callParserFunction [_ {: name : args}]
      (assert (= name "#expr") name)
      (mwexpr.eval (. args 1)))

    (fn frame.preprocess [_ s]
      (pick-values 1 (s:gsub "{{#expr:(.-)}}" mwexpr.eval)))

    frame))

(set _G.mw {:text {:unstripNoWiki unstrip-no-wiki :nowiki unstrip-no-wiki}
            :addWarning (fn [])
            :language {:getContentLanguage get-content-language}
            :html {:create create-html}
            :getCurrentFrame make-frame
            :title {:getCurrentTitle (fn [] {:text "TestPage"})}
            :uri {:encode (fn [s _] s)}
            :_makeFrame make-frame})

true
