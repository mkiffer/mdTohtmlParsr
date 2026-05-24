module Renderer where

import Types          

renderHtml :: MarkdownElement -> String
renderHtml (Heading hl content) =
    let level = headingLevelToInt hl
    in "<h" ++ show level ++ ">" ++ content ++ "</h" ++ show level ++ ">"
renderHtml (Paragraph text) = "<p>" ++ text ++ "</p>"
renderHtml (CodeBlock code) = "<pre><code>" ++ code ++ "</code></pre>"
renderHtml (Table rows) =
    let renderRow cells = "<tr>" ++ concatMap (\cell -> "<td>" ++ cell ++ "</td>") cells ++ "</tr>"
    in "<table>" ++ concatMap renderRow rows ++ "</table>"
renderHtml (UnorderedList items) =
    let renderItem item = "<li>" ++ item ++ "</li>"
    in "<ul>" ++ concatMap renderItem items ++ "</ul>"
renderHtml (OrderedList items) =
    let renderItem item = "<li>" ++ item ++ "</li>"
    in "<ol>" ++ concatMap renderItem items ++ "</ol>"  