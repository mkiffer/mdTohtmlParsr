{- HLINT ignore "Use tuple-section" -}
module Parser where

import Types
import Data.List
import Data.List (stripPrefix)
import Data.Maybe (mapMaybe)
import GHC.Conc (par)
import Control.Monad (MonadPlus(..))


headingFromLine :: String -> Maybe MarkdownElement
headingFromLine line =
    case intToHeadingLevel level of
        Just headingLevel -> Just (Heading headingLevel title)
        Nothing -> Nothing
    where
        (hashes, possibleTitle) = span ( == '#') line
        level = length hashes
        title = dropWhile ( == ' ') possibleTitle


parseMarkdownHeading :: [String] -> Maybe(MarkdownElement, [String])
parseMarkdownHeading [] = Nothing
parseMarkdownHeading (line:rest) = fmap (\h -> (h,rest)) (headingFromLine line)

        

parseCodeBlock :: [String] -> Maybe(MarkdownElement, [String])
parseCodeBlock [] = Nothing
parseCodeBlock ("```":rest) =
    case break ( == "```" ) rest of
        --break splits the list at the back fence of the code block (code,everything else)
        -- use ":" to remove the back fence line
        (codeLines, _ : afterFence) -> Just (CodeBlock (unlines codeLines), afterFence)
        --No backfence, fails parse
        (_,[])                      -> Nothing

parseCodeBlock _                    = Nothing



--for now paragraph from line is a trusting function - later we may factor to a defensive version
paragraphFromLine :: String -> Maybe MarkdownElement
paragraphFromLine line =
    case dropWhile (== ' ') line of
        "" -> Nothing
        lineBody -> Just (Paragraph lineBody)


parseMarkdownParagraph :: [String] -> Maybe (MarkdownElement, [String])
parseMarkdownParagraph [] = Nothing
parseMarkdownParagraph (line : rest)  = fmap (\paragraph -> (paragraph,rest)) (paragraphFromLine line)



getContiguousListElements :: [String] -> Maybe([String], [String])
getContiguousListElements [] = Nothing
getContiguousListElements elements = 
    case span (isPrefixOf "- ") elements of
         (listElements, rest) -> Just (map (drop 2) listElements, rest)


parseUnorderedList :: [String] -> Maybe(MarkdownElement, [String])
parseUnorderedList [] = Nothing
parseUnorderedList elements = 
    case getContiguousListElements elements of
        Just([],_) -> Nothing 
        Just (listOfElements, rest) -> Just (UnorderedList listOfElements, rest)
        Nothing -> Nothing        


parseMarkdownBlock :: [String] -> Maybe(MarkdownElement, [String])
parseMarkdownBlock  [] = Nothing
parseMarkdownBlock  input =
    parseMarkdownHeading input `mplus`
    parseCodeBlock input `mplus`
    parseUnorderedList input `mplus`
    parseMarkdownParagraph input

buildMarkdownList :: [String] -> [MarkdownElement]
buildMarkdownList [] = []
buildMarkdownList input@(_:tailInput) = --use destructuring @ pattern to catch blank lines and continue
    case parseMarkdownBlock input of
        Just(markdownElement, rest) -> markdownElement : buildMarkdownList rest
        Nothing -> buildMarkdownList tailInput
        


parseMarkdownDocument :: String -> [MarkdownElement]
parseMarkdownDocument = buildMarkdownList . lines   
            
--parseSingleLine :: String -> [MarkdownElement]
--parseSingleLine line = --- try parsing all markdown elements that can be represented in a single line, return the first successful parse

    