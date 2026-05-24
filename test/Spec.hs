import Test.Hspec
import Parser
import Types
import GHC.RTS.Flags (ProfFlags(descrSelector))

main :: IO ()
main = hspec $ do
    describe "headingFromLine" $ do
        it "returns Nothing for an empty string so that blank lines are skipped" $
            headingFromLine "" `shouldBe` Nothing
        it "returns Nothing for a line that does not start with a # so that non-heading lines are not confused for headings" $
            headingFromLine "line" `shouldBe` Nothing
        it "returns a Heading for a line that starts with a # followed by a space because that is the syntax for a heading" $
            headingFromLine "# Heading" `shouldBe` Just (Heading H1 "Heading")
        it "returns a Heading with the correct level based on the number of # characters at the start of the line because that is how heading levels are determined in markdown" $
            headingFromLine "### Heading" `shouldBe` Just (Heading H3 "Heading")
       

    describe "paragraphFromLine" $ do
        it "returns Nothing for an empty string so that blank lines are skipped" $
            paragraphFromLine "" `shouldBe` Nothing
        it "returns Nothing for a line with only white space so that blank lines with only white space are not confused for true content" $
            paragraphFromLine "      " `shouldBe` Nothing
        it "returns a Paragraph with a regular line" $
            paragraphFromLine "line" `shouldBe` Just (Paragraph "line")
        it "returns a line without leading white space so that paragraphs can be formatted effectively later" $
            paragraphFromLine "     line" `shouldBe` Just (Paragraph "line")
        it "returns a paragraph even if starting with a special character because it is a trusting function" $
            paragraphFromLine "# Header" `shouldBe` Just (Paragraph "# Header")
    
    describe "getContiguousListElements" $ do
        it "returns Nothing for an empty list so that blank lines are skipped" $
            getContiguousListElements [] `shouldBe` Nothing
        it "returns an empty list of elements and the rest of the input if there are no list elements so that non-list elements are not confused for list elements" $
            getContiguousListElements ["line"] `shouldBe` Just ([], ["line"])
        it "returns a list of elements and the rest of the input for a contiguous list of elements" $
            getContiguousListElements ["- element1", "- element2", "line"] `shouldBe` Just (["element1", "element2"], ["line"])
        it "returns a list of elements and an empty list for the rest of the input if there are only list elements so that the parser can handle input with only a list" $
            getContiguousListElements ["- element1", "- element2"] `shouldBe` Just (["element1", "element2"], [])   
    
    describe "parseUnorderedList" $ do
        it "returns Nothing for an empty list so that blank lines are skipped" $
            parseUnorderedList [] `shouldBe` Nothing
        it "returns Nothing for a list with no list elements so that non-list elements are not confused for list elements" $
            parseUnorderedList ["line"] `shouldBe` Nothing
        it "returns an UnorderedList and the rest of the input for a contiguous list of elements" $
            parseUnorderedList ["- element1", "- element2", "line"] `shouldBe` Just (UnorderedList ["element1", "element2"], ["line"])  
        it "returns an UnorderedList and an empty list for the rest of the input if there are only list elements so that the parser can handle input with only a list" $
            parseUnorderedList ["- element1", "- element2"] `shouldBe` Just (UnorderedList ["element1", "element2"], [])    
    
    describe "parseMarkdownBlock" $ do
        it "returns Nothing for an empty list so that blank lines are skipped" $
            parseMarkdownBlock [] `shouldBe` Nothing
        it "returns a Paragraph and the rest of the input for a line that can be parsed as a paragraph" $
            parseMarkdownBlock ["line"] `shouldBe` Just (Paragraph "line", [])
        it "returns an UnorderedList and the rest of the input for a line that can be parsed as an unordered list" $
            parseMarkdownBlock ["- element1", "- element2", "line"] `shouldBe` Just (UnorderedList ["element1", "element2"], ["line"])
        it "returns an UnorderedList and an empty list for the rest of the input if there is only one list element so that the parser can handle input with only a single list element" $
            parseMarkdownBlock ["- element1"] `shouldBe` Just (UnorderedList ["element1"], [])
    
    describe "buildMarkdownList" $ do
        it "returns an empty list for an empty list so that blank lines are skipped" $
            buildMarkdownList [] `shouldBe` []
        it "returns a list of MarkdownElements for a list of lines that can be parsed as MarkdownElements" $
            buildMarkdownList ["line", "- element1", "- element2"] `shouldBe` [Paragraph "line", UnorderedList ["element1", "element2"]]
        it "returns a list of MarkdownElements for a list of lines with blank lines in between so that blank lines are skipped" $
            buildMarkdownList ["line", "", "- element1", "- element2", ""] `shouldBe` [Paragraph "line", UnorderedList ["element1", "element2"]]

    
    describe "parseMarkdownDocument" $ do
        it "returns an empty list for an empty string so that blank documents are handled" $
            parseMarkdownDocument "" `shouldBe` []
        it "returns a list of MarkdownElements for a string that can be parsed as MarkdownElements" $
            parseMarkdownDocument "line\n- element1\n- element2" `shouldBe` [Paragraph "line", UnorderedList ["element1", "element2"]]
        it "returns a list of MarkdownElements for a string with blank lines in between so that blank lines are skipped" $
            parseMarkdownDocument "line\n\n- element1\n- element2\n" `shouldBe` [Paragraph "line", UnorderedList ["element1", "element2"]]

    
    describe "parseMarkdownHeading" $ do
        it "returns Nothing for an empty list so that blank lines are skipped" $
            parseMarkdownHeading [] `shouldBe` Nothing
        it "returns Nothing for a line that does not start with a # so that non-heading lines are not confused for headings" $
            parseMarkdownHeading ["line"] `shouldBe` Nothing
        it "returns a Heading and the rest of the input for a line that starts with a # followed by a space because that is the syntax for a heading" $
            parseMarkdownHeading ["# Heading", "line"] `shouldBe` Just (Heading H1 "Heading", ["line"])
        it "returns a Heading with the correct level based on the number of # characters at the start of the line because that is how heading levels are determined in markdown" $
            parseMarkdownHeading ["### Heading", "line"] `shouldBe` Just (Heading H3 "Heading", ["line"])
        it "returns a Heading and an empty list for the rest of the input if there are only heading elements so that the parser can handle input with only a heading" $
            parseMarkdownHeading ["# Heading"] `shouldBe` Just (Heading H1 "Heading", [])
    
    describe "parseCodeBlock" $ do
        it "returns Nothing for an empty list so that blank lines are skipped" $
            parseCodeBlock [] `shouldBe` Nothing
        it "returns Nothing for a line that does not start with ``` so that non-code block lines are not confused for code blocks" $
            parseCodeBlock ["line"] `shouldBe`  Nothing
        it "returns a CodeBlock and the rest of the input for a line that starts with ``` followed by a line with ``` because that is the syntax for a code block" $
            parseCodeBlock ["```", "code line", "```", "line"] `shouldBe` Just (CodeBlock "code line\n", ["line"])
        it "returns a CodeBlock and an empty list for the rest of the input if there are only code block elements so that the parser can handle input with only a code block" $
            parseCodeBlock ["```", "code line", "```"] `shouldBe` Just (CodeBlock "code line\n", [])
        it "returns Nothing for a line that starts with ``` but does not have a closing ``` so that incomplete code blocks are not parsed" $
            parseCodeBlock ["```", "code line"] `shouldBe` Nothing  
        it "returns Empty string for an empty code block so that empty code blocks are not parsed" $
            parseCodeBlock ["```", "```"] `shouldBe` Just (CodeBlock "", [])

    describe "parseMarkdownDocument" $ do
        it "returns a list of MarkdownElements for a string with a code block in it" $
            parseMarkdownDocument "line\n```\ncode line\n```\n- element1\n- element2" `shouldBe` [Paragraph "line", CodeBlock "code line\n", UnorderedList ["element1", "element2"]]

