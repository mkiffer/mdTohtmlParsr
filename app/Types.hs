module Types where

data HeadingLevel
    = H1
    | H2
    | H3
    | H4
    | H5
    | H6
    deriving (Show, Eq)

data MarkdownElement
    = Heading HeadingLevel String
    | Paragraph String
    | CodeBlock String
    | Table [[String]]
    | UnorderedList [String]
    | OrderedList [String]
    deriving (Show, Eq)


intToHeadingLevel :: Int -> Maybe HeadingLevel
intToHeadingLevel n = case n of
    1 -> Just H1
    2 -> Just H2
    3 -> Just H3
    4 -> Just H4
    5 -> Just H5
    6 -> Just H6
    _ -> Nothing

headingLevelToInt :: HeadingLevel -> Int
headingLevelToInt h = case h of
    H1 -> 1
    H2 -> 2
    H3 -> 3
    H4 -> 4
    H5 -> 5
    H6 -> 6


    

