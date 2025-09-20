module Assignment (markdownParser,getTime, convertADTHTMLTitle ,testTable, parseRowEnd, parseCell, parseRow, parseTable, convertADTHTML, parseH1Alt, parseFreeText, markdownItemParser, parseCode, parseEmptyLine, parserHeading, parseMoreThan) where


import           Control.Applicative
import           Data.Time.Clock  (getCurrentTime)
import           Data.Time.Format (defaultTimeLocale, formatTime)
import           Instances        (Parser (..))
import           Parser           (failed, eof, inlineSpace, spaces1, noneof, is, space, spaces, string, tok, isNot, int, satisfy)
import           Data.Char           (isAlpha, isDigit, isLower, isSpace)
import Instances


-- | Represents different types of markdown elements.
data ADTItem = 
  AEmptyLine  
  | AModifiter MText
  | AImage Image
  | ARef Ref
  | AFreeText FreeText
  | AHead Heading
  | ABlockQuote [BlockQuote]
  | ACode Code
  | AOrderList OrderList
  | ATable Table
  -- Your ADT **must** derive Show.
  deriving (Show, Eq)

data ADT = ADT [ADTItem] deriving (Show, Eq)

-- | Represents modified text like italic, bold, etc.
data MText = Italic String
  | Bold String
  | Strike String
  | Link String String
  | InlineCode String
  | FootNote Int FreeText
  deriving (Show, Eq)
-- surround defined to Handles optional repeating characters between the delimiters.
-- surround left （check） right (text)
-- _a_
parseItalic:: Parser MText
parseItalic = 
 do
  (s1,s2) <- surround "_" (Just '_') "_" (many (isNot '_'))
  return $ Italic (s1 ++ s2)
-- **a**
parseBold:: Parser MText
parseBold =
 do
  (s1, s2) <- surround "**" (Just '*') "**"  (many (isNot '*'))
  return $ Bold (s1 ++ s2)
-- ~~a~~
parseStrike:: Parser MText
parseStrike =
 do
  (s1, s2) <- surround "~~" (Just '~') "~~" (many (isNot '~'))
  return $ Strike (s1 ++ s2)
-- [] ()
parseLink:: Parser MText
parseLink =
 do
  (_, s1) <- surround "[" Nothing "]" (many (isNot ']'))
  (_, s2) <- surround "(" Nothing ")" (many (isNot ')'))
  return $ Link s1 s2
-- ``
parseInlineCode:: Parser MText
parseInlineCode =
 do
  (s1, s2) <- surround "`" (Just '`') "`" (many (isNot '`'))
  return $ InlineCode (s1 ++ s2)
-- [^int]
parseFootNote:: Parser MText
parseFootNote = 
 do
  (_, s) <- surround "[^" Nothing "]" int
  ft <- parseFreeText
  _ <- parseLineEnd
  return $ FootNote s ft

parseMText:: Parser MText
parseMText = 
 parseItalic <|> parseBold <|> parseStrike <|> parseLink <|> parseInlineCode <|> parseFootNote

data Image = Image String String String deriving (Show, Eq)
-- ![alt text](URL "title")
parseSubImage:: Parser (String, String)
parseSubImage =
 do
  url <- many $ satisfy (not . isSpace)
  --To create a parser that consumes a character only if it's not a whitespace character.
  _ <- some space
  cap <- many $ isNot ')'
  return (url, cap)

parseImage:: Parser Image
parseImage =
 do
  (_, s1) <- surround "![" Nothing "]" (many (isNot ']'))
  (_, (s2, s3)) <- surround "(" Nothing ")" parseSubImage
  return $ Image s1 s2 s3

data Ref = Ref Int String deriving (Show, Eq)

parseRef:: Parser Ref
parseRef =
 do
  (_, i) <- surround "[^" Nothing "]:" int
  -- Tok skip space 
  s <- tok $ many (isNot '\n')
  return $ Ref i s
-- $ without parentheses


data FreeText = Eof 
-- the end of free text
  | TMText MText FreeText
  | TImage Image FreeText 
  | TChar Char FreeText
  | TRef Ref FreeText
  deriving (Show, Eq)


-- render 
renderFreeText::FreeText -> String
renderFreeText Eof = ""
renderFreeText (TMText m ft) = (renderMText m) ++ (renderFreeText ft)
renderFreeText (TChar c ft) = [c] ++ (renderFreeText ft)
renderFreeText _ = error "not impl"

parseFreeTextChar:: Parser FreeText
parseFreeTextChar = do 
  -- none of A parser that consumes a character if it is not one of the specified characters
 c <- noneof "*~_#[!~>`|\n"
 ft <- parseFreeText
 return $ TChar c ft

parseFreeTextMText:: Parser FreeText
parseFreeTextMText = do
 m <- parseMText
 ft <- parseFreeText
 return $ TMText m ft

parseFreeTextImage:: Parser FreeText
parseFreeTextImage = do
 img <- parseImage
 ft <- parseFreeText
 return $ TImage img ft

parseFreeTextRef:: Parser FreeText
parseFreeTextRef = do
 ref <- parseRef
 ft <- parseFreeText
 return $ TRef ref ft

-- Parses different types of elements that may occur in free text.
parseFreeText :: Parser FreeText
parseFreeText = parseFreeTextMText <|> parseFreeTextImage <|> parseFreeTextRef <|> parseFreeTextChar <|> pe
 where 
  pe = pure Eof

data Heading = H1 FreeText
 | H2 FreeText
 | H3 FreeText
 | H4 FreeText
 | H5 FreeText
 | H6 FreeText
 deriving (Show, Eq)
-- parse Headings 
 --NEED INLINE AND CHANGELINE
parseH1Alt:: Parser Heading
parseH1Alt =
 do
  h <- parseFreeText
  _ <- string "\n"
  _ <- inlineSpace
  _ <- parseMoreThan 2 (is '=')
  _ <- inlineSpace
  _ <- parseLineEnd
  return $ H1 h

parseH2Alt:: Parser Heading
parseH2Alt =
 do
  h <- parseFreeText
  _ <- string "\n"
  _ <- inlineSpace
  _ <- parseMoreThan 2 (is '-')
  _ <- inlineSpace
  _ <- parseLineEnd
  return $ H1 h

parseH1:: Parser Heading
parseH1 = do
 _ <- string "#"
 _ <- spaces1
 ft <- parseFreeText
 _ <- parseLineEnd
 return $ H1 ft

parseH2:: Parser Heading
parseH2 = do
 _ <- string "##"
 _ <- spaces1
 ft <- parseFreeText
 _ <- parseLineEnd
 return $ H2 ft

parseH3:: Parser Heading
parseH3 = do
 _ <- string "###"
 _ <- spaces1
 ft <- parseFreeText
 _ <- parseLineEnd
 return $ H3 ft

parseH4:: Parser Heading
parseH4 = do
 _ <- string "####"
 _ <- spaces1
 ft <- parseFreeText
 _ <- parseLineEnd
 return $ H4 ft
       
parseH5:: Parser Heading
parseH5 = do
 _ <- string "#####"
 _ <- spaces1
 ft <- parseFreeText
 _ <- parseLineEnd
 return $ H5 ft

parseH6:: Parser Heading
parseH6 = do
 _ <- string "######"
 _ <- spaces1
 ft <- parseFreeText
 _ <- parseLineEnd
 return $ H6 ft

parserHeading :: Parser Heading
parserHeading = parseH6 <|> parseH5 <|> parseH4 <|> parseH3 <|> parseH2 <|> parseH1 <|> parseH1Alt <|> parseH2Alt

data BlockQuote = BlockQuote FreeText deriving (Show, Eq)

parseBlockQuote:: Parser BlockQuote
--skips any leading spaces
parseBlockQuote = do
 _ <- tok (string ">")
 ft <- parseFreeText
 _ <- parseLineEnd
 return $ BlockQuote ft

data Code = Code String String deriving (Show, Eq)
--If the parser successfully matches a newline ('\n'), we proceed.
--If there is no newline (i.e., we are at the end of the file), then pe is used to handle this.
--The pe parser handles the case where the end of the line is also the end of the file.
parseLineEnd:: Parser String
parseLineEnd =
 do
  s <- many (isNot '\n')
  _ <- ((string "\n")  <|> pe)
  return s
 where
  pe = do
        _ <- eof
        return ""

parseCode :: Parser Code
parseCode = do
 do
  _ <- string "```"
  l <- parseLineEnd
  cs <- many $ (isNot '`')
  _ <- string "```"
  _ <- parseLineEnd

  return $ Code l cs

data ListItem  = ListItem Int Int FreeText (Maybe OrderList) deriving (Show, Eq)

data OrderList = OrderList [ListItem] deriving (Show, Eq)

parseListItemSub:: Maybe Int -> Bool -> Parser ListItem
parseListItemSub Nothing True =
 do
  ss <- spaces 
  _ <- string "1."
  ft <- parseFreeText
  _ <- parseLineEnd
  od <- parseOrderList (Just (length ss + 4))
  return $ ListItem (length ss) 1 ft (Just od)
--This variant parses subsequent items without a specific indentation level:
parseListItemSub Nothing False =
 do
  ss <- spaces 
  i <- int
  _ <- is '.'
  _ <- spaces1
  ft <- parseFreeText
  _ <- parseLineEnd
  od <- parseOrderList (Just (length ss + 4))
  return $ ListItem (length ss) i ft (Just od)
--This variant is used to parse the first item when a specific indentation level is provided:
parseListItemSub (Just pos) True =
 do
  _ <- string ss
  _ <- string "1."
  ft <- parseFreeText
  _ <- parseLineEnd
  od <- parseOrderList (Just (length ss + 4))
  return $ ListItem (length ss) 1 ft (Just od)
 where
  ss = [ ' '  | _  <- [1..pos]]

parseListItemSub (Just pos) False =
 do
  _ <- string ss
  i <- int
  _ <- is '.'
  _ <- spaces1
  ft <- parseFreeText
  _ <- parseLineEnd
  od <- parseOrderList (Just (length ss + 4))
  return $ ListItem (length ss) i ft (Just od)
 where
  ss = [ ' '  | _  <- [1..pos]]

parseListItemNoSub:: Maybe Int -> Bool -> Parser ListItem
parseListItemNoSub Nothing True =
 do
  ss <- spaces 
  _ <- string "1."
  ft <- parseFreeText
  _ <- parseLineEnd
  return $ ListItem (length ss) 1 ft Nothing

parseListItemNoSub Nothing False =
 do
  ss <- spaces 
  i <- int
  _ <- is '.'
  _ <- spaces1
  ft <- parseFreeText
  _ <- parseLineEnd
  return $ ListItem (length ss) i ft Nothing

parseListItemNoSub (Just pos) True =
 do
  _ <- string ss
  _ <- string "1."
  ft <- parseFreeText
  _ <- parseLineEnd
  return $ ListItem (length ss) 1 ft Nothing
 where
  ss = [ ' '  | _  <- [1..pos]]

parseListItemNoSub (Just pos) False =
 do
  _ <- string ss
  i <- int
  _ <- is '.'
  _ <- spaces1
  ft <- parseFreeText
  _ <- parseLineEnd
  return $ ListItem (length ss) i ft Nothing
 where
  ss = [ ' '  | _  <- [1..pos]]

parseListItem:: Maybe Int -> Bool -> Parser ListItem
parseListItem p f = (parseListItemSub p f) <|> (parseListItemNoSub p f)



parseOrderList:: Maybe Int -> Parser OrderList
parseOrderList pos = 
 do
  l1 <- parseListItem pos True
  ls <- many (parseListItem pos False)
  return $ OrderList (l1:ls)



data Table = Table [FreeText] [[FreeText]] deriving(Show, Eq)
-- This function ensures that the row ends correctly by consuming the final | and any trailing spaces before the end of the line.
parseRowEnd:: Parser [FreeText]
parseRowEnd =
 do
  _ <- string "|"
  _ <- inlineSpace
  _ <- (string "\n") <|> (eof >> return "")
  return []

parseCell::Parser FreeText
parseCell = 
 do
  _ <- string "|"
  ft <- parseFreeText
  return ft

parseMoreThan:: Int -> Parser a -> Parser [a]
parseMoreThan 0 p = many p
parseMoreThan n p =
 do
  v1 <- p
  vs <- parseMoreThan (n - 1) p
  return $ (v1:vs)


parseRestRow::Parser [FreeText] 
parseRestRow = parseRowEnd <|> rp
 where
  rp = do
        ft <- parseCell
        fts <- parseRestRow
        return (ft:fts)

parseRow:: Parser [FreeText]
parseRow =
 do
  c1 <- parseCell
  cs <- parseRestRow
  return (c1:cs)

parseTable::Parser Table
parseTable = do
 do
  r1 <- parseRow
  _ <- parseLineEnd
  rs <- many parseRow
  return $ Table r1 rs

testTable::String
testTable = unlines ls
 where
  ls = ["| Tables        | Are           | Cool  |", "| ------------- | ------------- | ----- |", "| here          | is            | data  |", "| here          | is            | data  |", "| here | is also | **bolded data** |"]

parseEmptyLine:: Parser ADTItem
parseEmptyLine = e1 <|> e2
 where
  e1 = do
        _ <- inlineSpace
        _ <- string "\n"
        return AEmptyLine
  e2 = do
        _ <- inlineSpace
        _ <- eof
        return AEmptyLine

parseADTFreeText:: Parser FreeText
parseADTFreeText =
 do
  ft <- parseFreeText
  _ <- parseLineEnd
  return ft



markdownItemParser :: Parser ADTItem
markdownItemParser =
  parseEmptyLine
  <|>
  (AOrderList <$> parseOrderList Nothing)
  <|>
  (ATable <$> parseTable)
  <|>
  (AHead  <$> parserHeading)
  <|>
  (ACode <$> parseCode)
  <|>
  (AModifiter <$> parseMText)
  <|>
  (AImage <$> parseImage)
  <|> 
  (ABlockQuote <$> (some parseBlockQuote))
  <|>
  (ARef <$> parseRef)
  <|>
  (AFreeText <$> parseADTFreeText)

markdownParser :: Parser ADT
markdownParser = peof <|> padt
 where
  peof = do
          _ <- eof
          return $ ADT []
  padt = do
          i <- markdownItemParser
          (ADT is) <- markdownParser
          return $ ADT (i:is)

surround:: String -> Maybe Char -> String -> Parser a -> Parser (String, a)
surround l Nothing r p =
 do
  _ <- string l
  v <- p
  _ <- string r
  return ("", v)

surround l (Just c) r p =
 do
  _ <- string l
  cs <- many (is c)
  v <- p
  _ <- string r
  return (cs, v)

getTime :: IO String
getTime = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S" <$> getCurrentTime

prefix::Maybe String -> String
prefix Nothing = unlines s
 where
  s = [
    "<!DOCTYPE html>", 
    "<html lang=\"en\">",
    "<head>",
    "<meta charset=\"UTF-8\">",
    "<title>Test</title>",
    "</head>",
    "<body>"]

prefix (Just t) = unlines s
 where
  s = [
    "<!DOCTYPE html>", 
    "<html lang=\"en\">",
    "<head>",
    "<meta charset=\"UTF-8\">",
    "<title>" ++ t ++"</title>",
    "</head>",
    "<body>"]

join::[String] -> String
join = foldl (++) ""

postfix::String
postfix = unlines s
 where
  s = [
   "</body>",
   "</html>"]

renderMText:: MText -> String
renderMText (Italic s) = join ["<em>", s ,"</em>"]
renderMText (Bold s) = join ["<strong>", s ,"</strong>"]
renderMText (Strike s) = join ["<del>", s ,"</del>"]
renderMText (Link s1 s2) = join ["<a href=\"", s1, "\">", s2, "</a>"]
renderMText (InlineCode s) = join ["<code>", s ,"</code>"]
renderMText (FootNote i s) = join [ "<p id=\"#ref", show i, "\">", renderFreeText s, "</p>"]

renderImage:: Image -> String
renderImage (Image a b c) = join s
 where
  s = ["<img src=\"", b,  "\" ", "alt=\"", a, "\" ", "title=", c, ">"]

renderBlockQuote:: BlockQuote -> String
renderBlockQuote (BlockQuote ft) = join ["<p>", renderFreeText ft ,"</p>"]

renderCode:: Code -> String
renderCode (Code s1 s2) = join content
 where 
  content = ["<code class=\"language-", s1, "\">", s2, "</code>"]

renderHeading:: Heading -> String
renderHeading (H1 ft) = join ["<h1>", renderFreeText ft, "</h1>"]
renderHeading (H2 ft) = join ["<h2>", renderFreeText ft, "</h2>"]
renderHeading (H3 ft) = join ["<h3>", renderFreeText ft, "</h3>"]
renderHeading (H4 ft) = join ["<h4>", renderFreeText ft, "</h4>"]
renderHeading (H5 ft) = join ["<h5>", renderFreeText ft, "</h5>"]
renderHeading (H6 ft) = join ["<h6>", renderFreeText ft, "</h6>"]

renderListItem:: ListItem -> String
renderListItem (ListItem _ n ft Nothing) = join ["<li>", renderFreeText ft ,"</li>"]
renderListItem (ListItem _ n ft (Just od)) = join ["<li>", renderFreeText ft ,"</li>\n", renderOrderList od]

renderOrderList:: OrderList -> String
renderOrderList (OrderList ls) = unlines ["<ol>", unlines (map renderListItem ls)  ,"</ol>"]

renderTable:: Table -> String
renderTable (Table h b) = unlines ["<table>",renderHead h, renderBody b, "</table>"]
 where
  renderHeadCell s = join ["<th>", renderFreeText s, "</th>"]
  renderBodyCell s = join ["<td>",renderFreeText s, "</td>"]
  renderBodyRow s = join ["<tr>", "\n", unlines (map renderBodyCell s)   ,"</tr>"]
  renderHead hs = join ["<thread>\n<tr>", "\n", unlines (map renderHeadCell hs)   ,"</tr>\n</thread>"]
  renderBody body = join ["<tbody>", "\n", unlines (map renderBodyRow body)  ,"</toby>"]


renderADTItem:: ADTItem -> String
renderADTItem (AModifiter m) = join ["<p>", renderMText m, "</p>"]
renderADTItem (AImage m) = join res
 where
  res = ["<p>", renderImage m, "</p>"]
renderADTItem (ABlockQuote bs) = join ["<blockquote>", "\n", unlines (map renderBlockQuote bs)  ,"</blockquote>"]
renderADTItem (ACode code) = unlines ["<pre>", renderCode code ,"</pre>"]
renderADTItem AEmptyLine = ""
renderADTItem (AFreeText  ft) = join ["<p>", renderFreeText ft, "</p>"]
renderADTItem (AHead  h) = renderHeading h
renderADTItem (AOrderList  od) = renderOrderList od
renderADTItem (ATable  tb) = renderTable tb

renderADTItem _ = "IMPLEMENT_THIS"

renderADT:: ADT -> String 
renderADT (ADT as) = unlines (map renderADTItem as)


convertADTHTML :: ADT -> String
convertADTHTML a = unlines [prefix Nothing, content, postfix]
 where
  content = renderADT a

convertADTHTMLTitle :: Maybe String -> ADT -> String
convertADTHTMLTitle t a = unlines [prefix t, content, postfix]
 where
  content = renderADT a

