module Main where

import Data.Char (isAlphaNum, isSpace)
import System.IO (IOMode(..), hFlush, hGetContents, hPutStr, hSetEncoding, openFile, stdin, stdout, utf8, withFile)
import Text.Read (readMaybe)

newtype Symbol = Symbol { unSymbol :: Char }
  deriving (Eq, Show)

newtype WordToken = WordToken { unWord :: [Symbol] }
  deriving (Eq, Show)

newtype Punctuation = Punctuation { unPunct :: Symbol }
  deriving (Eq, Show)

data Token
  = TWord WordToken
  | TPunct Punctuation
  | TSpace
  deriving (Eq, Show)

newtype Sentence = Sentence { unSentence :: [Token] }
  deriving (Eq, Show)

newtype Text = Text { unText :: [Sentence] }
  deriving (Eq, Show)

normalizeSpaces :: String -> String
normalizeSpaces = unwords . words

isWordChar :: Char -> Bool
isWordChar c = isAlphaNum c || c == '_' || c == '\'' || c == '-'

tokenize :: String -> [Token]
tokenize [] = []
tokenize (c:cs)
  | isSpace c    = TSpace : tokenize cs
  | isWordChar c =
      let (w, rest) = span isWordChar (c:cs)
      in TWord (WordToken (map Symbol w)) : tokenize rest
  | otherwise    = TPunct (Punctuation (Symbol c)) : tokenize cs

isSentenceEnd :: Token -> Bool
isSentenceEnd (TPunct (Punctuation (Symbol c))) = c `elem` ".!?"
isSentenceEnd _                                 = False

splitSentences :: [Token] -> [Sentence]
splitSentences [] = []
splitSentences ts =
  let trimmed = dropWhile (== TSpace) ts
  in if null trimmed
       then []
       else let (body, rest) = break isSentenceEnd trimmed
            in case rest of
                 []       -> [Sentence body]
                 (p:more) ->
                   let (extraPunct, next) = span isSentenceEnd more
                   in Sentence (body ++ (p : extraPunct)) : splitSentences next

parseText :: String -> Text
parseText = Text . splitSentences . tokenize . normalizeSpaces

renderToken :: Token -> String
renderToken (TWord (WordToken syms))          = map unSymbol syms
renderToken (TPunct (Punctuation (Symbol c))) = [c]
renderToken TSpace                            = " "

renderSentence :: Sentence -> String
renderSentence (Sentence ts) = concatMap renderToken ts

renderText :: Text -> String
renderText (Text ss) = unwords (map renderSentence ss)

replaceInSentence :: Int -> String -> Sentence -> Sentence
replaceInSentence targetLen replacement (Sentence ts) = Sentence (map replaceTok ts)
  where
    repWord = TWord (WordToken (map Symbol replacement))
    replaceTok tok@(TWord (WordToken syms))
      | length syms == targetLen = repWord
      | otherwise                = tok
    replaceTok tok = tok

replaceInText :: Int -> Int -> String -> Text -> Text
replaceInText sentenceIdx targetLen replacement (Text ss) =
  Text [ if i == sentenceIdx then replaceInSentence targetLen replacement s else s
       | (i, s) <- zip [1..] ss
       ]

trim :: String -> String
trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse

prompt :: String -> IO String
prompt text = putStr text >> hFlush stdout >> getLine

promptStr :: String -> String -> IO String
promptStr label defVal = do
  s <- trim <$> prompt label
  return $ if null s then defVal else s

promptInt :: String -> Int -> (Int -> Bool) -> String -> IO Int
promptInt label defVal valid errMsg = do
  s <- trim <$> prompt label
  if null s
    then return defVal
    else case readMaybe s of
      Just val | valid val -> return val
      _ -> putStrLn ("  " ++ errMsg) >> promptInt label defVal valid errMsg

readUtf8File :: FilePath -> IO String
readUtf8File path = do
  h <- openFile path ReadMode
  hSetEncoding h utf8
  hGetContents h

writeUtf8File :: FilePath -> String -> IO ()
writeUtf8File path content =
  withFile path WriteMode $ \h -> do
    hSetEncoding h utf8
    hPutStr h content

main :: IO ()
main = do
  hSetEncoding stdin utf8
  hSetEncoding stdout utf8

  putStrLn "=== Обробка тексту підручника з програмування ==="
  putStrLn "(Натисніть Enter для значення за замовчуванням)\n"

  filePath <- promptStr "Шлях до вхідного файлу [textbook.txt]: " "textbook.txt"
  raw <- readUtf8File filePath

  let parsed@(Text sentences) = parseText raw
      total = length sentences

  if total == 0
    then putStrLn "Файл порожній або не містить речень."
    else do
      putStrLn "\n--- Знайдені речення (після нормалізації пробілів) ---"
      mapM_ (\(i, s) -> putStrLn $ show i ++ ") " ++ renderSentence s) (zip [1 :: Int ..] sentences)

      putStrLn ""
      sIdx    <- promptInt ("Номер речення (1.." ++ show total ++ ") [1]: ") 1 (\n -> n >= 1 && n <= total) "Некоректний номер речення."
      wLen    <- promptInt "Довжина слів для заміни [4]: " 4 (> 0) "Довжина має бути > 0."
      repl    <- promptStr "Підрядок для заміни [***]: " "***"
      outPath <- promptStr "Шлях до вихідного файлу [output.txt]: " "output.txt"

      let updated@(Text updatedSentences) = replaceInText sIdx wLen repl parsed
          targetUpdated = updatedSentences !! (sIdx - 1)
          resultText    = renderText updated

      writeUtf8File outPath resultText

      putStrLn "\n--- Змінене речення ---"
      putStrLn (renderSentence targetUpdated)

      putStrLn "\n--- Повний оновлений текст ---"
      putStrLn resultText
      putStrLn $ "\nРезультат збережено у файл: " ++ outPath