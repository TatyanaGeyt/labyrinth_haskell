module Labyrinth (
  Passage,
  Labyrinth,
  parseLabyrinth,
  findSingleCuts,
  findPairCuts,
  blocks,
  passageEnds,
  describe
) where

import Data.List (intercalate, tails)
import Text.Read (readMaybe)

-- Внутреннее представление ------------------------------------------------

-- Номер нужен, чтобы различать параллельные проходы (кратные рёбра)
data Passage = Passage { number :: Int, start :: String, end :: String }
               deriving (Eq, Show)

type Labyrinth = [Passage]

-- возвращает имена комнат на обоих концах прохода (нужна в визуализации)
passageEnds :: Passage -> (String, String)
passageEnds p = (start p, end p)

-- записывает проход в виде <комната начала>-<комната конца> (нужна в визуализации)
describe :: Passage -> String
describe p = start p ++ "-" ++ end p

-- парсинг входной строки с лабиринтом -------------------------------------

-- окружает скобку пробелами и заменяет запятую или точку с запятой пробелом
spaceAroundBracket :: Char -> String
spaceAroundBracket c
  | c `elem` "()[]{}" = [' ', c, ' ']
  | c `elem` ",;"     = " "
  | otherwise         = [c]

-- хранит пары открывающих и закрывающих скобок
brackets :: [(String, String)]
brackets = [("(", ")"), ("[", "]"), ("{", "}")]

-- проверяет имя комнаты и приводит числовой номер к обычной записи
roomName :: String -> Maybe String
roomName "IN"  = Just "IN"
roomName "OUT" = Just "OUT"
roomName name = case readMaybe name :: Maybe Integer of
  Just n  -> Just (show n)
  Nothing -> Nothing

-- Из четырёх слов «( IN 1 )» делаем строку «("IN","1")».
-- Конец списка — пустой ввод или закрывающая скобка внешней обёртки.
formatPairs :: [String] -> [String] -> Maybe [String]
formatPairs ending tokens | tokens == ending = Just []
formatPairs ending (left : a : b : right : rest)
  | (left, right) `elem` brackets =
      case (roomName a, roomName b, formatPairs ending rest) of
        (Just x, Just y, Just more) -> Just (pair:more)
          where pair = "(" ++ show x ++ "," ++ show y ++ ")"
        _ -> Nothing
formatPairs _ _ = Nothing

-- ((IN 1) (1 OUT)) превращается в [("IN","1"),("1","OUT")].
readPairs :: String -> Maybe [(String, String)]
readPairs input =
  case formatted of
    Just pairs -> readMaybe ("[" ++ intercalate "," pairs ++ "]")
    -- intercalate "," pairs конкатинирует строки из pairs, разделяя их запятыми
    -- readMaybe читает получившийся текст как значение типа [(String, String)]
    Nothing -> Nothing
  where
    tokens = words (concatMap spaceAroundBracket input)
    formatted = case tokens of
      -- внешние скобки
      openingBracket : rest@(first : _) | first `elem` ["(", "[", "{"] ->
        -- для найденной открывающей скобки находим закрывающую в brackets
        case lookup openingBracket brackets of
          Just closingBracket -> formatPairs [closingBracket] rest
          Nothing -> Nothing
      _ -> formatPairs [] tokens

-- поиск нужных путей -------------------------------------------------------

-- ищет список комнат, в которые можно попасть из room за один проход
neighbors :: Labyrinth -> String -> [String]
neighbors passages room = [end p | p <- passages, start p == room]
                       ++ [start p | p <- passages, end p == room]

-- ищет OUT среди комнат, доступных для обхода, пропуская уже посещённые комнаты из seen
visit :: Labyrinth -> [String] -> [String] -> Bool
visit _ _ [] = False
visit passages seen (room : rest)
  | room == "OUT"    = True
  | room `elem` seen = visit passages seen rest
  | otherwise        = visit passages (room : seen) (neighbors passages room ++ rest)

-- проверяет, можно ли дойти от IN до OUT по заданным проходам
canReachExit :: Labyrinth -> Bool
canReachExit passages = visit passages [] ["IN"]

-- проверяет, исчезнет ли путь от IN до OUT, если засыпать проходы из removed
blocks :: Labyrinth -> [Passage] -> Bool
blocks passages removed = not (canReachExit [p | p <- passages, p `notElem` removed])


-- находит проходы, каждый из которых в одиночку перекрывает путь к выходу
findSingleCuts :: Labyrinth -> [[Passage]]
findSingleCuts passages =
  filter (blocks passages) singles
  where
    singles = [[p] | p <- passages]

-- находит пары, в которых для перекрытия пути нужно засыпать оба прохода (пары без повторений)
findPairCuts :: Labyrinth -> [[Passage]]
findPairCuts passages =
  filter (blocks passages) pairs
  where
    candidates = [p | p <- passages, not (blocks passages [p])]
    pairs = [[p, q] | (p:rest) <- tails candidates, q <- rest]
    -- если добавить вообще все варианты
    -- pairs = [[p, q] | p : rest <- tails passages, q <- rest]

-- парсит лабиринт: читает проходы из строки, нумерует их
-- проверяет, что исходный лабиринт сам по себе проходим
parseLabyrinth :: String -> Either String Labyrinth
parseLabyrinth input =
  case readPairs input of
    Just pairs | not (null pairs) ->
      if canReachExit passages
        then Right passages
        else Left "В исходном лабиринте нет пути от IN до OUT."
      where passages = [Passage { number = i, start = a, end = b } | (i, (a, b)) <- zip [1..] pairs]
    _ -> Left "Синтаксическая ошибка."
