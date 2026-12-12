module Main (main) where

import Data.List (intercalate, partition)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO.Error (catchIOError)

import Labyrinth (
  Passage, 
  parseLabyrinth, 
  findSingleCuts, 
  findPairCuts, 
  describe
)
import Visualization (showLabyrinth)

-- выводит количество найденных вариантов и перечисляет проходы в каждом
printCuts :: String -> [[Passage]] -> IO ()
printCuts title cuts = do
  putStrLn (title ++ " — вариантов: " ++ show (length cuts))
  mapM_ (putStrLn . intercalate " + " . map describe) cuts

-- читает лабиринт, выводит ответы и открывает окно, если указан флаг --gtk
run :: [String] -> IO ()
run args =
  if args == ["--help"] || args == ["-h"]
    then putStrLn "Запуск: labyrinth [ФАЙЛ] [--gtk]\nБез файла лабиринт читается из стандартного ввода."
  else if any (/= "--gtk") flags then die "Неизвестный параметр. Используйте --help для справки."
  else do
    input <- case files of
      []     -> getContents
      [path] -> readFile path
      _      -> die "Можно указать только один входной файл."
    case parseLabyrinth input of
      Left message -> die message
      Right passages -> do
        printCuts "Один проход" singles
        printCuts "Два прохода" pairs
        if "--gtk" `elem` flags
          then showLabyrinth passages (singles ++ pairs)
          else pure ()
        where
          singles = findSingleCuts passages
          pairs = findPairCuts passages
  where
    (flags, files) = partition (\arg -> take 1 arg == "-") args

-- запускает программу и выводит сообщение при ошибке ввода или вывода
main :: IO ()
main = catchIOError (getArgs >>= run) (die . show)
