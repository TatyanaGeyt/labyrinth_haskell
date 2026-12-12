module Visualization (showLabyrinth) where

import Control.Exception (bracket)
import Data.List (intercalate, partition)
import qualified Data.Text as Text
import Foreign.C.Types (CInt(CInt), CUInt(CUInt))
import Foreign.Ptr (Ptr, nullPtr)
import Graphics.UI.Gtk
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (hClose, openTempFile)
import System.IO.Error (catchIOError)
import System.Process (readProcess)

import Labyrinth (Labyrinth, Passage, blocks, passageEnds, describe)

-- создаёт объект приложения GTK
foreign import ccall "gtk_application_new"
  newApplication :: Ptr () -> CUInt -> IO (Ptr ())

-- регистрирует приложение в системе перед показом окна
foreign import ccall "g_application_register"
  registerApplication :: Ptr () -> Ptr () -> Ptr () -> IO CInt

-- освобождает ссылку на приложение GTK после закрытия окна
foreign import ccall "g_object_unref"
  releaseApplication :: Ptr () -> IO ()

-- описывает проход для Graphviz и помечает засыпанный проход красным пунктиром
edge :: [Passage] -> Passage -> String
edge removed p = show a ++ " -- " ++ show b ++
      (if p `elem` removed then " [color=\"#bb373a\", style=dashed]" else "") ++ ";"
  where (a, b) = passageEnds p

-- составляет описание всей схемы для Graphviz
-- Порядок и концы рёбер постоянны: выбор варианта меняет только стиль линий.
graphDescription :: Labyrinth -> [Passage] -> String
graphDescription passages removed = unlines $
  [ "graph labyrinth {"
  , "  graph [rankdir=LR, bgcolor=white, pad=0.25, nodesep=0.45, dpi=110];"
  , "  node [style=filled, fillcolor=\"#f0f5f8\", color=\"#526778\", fontname=\"Helvetica\"];"
  , "  edge [color=\"#526778\", penwidth=2];"
  , "  { rank=min; \"IN\" [fillcolor=\"#b4e5cf\"]; }"
  , "  { rank=max; \"OUT\" [fillcolor=\"#ffe0a6\"]; }"
  ] ++ map (edge removed) passages ++ ["}"]

-- составляет подпись варианта для выпадающего списка
caption :: [Passage] -> String
caption [] = "Все проходы открыты"
caption removed = "Засыпать " ++ intercalate " + " (map describe removed)

-- находит параллельные проходы между одними и теми же комнатами в любом направлении
parallelTo :: Passage -> Passage -> Bool
parallelTo p q = passageEnds q == (a, b) || passageEnds q == (b, a)
  where (a, b) = passageEnds p

-- добавляет отдельный пункт для просмотра каждого из параллельных проходов
parallelPreviews :: Labyrinth -> [(String, [Passage])]
parallelPreviews [] = []
parallelPreviews (p : rest) = previews ++ parallelPreviews others
  where
    (parallel, others) = partition (parallelTo p) rest
    previews
      | null parallel = []
      | otherwise = [("Проверить " ++ describe q ++ " (" ++ show i ++ " из " ++ show total ++ ")", [q])
                    | (i, q) <- zip [1 :: Int ..] (p : parallel)]
    total = 1 + length parallel

-- строит схему выбранного варианта и обновляет картинку и подпись в окне
showVariant :: FilePath -> Image -> Label -> Labyrinth -> [Passage] -> IO ()
showVariant path image status passages removed = do
  _ <- readProcess "dot" ["-Tpng", "-o", path] (graphDescription passages removed)
  pixbuf <- pixbufNewFromFile path
  imageSetFromPixbuf image pixbuf
  labelSetText status (if blocks passages removed then "Пути до OUT нет."
                       else "Путь от IN до OUT открыт.")

-- убирает прежнюю картинку и показывает ошибку построения схемы
reportError :: Image -> Label -> IOError -> IO ()
reportError image status err = do
  imageClear image
  labelSetText status ("Не удалось построить схему: " ++ show err)

-- открывает окно с исходной схемой и обрабатывает выбор варианта
showWindow :: Labyrinth -> [[Passage]] -> IO ()
showWindow passages cuts = do
  temp <- getTemporaryDirectory
  bracket (openTempFile temp "labyrinth.png") (removeFile . fst) $ \(path, file) -> do
    hClose file
    window <- windowNew
    set window [windowTitle := "Лабиринт", windowDefaultWidth := 860,
                windowDefaultHeight := 480, containerBorderWidth := 14]

    column <- vBoxNew False 10
    containerAdd window column
    choices <- comboBoxNewText
    mapM_ (comboBoxAppendText choices . Text.pack . fst) variants
    boxPackStart column choices PackNatural 0

    image <- imageNew
    scroll <- scrolledWindowNew Nothing Nothing
    containerAdd scroll image
    boxPackStart column scroll PackGrow 0
    status <- labelNew (Nothing :: Maybe String)
    boxPackStart column status PackNatural 0

    comboBoxSetActive choices 0
    showVariant path image status passages []
    _ <- on choices changed $ do
      index <- comboBoxGetActive choices
      case drop index variants of
        (_, removed) : _ | index >= 0 ->
          showVariant path image status passages removed `catchIOError` reportError image status
        _ -> pure ()
    _ <- on window objectDestroy mainQuit
    widgetShowAll window
    windowPresent window
    mainGUI
  where
    variants = [(caption cut, cut) | cut <- [] : cuts] ++ parallelPreviews passages

-- запускает GTK, регистрирует приложение и открывает окно лабиринта
showLabyrinth :: Labyrinth -> [[Passage]] -> IO ()
showLabyrinth passages cuts = do
  _ <- initGUI
  bracket (newApplication nullPtr 0) releaseApplication $ \app -> do
    registered <- registerApplication app nullPtr nullPtr
    if registered == 0 then ioError (userError "GTK не удалось запустить приложение.")
                       else showWindow passages cuts
