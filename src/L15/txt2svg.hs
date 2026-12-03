{-# LANGUAGE GADTs #-}

import Control.Exception (IOException, try)
import System.FilePath (replaceExtension)
import Text.Read (readMaybe)

-- ************* AUFGABE 8-7 *************
-- Textdatei mit Koordinaten -> SVG-Grafik mit einem Polygon.
-- Aufbau: ganz aussen eine Action (txt2svg), die nur das IO macht.
-- Alles Rechnen (Viewbox, SVG-Text) passiert in Pure Functions weiter unten.

main :: IO ()
main = txt2svg

txt2svg :: IO ()
txt2svg = do
  -- 1. Benutzereingabe
  putStrLn "Pfad der Koordinatendatei?"
  input <- getLine
  let inPath = filter (/= '"') input -- Anführungszeichen von "Als Pfad kopieren" entfernen
      outPath = replaceExtension inPath "svg" -- gleiches Verzeichnis, Endung .svg

  -- 2a. Datei lesen, Fehler falls nicht gefunden
  readResult <- try (readFile inPath) :: IO (Either IOException String)
  case readResult of
    Left err -> putStrLn ("Fehler beim Lesen der Datei: " ++ show err)
    Right content ->
      -- 2b. Inhalt in Vektoren umwandeln, Fehler falls ungültig
      case readCoordinates content of
        Left err -> putStrLn ("Fehler in den Koordinaten: " ++ err)
        Right [] -> putStrLn "Fehler: die Datei enthaelt keine Koordinaten"
        Right vectors -> do
          -- 3. + 4. SVG erzeugen und speichern
          writeFile outPath (toSvg vectors)
          putStrLn (outPath ++ " erstellt (" ++ show (length vectors) ++ " Punkte)")

-- ---------------------------------------------------------------------
-- Pure Functions: Viewbox und SVG-Text berechnen
-- ---------------------------------------------------------------------

-- Ganzes SVG-Dokument als Text
toSvg :: [Vector] -> String
toSvg vectors =
  unlines
    [ "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"" ++ viewBox vectors ++ "\">",
      "  <polygon points=\"" ++ points vectors ++ "\" fill=\"steelblue\" />",
      "</svg>"
    ]

-- Viewbox = kleinstes Rechteck um alle Punkte: "minX minY breite hoehe"
viewBox :: [Vector] -> String
viewBox vectors = unwords (map show [minX, minY, maxX - minX, maxY - minY])
  where
    xs = [x | Vector x _ <- vectors]
    ys = [y | Vector _ y <- vectors]
    minX = minimum xs
    maxX = maximum xs
    minY = minimum ys
    maxY = maximum ys

-- Punkte im SVG-Format: "x1,y1 x2,y2 x3,y3 ..."
points :: [Vector] -> String
points vectors = unwords [show x ++ "," ++ show y | Vector x y <- vectors]

-- ---------------------------------------------------------------------
-- Aus den vorherigen Übungen übernommen
-- ---------------------------------------------------------------------

data Vector where
  Vector :: Double -> Double -> Vector
  deriving (Show)

-- Aufgabe 7-1 (src/L13/readCoordinates.hs)
readCoordinates :: String -> Either String [Vector]
readCoordinates input =
  case parseNumbers (words input) of
    Left err -> Left err
    Right numbers -> toVectors numbers

parseNumbers :: [String] -> Either String [Double]
parseNumbers ws
  | null invalid = Right [x | Just x <- parsed]
  | otherwise = Left ("Keine gueltigen Zahlen: " ++ unwords invalid)
  where
    parsed = map readMaybe ws :: [Maybe Double]
    invalid = [w | (w, Nothing) <- zip ws parsed]

toVectors :: [Double] -> Either String [Vector]
toVectors nums
  | odd (length nums) = Left ("Ungerade Anzahl Werte (" ++ show (length nums) ++ "), keine vollstaendigen Paare")
  | otherwise = Right (pairUp nums)

pairUp :: [Double] -> [Vector]
pairUp (x : y : rest) = Vector x y : pairUp rest
pairUp _ = []
