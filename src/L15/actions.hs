import Data.Traversable (for)
import Data.Char (toUpper)

main :: IO ()
main = printReversedLine


greetUser :: IO ()
greetUser = do
    putStrLn "Wie heissen Sie? "
    name <- getLine
    putStrLn ("Hallo " ++ name)

printReversedLine :: IO ()
printReversedLine = do
    putStrLn "Input a String"
    input <- getLine
    putStrLn (reverse input)

writeNumberedLines :: FilePath -> [String] -> IO ()
writeNumberedLines path ls = writeFile path (unlines numbered)
  where
    numbered = [show n ++ ": " ++ l | (n, l) <- zip [1 ..] ls]

-- Aufgabe 8-4
-- Datei einlesen (Action), Wörter zählen (pure), Ergebnis wieder in IO verpacken
countWordsInFile :: FilePath -> IO Int
countWordsInFile path = do
  content <- readFile path            -- Action: Text lesen und aus der IO-Box auspacken
  return (length (words content))     -- pure rechnen, mit return wieder in IO verpacken

-- Aufgabe 8-5
-- Schleife = Rekursion: am Ende des do-Blocks ruft sich die Action selbst wieder auf
echoUntilQuit :: IO ()
echoUntilQuit = do
  input <- getLine
  if input == "quit"
    then return ()                    -- Basisfall: nichts mehr tun, Schleife endet
    else do
      putStrLn (map toUpper input)
      echoUntilQuit                   -- rekursiver Aufruf: nächste Eingabe lesen

-- Aufgabe 8-6
-- mapM wendet die Action readFile auf jeden Pfad an und sammelt alle Ergebnisse in einer Liste
mergeFiles :: [FilePath] -> FilePath -> IO ()
mergeFiles sources target = do
  contents <- mapM readFile sources   -- [FilePath] -> IO [String], ausgepackt: [String]
  writeFile target (concat contents)  -- alle Texte aneinanderhängen und einmal schreiben