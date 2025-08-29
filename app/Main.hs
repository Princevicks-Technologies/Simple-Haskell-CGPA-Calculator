{-# LANGUAGE LambdaCase #-}
module Main where

import System.IO
import System.Directory (doesFileExist)
import Data.Char (toUpper, isSpace)
import Data.List (intercalate)

-- ======================
-- Data and GPA Functions
-- ======================
data Course = Course
  { code  :: String
  , units :: Int
  , grade :: Char
  } deriving (Eq, Show)

mkGrade :: String -> Maybe Char
mkGrade s =
  case dropWhile isSpace s of
    []    -> Nothing
    (c:_) -> let g = toUpper c
             in if g `elem` ['A','B','C','D','E','F'] then Just g else Nothing

pointsFor :: Char -> Int
pointsFor g = case toUpper g of
  'A' -> 5; 'B' -> 4; 'C' -> 3; 'D' -> 2; 'E' -> 1; _ -> 0

points :: Course -> Int
points c = units c * pointsFor (grade c)

computeGPA :: [Course] -> Maybe (Double, Int, Int)
computeGPA [] = Nothing
computeGPA cs =
  let tu = sum (map units cs)
      tp = sum (map points cs)
  in if tu == 0 then Nothing else Just (fromIntegral tp / fromIntegral tu, tu, tp)

showCourse :: Course -> String
showCourse c =
  code c ++ " | units: " ++ show (units c)
          ++ " | grade: " ++ [grade c]
          ++ " | points: " ++ show (points c)

-- ======================
-- CSV helpers
-- ======================
toCSV :: Course -> String
toCSV c = intercalate "," [code c, show (units c), [grade c]]

fromCSV :: String -> Either String Course
fromCSV line =
  case splitComma line of
    [c,u,g] ->
      case reads u of
        [(n,"")] ->
          case mkGrade g of
            Just gr -> Right (Course (trim c) n gr)
            Nothing -> Left $ "Bad grade: " ++ g
        _ -> Left $ "Bad units: " ++ u
    _ -> Left $ "Expected 3 fields (code,units,grade): " ++ line

fromCSVMany :: [String] -> ([String],[Course])
fromCSVMany = foldr step ([],[])
  where
    step ln (errs, cs) =
      case fromCSV ln of
        Left e  -> (e:errs, cs)
        Right c -> (errs, c:cs)

splitComma :: String -> [String]
splitComma s = go s "" []
  where
    go [] acc accs = accs ++ [acc]
    go (',':xs) acc accs = go xs "" (accs ++ [acc])
    go (x:xs) acc accs   = go xs (acc ++ [x]) accs

-- ======================
-- Main Program
-- ======================
main :: IO ()
main = do
  hSetBuffering stdout NoBuffering
  putStrLn "=== GPA Calculator (Haskell) ==="
  loop []

loop :: [Course] -> IO ()
loop courses = do
  putStrLn ""
  putStrLn "Menu:"
  putStrLn " 1) Add course"
  putStrLn " 2) List courses"
  putStrLn " 3) Compute GPA"
  putStrLn " 4) Save to CSV"
  putStrLn " 5) Load from CSV"
  putStrLn " 6) Quit"
  putStr   "Choose [1-6]: "
  getLine >>= \case
    "1" -> addFlow
    "2" -> listFlow
    "3" -> gpaFlow
    "4" -> saveFlow
    "5" -> loadFlow
    "6" -> putStrLn "Bye!"
    _   -> putStrLn "Invalid choice" >> loop courses
  where
    addFlow = do
      code  <- prompt "Course code: "
      unitS <- prompt "Units: "
      gradeS<- prompt "Grade [A-F]: "
      case reads (trim unitS) of
        [(u,"")] -> case mkGrade (map toUpper gradeS) of
          Just g  -> loop (courses ++ [Course (map toUpper (trim code)) u g])
          Nothing -> putStrLn "Invalid grade" >> loop courses
        _ -> putStrLn "Units must be an integer" >> loop courses

    listFlow = putStrLn (unlines (map showCourse courses)) >> loop courses

    gpaFlow =
      case computeGPA courses of
        Nothing -> putStrLn "No courses yet." >> loop courses
        Just (gp, tu, tp) -> do
          putStrLn $ "Total Units: " ++ show tu
          putStrLn $ "Total Points: " ++ show tp
          putStrLn $ "GPA: " ++ showFF gp
          loop courses

    saveFlow = do
      path <- prompt "CSV file to save: "
      writeFile path (unlines (map toCSV courses))
      putStrLn "Saved."
      loop courses

    loadFlow = do
      path <- prompt "CSV file to load: "
      exist <- doesFileExist path
      if not exist then putStrLn "File not found." >> loop courses
      else do
        raw <- lines <$> readFile path
        let (errs, cs) = fromCSVMany raw
        mapM_ (putStrLn . ("CSV error: "++)) errs
        putStrLn $ "Loaded " ++ show (length cs) ++ " courses."
        loop cs

-- ======================
-- Utils
-- ======================
prompt :: String -> IO String
prompt s = putStr s >> hFlush stdout >> getLine

trim :: String -> String
trim = f . f where f = reverse . dropWhile isSpace

showFF :: Double -> String
showFF x =
  let s = show (fromInteger (round (x * 100)) / 100 :: Double)
  in if '.' `elem` s
        then let (a,b) = break (=='.') s in a ++ take 3 b
        else s
