module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)
import TypeTrace.AST
import TypeTrace.Infer (inferSource)
import TypeTrace.Json (encodeResult)
import TypeTrace.Pretty (prettyRule)

usage :: String
usage = unlines
  [ "TypeTrace — Interactive Hindley-Milner (Algorithm W) Type Inference Debugger"
  , ""
  , "Usage:"
  , "  typetrace infer <expr>          Infer type and print summary"
  , "  typetrace trace <expr>          Infer type and print full step-by-step trace"
  , "  typetrace json  <expr>          Output full inference trace as JSON"
  , "  typetrace file  <path>          Infer every non-empty expression line in a file"
  , "  typetrace --help                Show this help text"
  ]

printStep :: TraceStep -> IO ()
printStep s = do
  let indent = replicate (tsDepth s * 2) ' '
      badge  = "[" ++ prettyRule (tsRule s) ++ "]"
      tag    = if tsIsError s then " !" else ""
  putStrLn $ padLeft 3 (show (tsIndex s)) ++ " " ++ indent ++ badge ++ tag ++ " " ++ tsMessage s

padLeft :: Int -> String -> String
padLeft n s = replicate (max 0 (n - length s)) ' ' ++ s

runInferCLI :: Bool -> String -> IO ()
runInferCLI showTrace src = do
  let res = inferSource src
  putStrLn $ "Expression : " ++ src
  if irOk res
    then do
      case irType res of
        Just ty -> putStrLn $ "Type       : " ++ ty
        Nothing -> pure ()
      putStrLn $ "Steps      : " ++ show (length (irSteps res))
      putStrLn $ "Fresh vars : " ++ show (irFreshCount res)
      if showTrace
        then do
          putStrLn "\nTrace:"
          mapM_ printStep (irSteps res)
        else pure ()
      exitSuccess
    else do
      case irError res of
        Just err -> putStrLn $ "Error      : " ++ err
        Nothing  -> putStrLn "Error      : Unknown inference error"
      if showTrace
        then do
          putStrLn "\nTrace:"
          mapM_ printStep (irSteps res)
        else pure ()
      exitFailure

runFile :: FilePath -> IO ()
runFile path = do
  content <- readFile path
  let exprs = filter (\l -> not (null l) && take 2 l /= "--")
            $ map trim (lines content)
  results <- mapM (\e -> do
    let r = inferSource e
    putStrLn $ e
    if irOk r
      then putStrLn $ "  :: " ++ maybe "?" id (irType r)
      else putStrLn $ "  !! " ++ maybe "error" id (irError r)
    pure (irOk r)) exprs
  if and results then exitSuccess else exitFailure
  where
    trim = reverse . dropWhile (`elem` " \t\r") . reverse . dropWhile (`elem` " \t\r")

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--help"]          -> putStr usage
    ["-h"]              -> putStr usage
    ["infer", expr]     -> runInferCLI False expr
    ["trace", expr]     -> runInferCLI True expr
    ["json", expr]      -> putStrLn (encodeResult (inferSource expr))
    ["file", path]      -> runFile path
    []                  -> do
      hPutStrLn stderr usage
      exitFailure
    _                   -> do
      hPutStrLn stderr $ "Invalid arguments.\n\n" ++ usage
      exitFailure
