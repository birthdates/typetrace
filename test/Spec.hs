module Main (main) where

import Data.List (isInfixOf)
import System.Exit (exitFailure, exitSuccess)
import TypeTrace.AST (InferResult(..))
import TypeTrace.Infer (inferSource)
import TypeTrace.Json (encodeResult)

data TestCase = TestCase
  { tcName :: String
  , tcExpr :: String
  , tcCheck :: InferResult -> Either String ()
  }

expectType :: String -> String -> String -> TestCase
expectType name expr expected = TestCase name expr $ \r ->
  if not (irOk r)
    then Left ("Expected type `" ++ expected ++ "`, got error: " ++ show (irError r))
    else case irType r of
      Just actual | actual == expected -> Right ()
      Just actual -> Left ("Expected `" ++ expected ++ "`, got `" ++ actual ++ "`")
      Nothing     -> Left "Missing inferred type"

expectErr :: String -> String -> String -> TestCase
expectErr name expr needle = TestCase name expr $ \r ->
  if irOk r
    then Left ("Expected error containing `" ++ needle ++ "`, got type: " ++ show (irType r))
    else case irError r of
      Just msg | needle `isInfixOf` msg -> Right ()
      Just msg -> Left ("Expected error containing `" ++ needle ++ "`, got `" ++ msg ++ "`")
      Nothing  -> Left "Missing error message"

tests :: [TestCase]
tests =
  [ expectType "int literal"             "42"                                             "Int"
  , expectType "bool literal"            "True"                                           "Bool"
  , expectType "string literal"          "\"hello\""                                      "String"
  , expectType "unit literal"            "()"                                             "Unit"
  , expectType "arithmetic"              "1 + 2 * 3 - 4"                                  "Int"
  , expectType "comparison"              "10 == 20"                                       "Bool"
  , expectType "identity lambda"         "\\x -> x"                                       "a -> a"
  , expectType "K combinator"            "\\x y -> x"                                     "a -> b -> a"
  , expectType "S combinator"            "\\x y z -> x z (y z)"                           "(a -> b -> c) -> (a -> b) -> a -> c"
  , expectType "function composition"    "\\f g x -> f (g x)"                             "(a -> b) -> (c -> a) -> c -> b"
  , expectType "let polymorphism"        "let id = \\x -> x in (id 1, id True)"           "(Int, Bool)"
  , expectType "recursive factorial"     "let rec fact = \\n -> if n == 0 then 1 else n * fact (n - 1) in fact" "Int -> Int"
  , expectType "cons list"               "1 : 2 : 3 : []"                                 "[Int]"
  , expectType "list map"                "map (\\x -> x + 1) [1, 2, 3]"                   "[Int]"
  , expectType "list foldl"              "foldl (\\acc x -> acc + x) 0 [1, 2, 3]"         "Int"
  , expectType "tuple projection"        "\\p -> (snd p, fst p)"                          "(a, b) -> (b, a)"
  , expectType "type annotation"         "(\\x -> x) :: Int -> Int"                       "Int -> Int"
  , expectType "higher order flip"       "flip (\\a b -> a - b)"                          "Int -> Int -> Int"
  , expectType "empty list polymorphic"  "[]"                                             "[a]"
  , expectErr  "occurs check self-app"   "\\x -> x x"                                     "Occurs check failed"
  , expectErr  "type mismatch add bool"  "1 + True"                                       "Cannot unify"
  , expectErr  "if non-bool condition"   "if 1 then 2 else 3"                             "Cannot unify"
  , expectErr  "if branch mismatch"      "if True then 1 else False"                      "Cannot unify"
  , expectErr  "unbound variable"        "unknownVar + 1"                                 "Unbound variable"
  , expectErr  "annotation mismatch"     "True :: Int"                                    "Cannot unify"
  , expectErr  "heterogeneous list"      "[1, True]"                                      "Cannot unify"
  , expectErr  "parse error"             "\\ -> 1"                                        "Parse error"
  ]

runTest :: TestCase -> IO Bool
runTest tc = do
  let res = inferSource (tcExpr tc)
  case tcCheck tc res of
    Right () -> do
      putStrLn $ "  PASS  " ++ tcName tc
      pure True
    Left err -> do
      putStrLn $ "  FAIL  " ++ tcName tc ++ " — " ++ err
      pure False

checkJson :: IO Bool
checkJson = do
  let res = inferSource "let id = \\x -> x in (id 1, id True)"
      js  = encodeResult res
  if "\"ok\":true" `isInfixOf` js && "\"steps\":[" `isInfixOf` js && length (irSteps res) > 5
    then do
      putStrLn "  PASS  json encoding & trace completeness"
      pure True
    else do
      putStrLn "  FAIL  json encoding check failed"
      pure False

main :: IO ()
main = do
  putStrLn "Running TypeTrace test suite..."
  rs <- mapM runTest tests
  j  <- checkJson
  let allResults = rs ++ [j]
      passed     = length (filter id allResults)
      total      = length allResults
  putStrLn $ "\n" ++ show passed ++ "/" ++ show total ++ " tests passed."
  if and allResults then exitSuccess else exitFailure
