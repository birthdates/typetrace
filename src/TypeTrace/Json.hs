module TypeTrace.Json
  ( encodeResult
  , encodeStep
  , escapeJson
  ) where

import Data.Char (ord)
import Data.List (intercalate)
import Numeric (showHex)
import TypeTrace.AST
import TypeTrace.Pretty (prettyRule)

-- | Escape a string for safe embedding in JSON.
escapeJson :: String -> String
escapeJson = concatMap esc
  where
    esc '"'  = "\\\""
    esc '\\' = "\\\\"
    esc '\b' = "\\b"
    esc '\f' = "\\f"
    esc '\n' = "\\n"
    esc '\r' = "\\r"
    esc '\t' = "\\t"
    esc c
      | ord c < 0x20 =
          let h = showHex (ord c) ""
          in "\\u" ++ replicate (4 - length h) '0' ++ h
      | otherwise = [c]

jStr :: String -> String
jStr s = "\"" ++ escapeJson s ++ "\""

jMaybeStr :: Maybe String -> String
jMaybeStr Nothing  = "null"
jMaybeStr (Just s) = jStr s

jBool :: Bool -> String
jBool True  = "true"
jBool False = "false"

jPairs :: [(String, String)] -> String
jPairs ps = "[" ++ intercalate "," [ "{" ++ "\"k\":" ++ jStr k ++ ",\"v\":" ++ jStr v ++ "}" | (k, v) <- ps ] ++ "]"

jEq :: Maybe (String, String) -> String
jEq Nothing       = "null"
jEq (Just (a, b)) = "{\"lhs\":" ++ jStr a ++ ",\"rhs\":" ++ jStr b ++ "}"

encodeStep :: TraceStep -> String
encodeStep s =
  "{"
  ++ "\"index\":"    ++ show (tsIndex s)
  ++ ",\"depth\":"   ++ show (tsDepth s)
  ++ ",\"rule\":"    ++ jStr (prettyRule (tsRule s))
  ++ ",\"expr\":"    ++ jStr (tsExpr s)
  ++ ",\"env\":"     ++ jPairs (tsEnv s)
  ++ ",\"message\":" ++ jStr (tsMessage s)
  ++ ",\"type\":"    ++ jMaybeStr (tsType s)
  ++ ",\"equation\":"++ jEq (tsEquation s)
  ++ ",\"subst\":"   ++ jPairs (tsSubst s)
  ++ ",\"isError\":" ++ jBool (tsIsError s)
  ++ "}"

encodeResult :: InferResult -> String
encodeResult r =
  "{"
  ++ "\"source\":"     ++ jStr (irSource r)
  ++ ",\"ok\":"        ++ jBool (irOk r)
  ++ ",\"type\":"      ++ jMaybeStr (irType r)
  ++ ",\"rawType\":"   ++ jMaybeStr (irRawType r)
  ++ ",\"error\":"     ++ jMaybeStr (irError r)
  ++ ",\"freshCount\":"++ show (irFreshCount r)
  ++ ",\"finalSubst\":"++ jPairs (irFinalSubst r)
  ++ ",\"steps\":["    ++ intercalate "," (map encodeStep (irSteps r)) ++ "]"
  ++ "}"
