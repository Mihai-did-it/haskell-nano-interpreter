{-# LANGUAGE OverloadedStrings #-}

module Language.Nano.Eval
  ( execFile, execString, execExpr
  , eval, lookupId, prelude, extendEnv
  , parse, evalOp
  , env0
  )
  where

import Control.Exception (throw, catch)
import Language.Nano.Types
import Language.Nano.Parser

--------------------------------------------------------------------------------
execFile :: FilePath -> IO Value
--------------------------------------------------------------------------------
execFile f = (readFile f >>= execString) `catch` exitError

--------------------------------------------------------------------------------
execString :: String -> IO Value
--------------------------------------------------------------------------------
execString s = execExpr (parseExpr s) `catch` exitError

--------------------------------------------------------------------------------
execExpr :: Expr -> IO Value
--------------------------------------------------------------------------------
execExpr e = return (eval prelude e) `catch` exitError
--------------------------------------------------------------------------------

-- | `parse s` returns the Expr representation of the String s
--
-- >>> parse "True"
-- EBool True
--
-- >>> parse "False"
-- EBool False
--
-- >>> parse "123"
-- EInt 123
--
-- >>> parse "foo"
-- EVar "foo"
--
-- >>> parse "x + y"
-- EBin Plus (EVar "x") (EVar "y")
--
-- >>> parse "if x <= 4 then a || b else a && b"
-- EIf (EBin Le (EVar "x") (EInt 4)) (EBin Or (EVar "a") (EVar "b")) (EBin And (EVar "a") (EVar "b"))
--
-- >>> parse "if 4 <= z then 1 - z else 4 * z"
-- EIf (EBin Le (EInt 4) (EVar "z")) (EBin Minus (EInt 1) (EVar "z")) (EBin Mul (EInt 4) (EVar "z"))
--
-- >>> parse "let a = 6 * 2 in a /= 11"
-- ELet "a" (EBin Mul (EInt 6) (EInt 2)) (EBin Ne (EVar "a") (EInt 11))
--
-- >>> parseTokens "() (  )"
-- Right [LPAREN (AlexPn 0 1 1),RPAREN (AlexPn 1 1 2),LPAREN (AlexPn 3 1 4),RPAREN (AlexPn 6 1 7)]
--
-- >>> parse "f x"
-- EApp (EVar "f") (EVar "x")
--
-- >>> parse "(\\ x -> x + x) (3 * 3)"
-- EApp (ELam "x" (EBin Plus (EVar "x") (EVar "x"))) (EBin Mul (EInt 3) (EInt 3))
--
-- >>> parse "(((add3 (x)) y) z)"
-- EApp (EApp (EApp (EVar "add3") (EVar "x")) (EVar "y")) (EVar "z")
--
-- >>> parse <$> readFile "tests/input/t1.hs"
-- EBin Mul (EBin Plus (EInt 2) (EInt 3)) (EBin Plus (EInt 4) (EInt 5))
--
-- >>> parse <$> readFile "tests/input/t2.hs"
-- ELet "z" (EInt 3) (ELet "y" (EInt 2) (ELet "x" (EInt 1) (ELet "z1" (EInt 0) (EBin Minus (EBin Plus (EVar "x") (EVar "y")) (EBin Plus (EVar "z") (EVar "z1"))))))
--
-- >>> parse "1-2-3"
-- EBin Minus (EBin Minus (EInt 1) (EInt 2)) (EInt 3)
-- >>> parse "1+a&&b||c+d*e-f-g x"
-- EBin Or (EBin And (EBin Plus (EInt 1) (EVar "a")) (EVar "b")) (EBin Minus (EBin Minus (EBin Plus (EVar "c") (EBin Mul (EVar "d") (EVar "e"))) (EVar "f")) (EApp (EVar "g") (EVar "x")))
--
-- >>> parse "1:3:5:[]"
-- EBin Cons (EInt 1) (EBin Cons (EInt 3) (EBin Cons (EInt 5) ENil))
--
-- >>> parse "[1,3,5]"
-- EBin Cons (EInt 1) (EBin Cons (EInt 3) (EBin Cons (EInt 5) ENil))

--------------------------------------------------------------------------------
parse :: String -> Expr
--------------------------------------------------------------------------------
parse = parseExpr

exitError :: Error -> IO Value
exitError (Error msg) = return (VErr msg)
--------------------------------------------------------------------------------








-- | `eval env e` evaluates the Nano expression `e` in the environment `env`
--   (i.e. uses `env` for the values of the **free variables** in `e`),
--   and throws an `Error "unbound variable"` if the expression contains
--   a free variable that is **not bound** in `env`.
--
-- part (a)
--
-- >>> eval env0 (EBin Minus (EBin Plus "x" "y") (EBin Plus "z" "z1"))
-- 0
--
-- >>> eval env0 "p"
-- *** Exception: Error {errMsg = "unbound variable: p"}
--
-- part (b)
--
-- >>> eval []  (EBin Le (EInt 2) (EInt 3))
-- True
--
-- >>> eval []  (EBin Eq (EInt 2) (EInt 3))
-- False
--
-- >>> eval []  (EBin Eq (EInt 2) (EBool True))
-- *** Exception: Error {errMsg = "type error: binop"}
--
-- >>> eval []  (EBin Lt (EInt 2) (EBool True))
-- *** Exception: Error {errMsg = "type error: binop"}
--
-- >>> let e1 = EIf (EBin Lt "z1" "x") (EBin Ne "y" "z") (EBool False)
-- >>> eval env0 e1
-- True
--
-- >>> let e2 = EIf (EBin Eq "z1" "x") (EBin Le "y" "z") (EBin Le "z" "y")
-- >>> eval env0 e2
-- False
--
-- part (c)
--
-- >>> let e1 = EBin Plus "x" "y"
-- >>> let e2 = ELet "x" (EInt 1) (ELet "y" (EInt 2) e1)
-- >>> eval [] e2
-- 3
--
-- part (d)
--
-- >>> eval [] (EApp (ELam "x" (EBin Plus "x" "x")) (EInt 3))
-- 6
--
-- >>> let e3 = ELet "h" (ELam "y" (EBin Plus "x" "y")) (EApp "f" "h")
-- >>> let e2 = ELet "x" (EInt 100) e3
-- >>> let e1 = ELet "f" (ELam "g" (ELet "x" (EInt 0) (EApp "g" (EInt 2)))) e2
-- >>> eval [] e1
-- 102
--
-- part (e)
-- |
-- >>> :{
-- eval [] (ELet "fac" (ELam "n" (EIf (EBin Eq "n" (EInt 0))
--                                  (EInt 1)
--                                  (EBin Mul "n" (EApp "fac" (EBin Minus "n" (EInt 1))))))
--             (EApp "fac" (EInt 10)))
-- :}
-- 3628800
--
-- part (f)
--
-- >>> let el = EBin Cons (EInt 1) (EBin Cons (EInt 2) ENil)
-- >>> execExpr el
-- (1 : (2 : []))
-- >>> execExpr (EApp "head" el)
-- 1
-- >>> execExpr (EApp "tail" el)
-- (2 : [])







--------------------------------------------------------------------------------
eval :: Env -> Expr -> Value
--------------------------------------------------------------------------------
eval env expression =
    case expression of
        EInt number ->
            let intValue = VInt number
            in intValue
        EBool boolValue ->
            let boolResult = VBool boolValue
            in boolResult
        ENil ->
            let nilValue = VNil
            in nilValue
        EVar variableName ->
            let variableValue = lookupId variableName env
            in variableValue
        EBin operator expr1 expr2 ->
            let value1 = eval env expr1
                value2 = eval env expr2
                operationResult = evalOp operator value1 value2
            in operationResult
        EIf conditionExpr thenExpr elseExpr ->
            let conditionValue = eval env conditionExpr
            in case conditionValue of
                VBool True ->
                    let trueResult = eval env thenExpr
                    in trueResult
                VBool False ->
                    let falseResult = eval env elseExpr
                    in falseResult
                _ ->
                    throw (Error "type error: condition must be a Bool")
        ELet varName expr1 expr2 ->
            let env' = extendEnv varName value1 env
                value1 = eval env' expr1
                letResult = eval env' expr2
            in letResult
        ELam paramName bodyExpr ->
            let closureValue = VClos env paramName bodyExpr
            in closureValue
        EApp functionExpr argumentExpr ->
            let functionValue = eval env functionExpr
            in case functionValue of
                VClos closureEnv param body ->
                    let argumentValue = eval env argumentExpr
                        extendedEnv = extendEnv param argumentValue closureEnv
                        appResult = eval extendedEnv body
                    in appResult
                VPrim primitiveFunc ->
                    let argumentValue = eval env argumentExpr
                        primResult = primitiveFunc argumentValue
                    in primResult
                _ ->
                    throw (Error "type error: application")






--------------------------------------------------------------------------------
evalOp :: Binop -> Value -> Value -> Value
--------------------------------------------------------------------------------
evalOp operator value1 value2 =
    case operator of
        Plus ->
            case (value1, value2) of
                (VInt intX, VInt intY) ->
                    let sumValue = VInt (intX + intY)
                    in sumValue
                _ ->
                    throw (Error "type error: Plus expects two integers")
        Minus ->
            case (value1, value2) of
                (VInt intA, VInt intB) ->
                    let diffValue = VInt (intA - intB)
                    in diffValue
                _ ->
                    throw (Error "type error: Minus expects two integers")
        Mul ->
            case (value1, value2) of
                (VInt num1, VInt num2) ->
                    let productValue = VInt (num1 * num2)
                    in productValue
                _ ->
                    throw (Error "type error: Mul expects two integers")
        Eq ->
            let equalityResult = VBool (value1 == value2)
            in equalityResult
        Ne ->
            let inequalityResult = VBool (value1 /= value2)
            in inequalityResult
        Lt ->
            case (value1, value2) of
                (VInt val1, VInt val2) ->
                    let lessThanResult = VBool (val1 < val2)
                    in lessThanResult
                _ ->
                    throw (Error "type error: Lt expects two integers")
        Le ->
            case (value1, value2) of
                (VInt numA, VInt numB) ->
                    let lessEqualResult = VBool (numA <= numB)
                    in lessEqualResult
                _ ->
                    throw (Error "type error: Le expects two integers")
        And ->
            case (value1, value2) of
                (VBool boolX, VBool boolY) ->
                    let andResult = VBool (boolX && boolY)
                    in andResult
                _ ->
                    throw (Error "type error: And expects two booleans")
        Or ->
            case (value1, value2) of
                (VBool boolA, VBool boolB) ->
                    let orResult = VBool (boolA || boolB)
                    in orResult
                _ ->
                    throw (Error "type error: Or expects two booleans")
        Cons ->
            let pairValue = VPair value1 value2
            in pairValue
        _ ->
            throw (Error "type error: invalid operation")
--------------------------------------------------------------------------------



-- | `lookupId x env` returns the most recent
--   binding for the variable `x` (i.e. the first
--   from the left) in the list representing the
--   environment, and throws an `Error` otherwise.
--
-- >>> lookupId "z1" env0
-- 0
-- >>> lookupId "x" env0
-- 1
-- >>> lookupId "y" env0
-- 2
-- >>> lookupId "mickey" env0
-- *** Exception: Error {errMsg = "unbound variable: mickey"}


--------------------------------------------------------------------------------
lookupId :: Id -> Env -> Value
--------------------------------------------------------------------------------
lookupId ident envList =
    case envList of
        [] ->
            let errorMsg = "unbound variable: " ++ ident
                errorValue = throw (Error errorMsg)
            in errorValue
        (pair : rest) ->
            let keyVar = fst pair
                valVar = snd pair
            in if ident == keyVar then
                   valVar
               else
                   lookupId ident rest

--------------------------------------------------------------------------------
-- | `extendEnv x v env` extends the environment by binding the value `v` to
--   the variable `x`


--------------------------------------------------------------------------------
extendEnv :: Id -> Value -> Env -> Env
--------------------------------------------------------------------------------
extendEnv identifier val envList =
    let pair = (identifier, val)
        updatedEnv = pair : envList
    in updatedEnv



--------------------------------------------------------------------------------
prelude :: Env
--------------------------------------------------------------------------------
prelude = 
    [ ("head", VPrim headFunction)
    , ("tail", VPrim tailFunction)
    , ("len", VPrim lengthFunction)
    , ("sumList", VPrim sumFunction)
    ]

headFunction :: Value -> Value
headFunction val =
    case val of
        VPair first _ ->
            let headValue = first
            in headValue
        VNil ->
            throw (Error "empty list")
        _ ->
            throw (Error "type error: expected list")

tailFunction :: Value -> Value
tailFunction value =
    case value of
        VPair _ rest ->
            let tailValue = rest
            in tailValue
        VNil ->
            throw (Error "empty list")
        _ ->
            throw (Error "type error: expected list")

lengthFunction :: Value -> Value
lengthFunction val =
    case val of
        VNil ->
            let zeroLength = VInt 0
            in zeroLength
        VPair _ xs ->
            let lenRest = lengthFunction xs
            in case lenRest of
                VInt n ->
                    let newLength = VInt (n + 1)
                    in newLength
                _ ->
                    throw (Error "type error: invalid list")
        _ ->
            throw (Error "type error: expected list")

sumFunction :: Value -> Value
sumFunction val =
    case val of
        VNil ->
            let zeroSum = VInt 0
            in zeroSum
        VPair x xs ->
            let sumRest = sumFunction xs
            in case (x, sumRest) of
                (VInt v1, VInt v2) ->
                    let totalSum = VInt (v1 + v2)
                    in totalSum
                _ ->
                    throw (Error "type error: invalid list")
        _ ->
            throw (Error "type error: expected list")




--------------------------------------------------------------------------------
env0 :: Env
--------------------------------------------------------------------------------
env0 = [ ("z1", VInt 0)
       , ("x", VInt 1)
       , ("y", VInt 2)
       , ("z", VInt 3)
       , ("z1", VInt 4)
       ]