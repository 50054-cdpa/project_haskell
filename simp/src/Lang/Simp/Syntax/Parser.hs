{-# LANGUAGE MultiParamTypeClasses #-}
module Lang.Simp.Syntax.Parser where


import Lang.Simp.Syntax.Parsec
import Lang.Simp.Syntax.SrcLoc
import Lang.Simp.Syntax.AST
import Lang.Simp.Syntax.Lexer


-- | The `PEnv` datatype defines a parser environment
newtype PEnv = PEnv {
    toks :: [LToken]
}

-- | check whether the parsing is done based on the list of tokens left. 
done :: PEnv -> Bool
done penv = null $ toks penv

instance ParserEnv PEnv LToken where
    getCol penv = case toks penv of
        { [] -> -1
        ; (tok:_) -> case srcLoc tok of
            { SrcLoc ln col -> col }
        }
    getLine penv = case toks penv of
        { [] -> -1
        ; (tok:_) -> case srcLoc tok of
            { SrcLoc ln col -> ln }
        }
    setTokens ts penv = penv{toks = ts}
    setLine ln penv = penv --  "setLine for PEnv has no write permission."
    setCol col penv = penv --  "setCol for PEnv ihas no write permission."
    isNextTokNewLine penv = case getTokens penv of
           { ((WhiteSpace _ c):_) ->  c == '\n'
           ; _ -> False
           }
    getTokens = toks


-- | The function `parser` is the top level parsing function; 
-- P ::= D*; S*
-- Lab 4 Task 1.3
parser :: Parser PEnv Program
parser = pProgram

-- | The function `pProgram` parses a sequence of function declarations 
-- followed by the main statements.
pProgram :: Parser PEnv Program
pProgram = do 
    decls <- pDeclss
    stmts <- pStmts
    return (Prog decls stmts)

-- | The function `pDeclss` parses zero or more function declarations 
-- separated by some spaces. The `attempt` backtracks a partially parsed 
-- declaration so that parsing stops cleanly when the main statements begin.
pDeclss :: Parser PEnv [FuncDecl]
pDeclss = many (attempt pOne) 
    where 
        pOne = do 
        { pSpaces
        ; d <- pFuncDecl
        ; pSpaces
        ; return d
        }

-- | The function `pFuncDecl` parses one function declaration 
-- func f (x:T1) T2 {S}
pFuncDecl :: Parser PEnv FuncDecl
pFuncDecl = undefined -- TODO

-- | The function `pType` parses a type annotation, int or bool 
pType :: Parser PEnv Type
pType = choice pIntTyKW pBoolTyKW
-- Lab 4 Task 1.3 end

-- | The function `pStmts` parses zero or more statements separated by some spaces.
pStmts :: Parser PEnv [Stmt]
pStmts = many pOne 
    where 
        pOne = do 
        { pSpaces
        ; s <- pStmt
        ; pSpaces
        ; return s
        }

-- | The function `pStmt` parses one statement 
pStmt :: Parser PEnv Stmt 
pStmt = choice pAssign (choice pRet (choice pNop (choice pIfElse pWhile)))

-- | The function `pNop` parses a nop statement 
pNop :: Parser PEnv Stmt 
pNop = do 
    _ <- sat (\tok -> case tok of { NopKW src -> True ; _ -> False}) "expecting a NOP keyword but none is found."
    pSpaces 
    pSemiColon
    return Nop

-- | The function `pAssign` parses an assignment statement 
pAssign :: Parser PEnv Stmt 
pAssign = do 
    x <- pVar 
    pSpaces 
    pEqual
    pSpaces 
    e <- pExp 
    pSpaces 
    pSemiColon
    return (Assign x e)

-- | The function `pRet` parses a return statement
pRet :: Parser PEnv Stmt 
pRet = do 
    pReturnKW
    pSpaces 
    x <- pVar
    pSpaces
    pSemiColon
    return (Ret x)  


-- | The function`pIfElse` parses an if-else statement
pIfElse :: Parser PEnv Stmt
pIfElse = do 
    pIfKW
    pSpaces 
    e <- pExp 
    pSpaces 
    pLBrace
    s1 <- pStmts 
    pRBrace 
    pSpaces 
    pElseKW 
    pSpaces 
    pLBrace 
    s2 <- pStmts 
    pRBrace
    return (If e s1 s2)

pWhile :: Parser PEnv Stmt 
pWhile = do 
    pWhileKW
    pSpaces 
    e <- pExp 
    pLBrace 
    s <- pStmts 
    pRBrace
    return (While e s) 


-- Lab 1 Task 1.1 

-- | the `pSpace` function parses / skips a space token
pSpace :: Parser PEnv LToken 
pSpace = undefined -- fixme


-- | the `pSpaces` function parses / skips zero or more space tokens
pSpaces :: Parser PEnv [LToken]
pSpaces = undefined -- fixme

-- Lab 1 Task 1.1 end 


{-  Lab 1 Task 1.2 
    Parsing an expression
    Note that 
    E ::= E Op E | X | C | (E) contains left recursion
-}


-- | the `pExp` function parses an expression
pExp :: Parser PEnv Exp 
pExp = undefined -- fixme
-- Lab 1 Task 1.2 end 

{-
    F ::= X | C | (E) | f(E)
-}
-- Lab 4 Task 1.3
-- | The function `pAppExp` parses a function application expression f(E).
-- Add it to the alternatives of your expression parser **before** the 
-- variable alternative, guarded by `attempt`: after consuming the function 
-- name, if no `(` follows, the parse of the application must backtrack so 
-- that the name can still be parsed as a variable. Without `attempt` an 
-- expression such as `x = y;` fails the whole parse: `catchError` (used 
-- by `choice`) does not backtrack once tokens have been consumed.
pAppExp :: Parser PEnv Exp
pAppExp = attempt $ do 
    f <- pVar
    pSpaces 
    pLParen
    e <- pExp 
    pRParen
    return (CallExp f e)
-- Lab 4 Task 1.3 end


pPlus :: Parser PEnv LToken
pPlus = sat (\tok -> case tok of 
    { PlusSign _ -> True 
    ; _ -> False 
    }) "expecting a + token but none is found."


pMinus :: Parser PEnv LToken 
pMinus = sat (\tok -> case tok of 
    { MinusSign _ -> True 
    ; _ -> False 
    }) "expecting a - token but none is found."


pMult :: Parser PEnv LToken 
pMult = sat (\tok -> case tok of 
    { AsterixSign _ -> True 
    ; _ -> False 
    }) "expecting a * token but none is found."


pLThan :: Parser PEnv LToken 
pLThan = sat (\tok -> case tok of 
    { LThanSign _ -> True 
    ; _ -> False 
    }) "expecting a < token but none is found."


pDEqual :: Parser PEnv LToken 
pDEqual = sat (\tok -> case tok of 
    { DEqSign _ -> True 
    ; _ -> False 
    }) "expecting a == token but none is found."


pEqual :: Parser PEnv LToken 
pEqual = sat (\tok -> case tok of 
    { EqSign _ -> True 
    ; _ -> False 
    }) "expecting a = token but none is found."



pVar :: Parser PEnv Var
pVar = do 
    tok <- sat (\tok -> case tok of 
        { IdTok src v -> True
        ; _ -> False 
        }) "expecting an identifier but none is found."
    name <- justOrFail tok (\t-> case t of 
        { IdTok src v -> Just v 
        ; _ -> Nothing 
        }) "expecting an identifier but none is found."
    return (Var name)

pConst :: Parser PEnv Const 
pConst = choice pTrue (choice pFalse pInt) 


pTrue :: Parser PEnv Const 
pTrue = do 
    tok <- sat (\tok -> case tok of 
        { TrueKW src -> True 
        ; _ -> False 
        }) "expecting a true keyword but none is found."
    return (BoolConst True)



pFalse :: Parser PEnv Const 
pFalse = do 
    tok <- sat (\tok -> case tok of 
        { FalseKW src -> True 
        ; _ -> False 
        }) "expecting a false keyword but none is found."
    return (BoolConst False)


pInt :: Parser PEnv Const 
pInt = do 
    tok <- sat (\tok -> case tok of 
        { IntTok src v -> True 
        ; _ -> False 
        }) "expecting an integer but none is found."
    i <- justOrFail tok (\t -> case t of 
        { IntTok srv v -> Just v
        ; _ -> Nothing 
        }) "expecting an integer but none is found." 
    return (IntConst i)


-- parsing keywords 

pReturnKW :: Parser PEnv LToken
pReturnKW = sat (\tok -> case tok of 
    { RetKW src -> True 
    ; _ -> False 
    }) "expecting a return keyword but none is found."

pIfKW :: Parser PEnv LToken 
pIfKW = sat (\tok -> case tok of 
    { IfKW src -> True 
    ; _ -> False 
    }) "expecting an if keyword but none is found."

pElseKW :: Parser PEnv LToken 
pElseKW = sat (\tok -> case tok of 
    { ElseKW src -> True 
    ; _ -> False 
    }) "expecting an else keyword but none is found."


pWhileKW :: Parser PEnv LToken 
pWhileKW = sat (\tok -> case tok of 
    { WhileKW src -> True 
    ; _ -> False 
    }) "expecting a while keyword but none is found."


-- parsing symbols

pLBrace :: Parser PEnv LToken 
pLBrace = sat (\tok -> case tok of 
    { LBrace src -> True 
    ; _ -> False 
    }) "expecting a { but none is found."



pRBrace :: Parser PEnv LToken 
pRBrace = sat (\tok -> case tok of 
    { RBrace src -> True 
    ; _ -> False 
    }) "expecting a } but none is found."


pLParen :: Parser PEnv LToken 
pLParen = sat (\tok -> case tok of 
    { LParen src -> True 
    ; _ -> False 
    }) "expecting a ( but none is found."



pRParen :: Parser PEnv LToken 
pRParen = sat (\tok -> case tok of 
    { RParen src -> True 
    ; _ -> False 
    }) "expecting a ) but none is found."




pSemiColon = sat (\tok -> case tok of 
    { SemiColon src -> True 
    ; _ -> False 
    }) "expecting a ; but none is found."

-- Lab 4 Task 1.3
-- | The functions `pFuncKW`, `pIntTyKW`, `pBoolTyKW` and `pColon` parse 
-- the new keyword and symbol tokens, following the pattern of the existing 
-- token parsers, e.g. `pRetKW` and `pSemiColon`. `pIntTyKW` and 
-- `pBoolTyKW` return the corresponding Type value.
pFuncKW :: Parser PEnv LToken
pFuncKW = undefined -- TODO

pIntTyKW :: Parser PEnv Type
pIntTyKW = undefined -- TODO

pBoolTyKW :: Parser PEnv Type
pBoolTyKW = undefined -- TODO

pColon :: Parser PEnv LToken
pColon = undefined -- TODO
-- Lab 4 Task 1.3 end
