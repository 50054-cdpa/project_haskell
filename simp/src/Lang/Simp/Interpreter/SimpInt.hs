module Lang.Simp.Interpreter.SimpInt where

import Prelude hiding (lookup)
import qualified Data.Map as DM
import Data.List (sortOn)
import Control.Monad
import Lang.Simp.Syntax.AST

-- Lab 4 Task 5.1
{- | the Simp program interpretor by implementing the big step operational 
semantics of the extended SIMP.

(SIMP Var Environment) Δ ⊆ (X × V)

In the extended SIMP, the rules of shape (Δ, S) ⇓ Δ' are adapted to the 
shape of (Δ̄, S) ⇓ (Δ̄', S'), where Δ̄ is the stack of variable environments, 
the top frame is the current one. The bindings between function names and 
their declarations, which (bProg) records in the bottom frame of Δ̄, are 
modelled by the FunEnv parameter.
-}

-- | the variable environment Δ
type Delta = DM.Map Var Const

-- | the stack of variable environments Δ̄
type DeltaStack = [Delta]

-- | the function environment, the (f, func f (x:T1) T2 {S}) bindings
type FunEnv = DM.Map Var FuncDecl
-- Lab 4 Task 5.1 end

type ErrMsg = String

-- | implementing the big step operational semantics Δ̄ ⊢ e ⇓ c,
-- the rules are partial function, hence we need an Either ErrMsg monad
evalExp :: FunEnv -> DeltaStack -> Exp -> Either ErrMsg Const
evalExp _ [] _                  = Left "error: the variable environment stack is empty."
evalExp fe dlt (ConstExp l)     = Right l
evalExp fe dlt (DEqual e1 e2)   = do
    c1 <- evalExp fe dlt e1
    c2 <- evalExp fe dlt e2
    eqConst c1 c2
evalExp fe dlt (LThan e1 e2)    = do
    c1 <- evalExp fe dlt e1
    c2 <- evalExp fe dlt e2
    ltConst c1 c2
evalExp fe dlt (Minus e1 e2)    = do
    c1 <- evalExp fe dlt e1
    c2 <- evalExp fe dlt e2
    minusConst c1 c2
evalExp fe dlt (Mult e1 e2)     = do
    c1 <- evalExp fe dlt e1
    c2 <- evalExp fe dlt e2
    multConst c1 c2
evalExp fe dlt (Plus e1 e2)     = do
    c1 <- evalExp fe dlt e1
    c2 <- evalExp fe dlt e2
    plusConst c1 c2
-- Lab 2 Task 1.1 
evalExp fe (d:ds) (VarExp v)    = undefined -- fixme
evalExp fe dlt (ParenExp e)     = undefined -- fixme
-- Lab 2 Task 1.1 end

{- (bApp)
   Δ̄ ⊢ E ⇓ V
   (f, func f (x:T1) T2 {S}) ∈ FunEnv
   Δ = {(x, V)}
   (Δ:Δ̄, S) ⇓ (Δ', Δ̄'; return y), (y, V') ∈ Δ'
   ---------------------------------------------
   Δ̄ ⊢ f(E) ⇓ V'
-}
-- Lab 4 Task 5.2
evalExp fe dlt (CallExp f e)    = undefined -- TODO
-- Lab 4 Task 5.2 end


-- | implementing the big step operational semantics (Δ̄, S) ⇓ (Δ̄', nop),
-- the rules are partial function, hence we need an Either ErrMsg monad
class Evaluable a where
    eval :: FunEnv -> DeltaStack -> a -> Either ErrMsg DeltaStack


instance Evaluable a => Evaluable [a] where
    eval fe dlt [] = Right dlt
    -- Lab 2 Task 1.2 
    eval fe dlt (x:xs) = undefined -- fixme 
    -- Lab 2 Task 1.2 end


instance Evaluable Stmt where
    eval fe dlt Nop             = Right dlt
    eval fe dlt@(d:ds) (Assign x e) = do
        c <- evalExp fe dlt e
        return ((DM.insert x c d):ds)
    eval fe dlt (If cond th el) = do
        c <- evalExp fe dlt cond
        case c of
            IntConst _      -> Left "int expression found in the if condition position."
            BoolConst b
                | b         -> eval fe dlt th
                | otherwise -> eval fe dlt el
    eval fe dlt (Ret x)        = Right dlt
    -- Lab 2 Task 1.2 
    eval fe dlt (While cond s) = undefined -- fixme
    -- Lab 2 Task 1.2 end 


eqConst :: Const -> Const -> Either ErrMsg Const
eqConst (IntConst i1) (IntConst i2)     = Right (BoolConst (i1 == i2))
eqConst (BoolConst b1) (BoolConst b2)   = Right (BoolConst (b1 == b2))
eqConst _ _                             = Left "different types of values are compared using =="


ltConst :: Const -> Const -> Either ErrMsg Const
ltConst (IntConst i1) (IntConst i2)     = Right (BoolConst (i1 < i2))
ltConst _ _                             = Left "non int type of values are compared using <"

minusConst :: Const -> Const -> Either ErrMsg Const
minusConst (IntConst i1) (IntConst i2)     = Right (IntConst (i1 - i2))
minusConst _ _                             = Left "non int type of values are used with -"

multConst :: Const -> Const -> Either ErrMsg Const
multConst (IntConst i1) (IntConst i2)     = Right (IntConst (i1 * i2))
multConst _ _                             = Left "non int type of values are used with *"

plusConst :: Const -> Const -> Either ErrMsg Const
plusConst (IntConst i1) (IntConst i2)     = Right (IntConst (i1 + i2))
plusConst _ _                             = Left "non int type of values are used with +"


-- | The top level interpretor function for a SIMP program
-- Lab 4 Task 5.3
{- (bProg)
   Δ' = Δ ⊕ (f, func f (x:T1) T2 {S'}) for each declaration
   (Δ'; main statements) ⇓ Δ''
   -------------------------------------
   program ⇓ the value of the last returned variable
-}
interpret :: Program -> Int -> Either ErrMsg Const
interpret (Prog decls stmts) input = undefined -- TODO

getLastRetVar :: [Stmt] -> Either ErrMsg Var
getLastRetVar [] = Left "error: the program is empty"
getLastRetVar stmts = case last stmts of
    Ret x -> Right x
    _     -> Left "error: the last statement of the SIMP program is not a return."
-- Lab 4 Task 5.3 end
