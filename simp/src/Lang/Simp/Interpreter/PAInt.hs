module Lang.Simp.Interpreter.PAInt where 

import Prelude hiding (lookup)
import qualified Data.Map as DM
import Data.List (sortOn)
import Control.Monad
import Lang.Simp.IR.PseudoAssembly 

-- Lab 4 Task 4.1
{- | the Pseudo Assembly program interpretor by implementing the small step 
operational semantics of the extended PA.

Instead of mixing the temp variable-to-constant mappings and register-to-constant 
mappings in L, we move the register-to-constant mappings in R. 

(PA Stack Frame)            L  ⊆ (t × c)
(PA Register Environment)   R  ⊆ (r × c)
(PA Memory Environment)     M  ::= (L̄, l̄, R)

L̄ is the stack of stack frames, the top frame is the current one.
l̄ is the stack of labels marking the function call instructions.
Given an index i, the i-th elements in L̄ and l̄ form the activation record.
(The heap registry G and heap memory H of the notes are not modelled here 
as alloc/free/ref/deref instructions are not in the scope.)
-}

type PAProg = DM.Map Label LabeledInstr
type ErrMsg = String 


-- | The L environment, a stack frame mapping temp vars to int.
type LEnv = DM.Map String Int

-- | The PA Register Environment, mapping register names to constants.
type REnv = DM.Map String Int

-- | The PA Memory Environment, M = (L̄, l̄, R).
data M = M
    { frames :: [LEnv]   -- ^ the stack of stack frames L̄, the head is the current frame
    , lstack :: [Label]  -- ^ the stack of function call labels l̄
    , regs   :: REnv     -- ^ the register environment R
    } deriving (Show, Eq)
-- Lab 4 Task 4.1 end

-- | The mapping from a function name to the label of its begin instruction.
-- Lab 4 Task 4.2
type Begins = DM.Map String Label

-- | (pBegin) extract the begins mapping from a PA program.
getBegins :: [LabeledInstr] -> Begins
getBegins = undefined -- TODO
-- Lab 4 Task 4.2 end

-- Lab 4 Task 4.1
-- | update the memory environment with the opr with a new value.
-- registers are updated in R, temp vars in the current (top) stack frame.
update :: Opr -> Int -> M -> M 
update (IntLit _) _ m                   = m -- no change 
update (Regstr n) v (M fs ls r)         = M fs ls (DM.insert n v r)
update (Temp (AVar n)) v (M (f:fs) ls r) = M (DM.insert n v f : fs) ls r


-- | lookup the memory environment to search for the value associated with the opr 
lookup :: Opr -> M -> Either ErrMsg Int 
lookup (IntLit v) _               = Right v
lookup (Regstr n) (M _ _ r)       = 
    case DM.lookup n r of 
        Nothing -> Left ("error: trying to access an uninitialized register " ++ n ++ ".")
        Just v  -> Right v 
lookup (Temp (AVar n)) (M (f:_) _ _)  = 
    case DM.lookup n f of 
        Nothing -> Left ("error: trying to access an uninitialized temp var " ++ n ++ ".")
        Just v  -> Right v 
lookup _ (M [] _ _)               = Left "error: no stack frame is available."
-- Lab 4 Task 4.1 end

-- | lookup the register environment R 
lookupReg :: String -> REnv -> Either ErrMsg Int
lookupReg r regenv = case DM.lookup r regenv of
    Nothing -> Left ("error: trying to access an uninitialized register " ++ r ++ ".")
    Just v  -> Right v

-- | fetch the next labeled instruction following label l in program p.
nextInstr :: PAProg -> Label -> Either ErrMsg LabeledInstr
nextInstr p l = case DM.lookup l p of
    Nothing -> Left ("error: invalid label " ++ show l ++ ".")
    Just li -> Right li

-- | small step operational semantics of PA, P ⊢ (M, li) ⟶ (M', li'), 
-- execute the current labeled instruction by 1 step. The rules are partial 
-- functions, hence the Either ErrMsg monad.
evalPA :: PAProg -> Begins -> M -> LabeledInstr -> Either ErrMsg (M, LabeledInstr)
-- (pConst), (pRegister), (pTempVar)
evalPA p bs m (lbl, IMove (IntLit _) _)     = Left "error: trying to move a value into a literal."
evalPA p bs m (lbl, IMove dst src)          = do 
    i    <- lookup src m
    let m' = update dst i m
    next <- nextInstr p (lbl + 1)
    return (m', next)
-- (pOp)
evalPA p bs m (lbl, IPlus (IntLit _) _ _)   = Left "error: trying to move a value into a literal."
evalPA p bs m (lbl, IPlus dst src1 src2)    = binOp p (+) dst src1 src2 m lbl
evalPA p bs m (lbl, IMinus (IntLit _) _ _)  = Left "error: trying to move a value into a literal."
evalPA p bs m (lbl, IMinus dst src1 src2)   = binOp p (-) dst src1 src2 m lbl
evalPA p bs m (lbl, IMult (IntLit _) _ _)   = Left "error: trying to move a value into a literal."
evalPA p bs m (lbl, IMult dst src1 src2)    = binOp p (*) dst src1 src2 m lbl
evalPA p bs m (lbl, IDEqual (IntLit _) _ _) = Left "error: trying to move a value into a literal."
evalPA p bs m (lbl, IDEqual dst src1 src2)  = binOp p (\a b -> if a == b then 1 else 0) dst src1 src2 m lbl
evalPA p bs m (lbl, ILThan (IntLit _) _ _)  = Left "error: trying to move a value into a literal."
evalPA p bs m (lbl, ILThan dst src1 src2)   = binOp p (\a b -> if a < b then 1 else 0) dst src1 src2 m lbl
-- (pIfn0) and (pIfnNot0)
evalPA p bs m (lbl, IIfNot cond lbl')       = do 
    bv <- lookup cond m
    next <- if bv == 0 
            then nextInstr p lbl'
            else nextInstr p (lbl + 1)
    return (m, next)
-- (pGoto)
evalPA p bs m (lbl, IGoto lbl')             = do 
    next <- nextInstr p lbl'
    return (m, next)
{- (pCall)
   l': begin f d' ∈ P
   M  = (L:L̄, l̄, R)
   M' = ({(d', L(s))}:L:L̄, l:l̄, R)
   --------------------------------------------------------------
   P ⊢ (M, l: d <- call f s) ⟶ (M', P(l'+1))
-}
-- Lab 4 Task 4.2
evalPA p bs m@(M (lf:lfs) ls r) (lbl, ICall _ (AVar f) s) = undefined -- TODO
{- (pBegin) 
   (l':ret) ∈ P, ∀(l'':ret) ∈ P: l'' >= l ⟹ l'' >= l'
   ------------------------------------------------------
   P ⊢ (M, l: begin f d) ⟶ (M, P(l'+1))
-}
evalPA p bs m (lbl, IBegin _ _) = undefined -- TODO
-- Lab 4 Task 4.2 end
{- (pRet1)
   M  = (L':L:L̄, l':l̄, R), (l': d <- call f s) ∈ P
   R' = R - {r_ret}
   M' = (L⊕(d, R(r_ret)):L̄, l̄, R')
   ------------------------------------------------------
   P ⊢ (M, l: ret) ⟶ (M', P(l'+1))
-}
-- Lab 4 Task 4.3
evalPA p bs m@(M (lfc:lf:restFs) (l':ls) r) (lbl, IRet) = undefined -- TODO
{- (pRet2)
   M = (L̄, [], R)
   ---------------------------------------
   P ⊢ (M, l: ret) ⟶ exit(R(r_ret))
   the program terminates with the value of the _r_ret register.
-}
evalPA p bs m@(M _ [] _) (lbl, IRet)                  = undefined -- TODO
evalPA p bs m (lbl, IRet) = Left "error: the label stack and the frame stack are inconsistent."
-- Lab 4 Task 4.3 end

-- | (pOp) helper, applying a binary integer operation 
binOp :: PAProg -> (Int -> Int -> Int) -> Opr -> Opr -> Opr -> M -> Label -> Either ErrMsg (M, LabeledInstr)
binOp p f dst src1 src2 m lbl = do 
    i1 <- lookup src1 m
    i2 <- lookup src2 m
    let m' = update dst (f i1 i2) m
    next <- nextInstr p (lbl + 1)
    return (m', next)

-- Lab 4 Task 4.3
-- | is the labeled instruction a (pRet2) termination?
isRet2 :: M -> LabeledInstr -> Bool
isRet2 = undefined -- TODO

-- | keep running p until the (pRet2) rule terminates the program.
runUntilRet :: PAProg -> Begins -> M -> LabeledInstr -> Either ErrMsg REnv
runUntilRet = undefined -- TODO

-- | Top level interpret function for a PA program.
interpret :: [LabeledInstr] -> Int -> Either ErrMsg Int 
interpret lis input = 
    let p  = foldl (\m (l,i) -> DM.insert l (l,i) m) DM.empty lis
        bs = getBegins lis
        m0 = M [DM.singleton "input" input] [] DM.empty
    in case getEntry lis of 
        Nothing -> Left "error: An empty PA program is given."
        Just li -> do 
            r <- runUntilRet p bs m0 li
            case DM.lookup "_r_ret" r of
                Nothing -> Left "error: trying to access an uninitialized register _r_ret"
                Just v  -> Right v
-- Lab 4 Task 4.3 end

-- | get the entry labeled instruction from a list of labeled instructions
getEntry :: [LabeledInstr] -> Maybe LabeledInstr
getEntry [] = Nothing 
getEntry lis = Just (head (sortOn fst lis))
