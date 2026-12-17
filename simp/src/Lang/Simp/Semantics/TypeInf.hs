{-# LANGUAGE FlexibleInstances #-}
module Lang.Simp.Semantics.TypeInf where 

import qualified Data.Map as DM
import qualified Data.Set as DS 
import Control.Monad

import Lang.Simp.Syntax.AST  

-- | Type is defined in Lang.Simp.Syntax.AST, 
-- (Type) T ::= int | bool | T -> T

-- | extended type 
-- Lab 4 Task 2.1
data ExType = MonoType Type | TypeVar String 
    | ExFunTy ExType ExType   -- ^ function type for type inference, e.g. in (tApp)
    deriving (Show, Eq, Ord)
-- Lab 4 Task 2.1 end

type TypeEnv = DM.Map Var Type 


-- | type constraints
type TypeConstrs = DS.Set (ExType, ExType)



-- | extract type variables type from constaints
-- Lab 4 Task 2.1
-- extend the extraction to collect the variables inside `ExFunTy` 
-- components, e.g. by recursing over the structure of an `ExType`
getTVars :: TypeConstrs -> DS.Set String 
getTVars tcs = 
    DS.unions (map go (DS.toList tcs)) 
    where 
        go :: (ExType, ExType) -> DS.Set String
        go (TypeVar n1, TypeVar n2) = DS.fromList [n1,n2] 
        go (TypeVar n1, _)          = DS.singleton n1
        go (_, TypeVar n2)          = DS.singleton n2  
        go (_, _)                   = DS.empty
-- Lab 4 Task 2.1 end


-- | type substitution 
data TypeSubst = Empty -- ^ [] 
    | RevComp (String, ExType) TypeSubst -- ^ psi compose [type/a]
    deriving (Show, Eq)


-- | make a singleton type substitution 
singleton :: String -> ExType -> TypeSubst 
singleton name ty = RevComp (name,ty) Empty 


-- | composition of two type substitutions
-- | 
compose :: TypeSubst -> TypeSubst -> TypeSubst 
compose ts1 Empty = ts1 
compose ts1 (RevComp s ts2) = RevComp s (compose ts1 ts2)



class Substitutable a where 
    applySubst :: TypeSubst -> a -> a 

-- | apply type subst to an extended type
-- Lab 2 Task 2.1
instance Substitutable ExType where
    applySubst = undefined  -- fixme
-- Lab 2 Task 2.1 end

instance (Substitutable a, Substitutable b) => Substitutable (a,b) where
    applySubst psi (a,b) = (applySubst psi a, applySubst psi b) 


instance (Substitutable a) => Substitutable [a] where 
    applySubst psi as = map (applySubst psi) as 


-- | type inference type class 
class Infer a where 
    infer :: a -> TypeConstrs 


instance (Infer a) => Infer [a] where 
    infer as = foldl (\acc a -> DS.union acc (infer a)) DS.empty as 


instance Infer Stmt where 
    infer Nop               = DS.empty 
    infer (Assign x e)      = 
        let n = varname x
            alphax = TypeVar n 
        in case inferExp e of 
            (exTy, k) -> DS.insert (alphax, exTy) k
    infer (Ret x)           = DS.empty 
    -- Lab 2 Task 2.3
    infer (While cond b)    = undefined -- fixme 
    infer (If cond th el)   = undefined -- fixme
    -- Lab 2 Task 2.3 end 


{- (tFuncDecl)
   Γ ⊕ (f, T1 -> T2) ⊕ (x, T1) ⊢ S* : T2
   ------------------------------------------------------------
   Γ ⊢ func f (x:T1) T2 {S*} : T1 -> T2
   Implemented by collecting the constraints 
   (x, declared T1), (f, FunTy T1 T2), (retVar, T2) 
   together with the constraints from the body.
-}
-- Lab 4 Task 2.2
instance Infer FuncDecl where 
    infer fd = undefined -- TODO

-- | constrain the variable of the trailing return statement to the declared 
-- return type, following (tReturn) Γ ⊢ X : T ⊢ Γ ⊢ return X : T
retConstraints :: Type -> [Stmt] -> TypeConstrs 
retConstraints retTy stmts = undefined -- TODO
-- Lab 4 Task 2.2 end



inferExp :: Exp -> (ExType, TypeConstrs)
inferExp (ConstExp (IntConst v))    = (MonoType IntTy, DS.empty)
inferExp (ConstExp (BoolConst v))   = (MonoType BoolTy, DS.empty)
inferExp (VarExp v) = 
    let n = varname v
    in (TypeVar n, DS.empty)
inferExp (ParenExp e)               = inferExp e
-- Lab 2 Task 2.3
inferExp (Minus e1 e2)              = 
    case (inferExp e1, inferExp e2) of 
        ((exty1, k1), (exty2, k2)) -> 
            let k = DS.fromList [(exty1, MonoType IntTy), (exty2, MonoType IntTy)] `DS.union` k1 `DS.union` k2
            in (MonoType IntTy, k)
inferExp (Plus e1 e2)               = 
    case (inferExp e1, inferExp e2) of 
        ((exty1, k1), (exty2, k2)) -> 
            let k = DS.fromList [(exty1, MonoType IntTy), (exty2, MonoType IntTy)] `DS.union` k1 `DS.union` k2
            in (MonoType IntTy, k)
inferExp (Mult e1 e2)               = 
    case (inferExp e1, inferExp e2) of 
        ((exty1, k1), (exty2, k2)) -> 
            let k = DS.fromList [(exty1, MonoType IntTy), (exty2, MonoType IntTy)] `DS.union` k1 `DS.union` k2
            in (MonoType IntTy, k)
inferExp (DEqual e1 e2)              = 
    case (inferExp e1, inferExp e2) of 
        ((exty1, k1), (exty2, k2)) -> 
            let k = DS.fromList [(exty1, exty2)] `DS.union` k1 `DS.union` k2
            in (MonoType BoolTy, k)
inferExp (LThan e1 e2)              = 
    case (inferExp e1, inferExp e2) of 
        ((exty1, k1), (exty2, k2)) -> 
            let k = DS.fromList [(exty1, exty2)] `DS.union` k1 `DS.union` k2
            in (MonoType BoolTy, k)
-- Lab 2 Task 2.3 end 
{- (tApp)
   Γ ⊢ f : T1 -> T2    Γ ⊢ E : T1
   -------------------------------
   Γ ⊢ f(E) : T2
   Implemented by generating the constraint 
   (f, FunTy Ty(E) α) where α is a fresh type variable, 
   the returned type of the call, that must not collide with 
   the type variables of the program.
-}
-- Lab 4 Task 2.3
inferExp (CallExp f e) = undefined -- TODO
-- Lab 4 Task 2.3 end


-- | Unification type class 
class Unifiable a where
    mgu :: a -> Either String TypeSubst


-- | unify two extypes 
-- Lab 2 Task 2.2 
instance Unifiable (ExType,ExType) where
    -- Lab 4 Task 2.1
    -- unifying two function types: unify the parameter types, apply the 
    -- resulting substitution, then unify the return types and compose 
    -- the two unifiers.
    mgu (ExFunTy t1 t2, ExFunTy t3 t4) = undefined -- TODO
    -- Lab 4 Task 2.1 end
    mgu (exTy1, exTy2) = Left ("error: unable to unify " ++ show exTy1 ++ " with " ++ show exTy2) -- fixme


-- | unifying a list of unifaibles
instance (Unifiable a, Substitutable a) => Unifiable [a] where
    mgu []      = Right Empty 
    mgu (x:xs)  = undefined -- fixme 
-- Lab 2 Task 2.2 end


-- | unifying a set of type constraints (i.e. a set of (ExType, ExType))
instance Unifiable TypeConstrs where 
    mgu tyconstrs = mgu (DS.toList tyconstrs)



-- | grounding a type variable's name given a type substitution 
ground :: String -> TypeSubst -> Either String Type
ground name subst = groundExType (applySubst subst (TypeVar name))


-- Lab 4 Task 2.4
-- | grounding an extended type to a type
groundExType :: ExType -> Either String Type 
groundExType (MonoType t)   = Right t
groundExType (TypeVar name) = Left $ "error: type inference failed. " ++ name ++ "'s type cannot be grounded."
-- extend to ground ExFunTy t1 t2 into FunTy (ground t1) (ground t2)
groundExType (ExFunTy t1 t2) = undefined -- TODO
-- Lab 4 Task 2.4 end


-- Lab 4 Task 2.4
-- | extend to take a `Program`: the constraints of the whole program are 
-- the union of the constraints of the declarations and of the main statements
typeInf :: Program -> Either String TypeEnv 
typeInf (Prog decls stmts) = 
    let typeConstraints :: TypeConstrs
        typeConstraints = undefined -- TODO: union of the constraints of 
                                    -- the declarations and of the main 
                                    -- statements
    in case mgu typeConstraints of 
        Left err    -> Left err
        Right subst -> 
            let varnames = DS.toList (getTVars typeConstraints)
                agg :: TypeEnv -> String -> Either String TypeEnv 
                agg acc varname = do 
                    ty <- ground varname subst
                    return (DM.insert (Var varname) ty acc)
            in foldM agg DM.empty varnames
-- Lab 4 Task 2.4 end
