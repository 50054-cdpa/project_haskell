module Lang.Simp.Syntax.AST where

-- | The Statement data type 
data Stmt = Assign Var Exp -- ^ The constructor for an Assignment statement 
    | If Exp [Stmt] [Stmt] -- ^ The constructor for an If-else statement 
    | Nop                  -- ^ The constructor for a NOP statement 
    | While Exp [Stmt]     -- ^ The constructor for a While statement
    | Ret Var              -- ^ The consturctor for a Return statement
    deriving (Show, Eq) 


newtype Var = Var String deriving (Show, Eq, Ord) 

-- | The function `varname` returns the string repr of the variable name.  
varname :: Var -> String 
varname (Var n) = n 


-- | The Expression data type
data Exp = Plus Exp Exp -- ^ The constructor for a plus expression e1 + e2
    | Minus Exp Exp     -- ^ The constructor for a subtraction expression e1 - e2          
    | Mult Exp Exp      -- ^ The constructor for a multiplication expression e1 * e2
    | DEqual Exp Exp    -- ^ The constructor for an equality test expression e1 == e2
    | LThan Exp Exp     -- ^ The constructor for a less-than test expression e1 < e2
    | ConstExp Const    -- ^ The constructor for a constant expression, e.g. 1, True 
    | VarExp Var        -- ^ The constructor for a variable expression, e.g. x, foo 
    | ParenExp Exp      -- ^ The constructor for a parenthese expression, ( e )
    -- Lab 4 Task 1.1
    | CallExp Var Exp   -- ^ The constructor for a function application expression f(E)
    -- Lab 4 Task 1.1 end
    deriving (Show, Eq)

-- | The Constant data type 
data Const = IntConst Int   -- ^ The constructor for an integer constant 
    | BoolConst Bool        -- ^ The constructor for a boolean constant
    deriving (Show, Eq)


-- Lab 4 Task 1.1
-- | The Type data type 
-- (Type) T ::= int | bool | T -> T 
data Type = IntTy           -- ^ The constructor for the int type 
    | BoolTy                -- ^ The constructor for the bool type
    | FunTy Type Type       -- ^ The constructor for the function type T1 -> T2
    deriving (Show, Eq, Ord)

-- | The Function Declaration data type 
-- (Function Declaration) D ::= func f (x:T1) T2 {S}
data FuncDecl = FuncDecl 
    { fname    :: Var      -- ^ The function name f 
    , fparam   :: Var      -- ^ The formal argument x 
    , fparamTy :: Type     -- ^ The type of the formal argument T1 
    , fretTy   :: Type     -- ^ The return type T2 
    , fbody    :: [Stmt]   -- ^ The function body S 
    } deriving (Show, Eq)

-- | The Program data type 
-- (Program) P ::= D*; S*
data Program = Prog 
    { progDecls :: [FuncDecl] -- ^ The sequence of function declarations D* 
    , progStmts :: [Stmt]     -- ^ The sequence of main statements S* 
    } deriving (Show, Eq) 
-- Lab 4 Task 1.1 end
