# 50.054 Project Lab 4 (0%)

## Deadline - up to you

In the previous lab, we completed the SSA construction, the liveness analysis and the Wasm backend.

If you have trouble completing lab 3, you can send the instructor an email to ask for the sample solution. 

In this lab, we extend the SIMP compiler with **functions and function calls**. The extension is specified by the lecture notes:

* [Memory management and function calls](https://50054-cdpa.github.io/notes/memory_management/)

To keep this lab small, our functions have **exactly one parameter** and return **exactly one value**. The heap part of the notes (`alloc`/`free`/`ref`/`deref`, arrays and registry `G`) is **not** in the scope of this lab.

## The extended SIMP

A program is now a sequence of function declarations followed by the main statements.

```
(Program)              P ::= D*; S*
(Function Declaration) D ::= func f (x:T1) T2 {S}
(Expression)           E ::= ... | f(E)
```

An example program (`data/fact.simp`) computing 5!:

```
func fact (n:int) int {
    if (n < 2) { r = 1; } else { m = fact(n - 1); r = n * m; }
    return r;
}
y = fact(5);
return y;
```

## Tasks for this Lab

The main tasks for this lab include

1. Extending the syntax of SIMP with function declarations and calls.
1. Extending the type inference of SIMP with function declarations and calls.
1. Extending the Pseudo Assembly IR and the IR code generation with the `begin` and `call` instructions.
1. Extending the PA interpreter with the call stack of the notes.
1. Extending the SIMP big step interpreter with a function environment and a stack of variable environments.
1. Optional extension: generating Wasm code for functions.

Task 1 must be done before the others. Task 2 - 5 are independent of each other, but together they must make the example program above run (`simp -i`) and type check.

## Locating the exercise sites

Each exercise site in the reference solution is marked by a pair of comments, e.g.

```haskell
-- Lab 4 Task 3.2
...
-- Lab 4 Task 3.2 end
```

You can list all the sites with

```
grep -rn "Lab 4 Task" src
```

Run the tests of one task with, e.g.

```
cabal test --test-options="-m Lang.Simp.Interpreter.PAIntSpec"
```

## Task 1 - Syntax extension

Extend the lexer and the parser so that programs of the extended grammar can be parsed, and the AST carries the function declarations.

### Sub Task 1.1 - AST extension

In `src/Lang/Simp/Syntax/AST.hs` (sites `Lab 4 Task 1.1`) we add the function application expression to `Exp`, and the new `Type`, `FuncDecl` and `Program` data types. (We've done this in the template for you, hence there is no change required here.)

```haskell
data Exp = ... 
    | CallExp Var Exp   -- ^ f(E)

-- | The Type data type 
-- (Type) T ::= int | bool | T -> T 
data Type = IntTy           
    | BoolTy                
    | FunTy Type Type       -- ^ the function type T1 -> T2
    deriving (Show, Eq, Ord)

-- | (Function Declaration) D ::= func f (x:T1) T2 {S}
data FuncDecl = FuncDecl 
    { fname    :: Var      
    , fparam   :: Var      
    , fparamTy :: Type     
    , fretTy   :: Type     
    , fbody    :: [Stmt]   
    } deriving (Show, Eq)

-- | (Program) P ::= D*; S*
data Program = Prog 
    { progDecls :: [FuncDecl] 
    , progStmts :: [Stmt]     
    } deriving (Show, Eq)
```

`Type` is used by later tasks (the type checker grounds inferred types to it), so give the derived instances some thought (`Ord` is needed for the type environment).

### Sub Task 1.2 - Lexer extension

In `src/Lang/Simp/Syntax/Lexer.hs` (sites `Lab 4 Task 1.2`) extend the token set with the `:` symbol and the `func`, `int` and `bool` keywords:

* we've added the constructors `Colon`, `FuncKW`, `IntTyKW` and `BoolTyKW` to `LToken` and to `srcLoc`;
* your task is to write the lexers, following the pattern of the existing keyword lexers, e.g.

```haskell
lColon :: Parser LEnv LToken
lColon = do
    { c <- sat (':' ==) "expecting a ':'"
    ; ln <- get getLine
    ; cl <- get getCol
    ; return (Colon (SrcLoc ln cl))
    }

lFuncKW :: Parser LEnv LToken
lFuncKW = undefined -- TODO

-- | lIntTyKW lexes the `int` type keyword, lBoolTyKW lexes `bool`
lIntTyKW  :: Parser LEnv LToken
lIntTyKW  = undefined -- TODO
lBoolTyKW :: Parser LEnv LToken
lBoolTyKW = undefined -- TODO
```

* register them in `lexOne`. The keyword lexers must be tried with `attempt` **before** `lIdTok`: `attempt` backtracks the characters consumed by a partially matched keyword, so `func`/`int`/`bool` are lexed as keywords while identifiers that merely start with them (e.g. `interesting`) are still lexed as identifiers. Note that `catchError` (used by `choice`/`choices`) does *not* backtrack, see Sub Task 1.3.

### Sub Task 1.3 - Parser extension

In `src/Lang/Simp/Syntax/Parser.hs` (sites `Lab 4 Task 1.3`):

* change the type of the top level `parser` to `Parser PEnv Program` and write `pProgram`, `pDeclss` and `pFuncDecl` following the grammar, e.g.

```haskell
pProgram :: Parser PEnv Program
pProgram = do 
    decls <- pDeclss
    stmts <- pStmts
    return (Prog decls stmts)

pDeclss :: Parser PEnv [FuncDecl]
pDeclss = many (attempt pOne) 
    where 
        pOne = do 
        { pSpaces
        ; d <- pFuncDecl
        ; pSpaces
        ; return d
        }

-- | func f (x:T1) T2 {S}
pFuncDecl :: Parser PEnv FuncDecl
pFuncDecl = undefined -- TODO

-- | (Type annotation) T ::= int | bool
pType :: Parser PEnv Type
pType = choice pIntTyKW pBoolTyKW
```

* extend the expression grammar with applications: `F ::= X | C | (E) | f(E)`. `f(E)` is ambiguous with the variable rule - the parser consumes `f` and only then sees whether a `(` follows. Write `pAppExp` and put it **before** `pVarExp` in the alternatives of `pExp3`, guarded by `attempt` so that the failed application backtracks and `f` can still be parsed as a variable:

```haskell
pAppExp :: Parser PEnv Exp
pAppExp = attempt $ do 
    f <- pVar
    pSpaces 
    pLParen
    e <- pExp 
    pRParen
    return (CallExp f e)
```

Without `attempt`, an expression such as `x = y;` fails the whole parse: `catchError` does not backtrack once tokens have been consumed.
However the above is just a stub. **It might need to be completely rewritten depending on how the left-recursion of `pExp` was eliminated in the Lab 1 Sub Task 1.2.**.

* add the token parsers `pFuncKW`, `pColon`, `pIntTyKW` and `pBoolTyKW` following the existing pattern.

### Tests for Task 1

Tests for the lexer and parser of the extension are in `test/Lang/Simp/Syntax/LexerSpec.hs` and `test/Lang/Simp/Syntax/ParserSpec.hs`.

```
cabal test --test-options="-m Lang.Simp.Syntax"
```

## Task 2 - Type inference extension

Extend the Hindley/Milner style type inference in `src/Lang/Simp/Semantics/TypeInf.hs` with the rules of the notes:

```
(tFuncDecl) Γ ⊕ (f, T1 -> T2) ⊕ (x, T1) ⊢ S* : T2
            ------------------------------------------------
            Γ ⊢ func f (x:T1) T2 {S*} : T1 -> T2

(tApp)      Γ ⊢ f : T1 -> T2     Γ ⊢ E : T1
            --------------------------------
            Γ ⊢ f(E) : T2
```

### Sub Task 2.1 - Extended type with function types

Inference works on the `ExType` extended type domain. We've added a function type constructor to it (site `Lab 4 Task 2.1`):

```haskell
data ExType = MonoType Type | TypeVar String 
    | ExFunTy ExType ExType   -- ^ function type for type inference, e.g. in (tApp)
```

Your task is to extend every function that pattern matches on `ExType`:

* `getTVars`/`exTypeVars` (site `Lab 4 Task 2.1`) must collect the variables of both components (this is already done);
* the `applySubst` instance of `ExType` (inside the `Lab 2 Task 2.1` site) must recurse into `ExFunTy` (apply the substitution to both components);
* `mgu` (inside the `Lab 2 Task 2.2` site) needs a case for two function types - unify the parameter types, apply the resulting substitution, then unify the return types and compose the two unifiers.

```haskell
mgu (ExFunTy t1 t2, ExFunTy t3 t4) = undefined -- TODO
```

Also study what happens if `ExFunTy` is unified with a `MonoType` (it should fail with a readable message).

### Sub Task 2.2 - Typing function declarations (tFuncDecl)

Write the `Infer FuncDecl` instance and the helper that types the return statement (sites `Lab 4 Task 2.2`):

```haskell
instance Infer FuncDecl where 
    infer fd = undefined -- TODO 
        -- generate the constraints
        --   (x, declared T1), (f, ExFunTy T1 T2)
        -- and the constraints of the body.

-- | constrain the variable of the trailing return statement to the 
-- declared return type, (tReturn) Γ ⊢ X : T ⊢ Γ ⊢ return X : T
retConstraints :: Type -> [Stmt] -> TypeConstrs 
retConstraints retTy stmts = undefined -- TODO
```

Note that unlike the old `tRet` rule which produced no constraint, the declared return type of a function must be enforced on the variable of its final `return` statement, otherwise a body may return any type.

### Sub Task 2.3 - Typing applications (tApp)

Extend `inferExp` with the `CallExp` case (site `Lab 4 Task 2.3`):

```haskell
inferExp (CallExp f e) = undefined -- TODO
    -- for f(E): infer E => (Ty(E), k); 
    -- return the constraint (f, ExFunTy Ty(E) alpha) for a fresh type
    -- variable alpha, with result type alpha.
```

The fresh type variable name must not collide with any variable name of the program - the reference solution prefixes the function name, e.g. `"alpha_" ++ fname`. Since `typeInf` resolves every type variable that appears in the constraints (including the function name itself), a call site can simply constrain the *function variable* `f` against `ExFunTy Ty(E) alpha`, and the declaration and the call sites of `f` share its inferred type. Recursive functions are typed without problem: all occurrences only constrain the same type variable.

### Sub Task 2.4 - Grounding and the program driver

* extend `groundExType` (site `Lab 4 Task 2.4`) to ground `ExFunTy t1 t2` into `FunTy (ground t1) (ground t2)`;
* extend `typeInf` (site `Lab 4 Task 2.4`) to take a `Program`: the constraints of the whole program are the union of the constraints of the declarations and of the main statements.

### Tests for Task 2

The extended test cases are in `test/Lang/Simp/Semantics/TypeInfSpec.hs`.

```
cabal test --test-options="-m Lang.Simp.Semantics.TypeInfSpec"
```

## Task 3 - IR and code generation extension

### Sub Task 3.1 - Extended Pseudo Assembly

In `src/Lang/Simp/IR/PseudoAssembly.hs` (sites `Lab 4 Task 3.1`), we've added the two new instructions of the notes' extended PA:

```
(Instruction) i ::= ... | begin f d | d <- call f s
```

```haskell
data Instr = ...
    | IBegin AVar AVar     -- ^ begin f d, f is a function name, d the formal argument 
    | ICall Opr AVar Opr   -- ^ d <- call f s, f is a function name
```

Think about `allVars` (site `Lab 4 Task 3.1`, which is also already provided.): the data-flow, SSA and liveness analyses resolve the operands of the instructions they are given. For `IBegin` report the formal argument (it is *defined* in a stack frame, its name must be a known variable); for `ICall` report the destination and the source but *not* the function name (it is not a temp variable). Without these cases the analyses of a program with calls treat names as undefined or drop them.

### Sub Task 3.2 - Code generation for declarations (m2FuncDecl)

Extend both code generators (`src/Lang/Simp/IR/MaximalMunch.hs` and `src/Lang/Simp/IR/MMUpDown.hs`, sites `Lab 4 Task 3.2`) with the `Cogen FuncDecl` and `Cogen Program` instances:

```
    L is a fresh label
    G(S) |- lis
    ------------------------------------------------------------------ (m2FuncDecl)
    G(func f (x:T1) T2 {S}) |- [L: begin f x] ++ lis

    G(D*) |- lis1      G(S*) |- lis2
    --------------------------------------------------------------- (Prog)
    G(D*; S*) |- lis1 ++ lis2
```

The declarations are generated before the main statements so that the `begin` instructions of the functions get smaller labels than the call sites in the main program.

### Sub Task 3.3 - Code generation for applications (m2App)

Extend the expression code generators with the `CallExp` cases (sites `Lab 4 Task 3.3`):

```
    G(t)(E) |- instrs, t is a fresh var
    L is a fresh label
    ---------------------------------------------------------------- (m2App)
    G(X)(f(E)) |- instrs ++ [L: X <- call f t]        (downward, MaximalMunch)

    GE(E) |- (up_e, down_e), t is a fresh var, L is a fresh label
    ------------------------------------------------------------- (m2App)
    GE(f(E)) |- (t, down_e ++ [L: t <- call f up_e])  (up/down, MMUpDown)
```

### Tests for Task 3

The extended test cases are in `test/Lang/Simp/IR/MaximalMunchSpec.hs` and `test/Lang/Simp/IR/MMUpDownSpec.hs`.

```
cabal test --test-options="-m Lang.Simp.IR.MaximalMunchSpec"
cabal test --test-options="-m Lang.Simp.IR.MMUpDownSpec"
```

The CFG, DF and SSA test suites also exercise programs with calls; run them as a regression check with

```
cabal test --test-options="-m Lang.Simp.IR"
```

## Task 4 - PA interpreter with the call stack

`src/Lang/Simp/Interpreter/PAInt.hs` implemented the small step semantics of PA in lab 2. This task rewrites it to execute the extended PA.

### Sub Task 4.1 - The memory model

We've rewritten the state of the interpreter along the machine model of the notes (sites `Lab 4 Task 4.1`):

```
(PA Stack Frame)            L  ⊆ (t × c)
(PA Register Environment)   R  ⊆ (r × c)
(PA Memory Environment)     M  ::= (L̄, l̄, R)
```

`L̄` is the stack of stack frames (the head is the current one) and `l̄` is the stack of the labels of the suspended call instructions; together they form the call stack. In the implementation:

```haskell
type LEnv = DM.Map String Int          -- a stack frame L
type REnv = DM.Map String Int          -- the register environment R
data M = M
    { frames :: [LEnv]                 -- L̄
    , lstack :: [Label]                -- l̄
    , regs   :: REnv                   -- R
    }
```

Note the difference with the lab 2 interpreter: registers live only in `R`, temp variables only in the *current frame*. Adjust `update`/`lookup` (site `Lab 4 Task 4.1`) accordingly - `Temp` names are read from and written to the top frame, `Regstr` names to `R`.

### Sub Task 4.2 - The call stack rules (pCall, pBegin)

A PA program is a flat list of labeled instructions; the body of every function is delimited by its `begin` instruction and its `ret` instruction. Implement (sites `Lab 4 Task 4.2`)

```haskell
-- | (pBegin) extract the begins mapping: function name -> label of its 
-- begin instruction.
getBegins :: [LabeledInstr] -> DM.Map String Label
getBegins = undefined -- TODO
```

and the corresponding cases of `evalPA`:

```
(pCall)  l': begin f d' ∈ P
         M  = (L:L̄, l̄, R)        M' = ({(d', L(s))}:L:L̄, l:l̄, R)
         ------------------------------------------------------------------
         P ⊢ (M, l: d <- call f s) ⟶ (M', P(l'+1))

(pBegin) (l':ret) ∈ P, ∀(l'':ret) ∈ P: l'' >= l ⟹ l'' >= l'
         ------------------------------------------------------
         P ⊢ (M, l: begin f d) ⟶ (M, P(l'+1))
```

`pCall` pushes a *fresh* callee frame mapping only the formal parameter to the evaluated actual parameter (the callee cannot see the caller's variables) on top of the parent frame, and records the label of the call instruction in `l̄`. `pBegin` handles a control flow that falls into a function body - normally unreachable, since a call jumps to the instruction *after* `begin` - by jumping to the instruction after the *nearest `ret` following the begin label*.

### Sub Task 4.3 - The return rules (pRet1, pRet2) and the driver

Implement the two `IRet` cases of `evalPA` (site `Lab 4 Task 4.3`):

```
(pRet1)  M  = (L':L:L̄, l':l̄, R), (l': d <- call f s) ∈ P
         R' = R - {r_ret}          M' = (L ⊕ (d, R(r_ret)):L̄, l̄, R')
         ------------------------------------------------------
         P ⊢ (M, l: ret) ⟶ (M', P(l'+1))

(pRet2)  M = (L̄, [], R)
         ---------------------------------------
         P ⊢ (M, l: ret) ⟶ exit(R(r_ret))
```

`pRet1` finds the suspended `call` instruction through the label on top of `l̄`, writes `_r_ret` into its destination operand *of the parent frame*, pops both stacks and removes `_r_ret` from the registers. `pRet2` terminates the program; implement the driver `isRet2`/`runUntilRet` and the top level `interpret` (site `Lab 4 Task 4.3`), which starts with one frame `{"input" : input}` and an empty label stack, and returns the value of `_r_ret`.

### Tests for Task 4

The extended test cases are in `test/Lang/Simp/Interpreter/PAIntSpec.hs`.

```
cabal test --test-options="-m Lang.Simp.Interpreter.PAIntSpec"
```

## Task 5 - Big step interpreter extension

Extend `src/Lang/Simp/Interpreter/SimpInt.hs` with the rules of the notes' extended SIMP:

```
(bApp)   Δ̄ ⊢ E ⇓ V    (f, func f (x:T1) T2 {S}) ∈ FunEnv
         Δ = {(x, V)}
         (Δ:Δ̄, S) ⇓ (Δ', Δ̄'; return y),    (y, V') ∈ Δ'
         ------------------------------------------------
         Δ̄ ⊢ f(E) ⇓ V'

(bProg)  FunEnv = {(f, func f (x:T1) T2 {S}) | declaration of f}
         (Δ0; S*) ⇓ Δ'      the last statement of S* is return X, (X, V) ∈ Δ'
         ---------------------------------------------------------------
         P ⇓ V
```

### Sub Task 5.1 - Function environment and environment stack

We've added the environments (site `Lab 4 Task 5.1`)

```haskell
type DeltaStack = [Delta]                        -- Δ̄, the head is current
type FunEnv = DM.Map Var FuncDecl               -- f ↦ its declaration
```

and thread the `FunEnv` as an extra first parameter through `evalExp` and the `Evaluable` instances (the shape of the rules is unchanged), replacing the single `Delta` by a `DeltaStack`: assignments update the *head* environment, variable lookups read the head environment. A function body is evaluated with a fresh frame `{(x, V)}` pushed on the stack; the frames of the caller are not visible in the callee.

### Sub Task 5.2 - The application rule (bApp)

Add the `CallExp` case to `evalExp` (site `Lab 4 Task 5.2`). The result value of the body is the value of the variable of the body's last `return` statement in the *callee* frame before it is popped - reuse `getLastRetVar` on the function body.

### Sub Task 5.3 - Programs (bProg)

Add the program driver `interpret :: Program -> Int -> Either ErrMsg Const` (site `Lab 4 Task 5.3`): build the `FunEnv` from the declarations, evaluate the main statements in a stack whose single bottom frame binds `input`, and return the value of the returned variable.

### Tests for Task 5

The extended test cases are in `test/Lang/Simp/Interpreter/SimpIntSpec.hs`.

```
cabal test --test-options="-m Lang.Simp.Interpreter.SimpIntSpec"
```

When tasks 1 - 5 are complete, the whole pipeline works:

```
cabal run simp -- -i data/fact.simp 0     --  prints 120
```

## Task 6 - Optional extension: Wasm code for functions

The Wasm backend of lab 3 compiled the whole program as one Wasm function. Extend `src/Lang/Simp/Backend/Wasm.hs` to compile each SIMP function as its own Wasm function of signature `(i32) -> i32`, so that PA `call` maps to a Wasm `call`:

```
(wCall)  M |-_{src} s => wis      W(f) = f_idx
         ------------------------------------------------------
         M |- l: t <- call f s; lis => [ M(t) = call f_idx(wis) ] + wis'

(wBegin) skip - the function body is compiled as a separate function.
```

Suggested decomposition (sites `Lab 4 Task 6.1` - `Lab 4 Task 6.4`):

1. Split a PA program into its function blocks (`begin f x ... ret`, both inclusive) and the remaining main program (`splitFunBlocks`/`collectFunBlock`).
1. `generateMEnv` maps the names occurring in one block to Wasm locals; the *entry parameter* (`input` for the main program, the formal argument for a function block) becomes the block function's i32 parameter instead of a local.
1. Extend `convertInstr` with the `IBegin` (skip) and `ICall` (`call`) cases, reading the Wasm function reference for a PA function name from the function environment.
1. Assemble the module with the builder: forward declare every function block with `declare i32 [I32]` (so that recursive calls can refer to the handle), compile the main program as the exported function, then `implement` each declared function body.

### Tests for Task 6

The test cases are in `test/Lang/Simp/Backend/WasmSpec.hs`; they compile programs and run the modules with the Wasm interpreter from the `haskell-wasm` subproject.

```
cabal test --test-options="-m Lang.Simp.Backend.WasmSpec"
```

You can also check the generated module by hand:

```
cabal run simp -- -c data/fact.simp fact.wasm main
```

```
wasmtime --invoke main fact.wasm 10
```

## Extension ideas

Ideas if you want to go beyond the lab (discuss with the instructor first):

1. Functions with multiple parameters (extend `FuncDecl`, `CallExp`, `ICall` and the machine rules of the notes).
1. The heap: arrays `T[E]`, `alloc`/`free`, and the `ref`/`deref` instructions with the registries of the notes.

## End of Lab 4
