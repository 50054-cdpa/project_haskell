{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DataKinds #-}
module Lang.Simp.Backend.Wasm where


import qualified Data.Map as DM
import Control.Monad 
import Control.Monad.Reader (ReaderT, ask, runReaderT)
import Debug.Trace (trace)
import Language.Wasm.Builder
import Language.Wasm.Structure
import Language.Wasm
import Data.ByteString

import qualified Data.Text.Lazy as DTL 

import Prelude hiding (writeFile, and)
import Lang.Simp.IR.PseudoAssembly
import Data.Proxy



{- 
(Wasm Instructions) wis ::= wi ; wis | [] 
(Wasm Instruction) wi   ::= pi  | bi 
(Plain Instruction) pi  ::= nop | br L | brIf L | return | get n | set n | const c | add | sub | mul | eq | lt 
(Block Instruction) bi  ::= block { wis } | loop { wis } | if { wis } else { wis }
(Level) L               ::= 0 | 1 | 2 | ... 
(Variables) n           ::= x | y | z | ...  


(Wasm Environment) \delta \subseteq n x c
(Value Stack)         s ::= _,_ | c,_ | c,c 
(Block Stack)         B :: [] | (bi,wis); B


Operattional Semantics   (\Delta, S , wis, B) --> (\Delta', S', wis', B') 

(tee)??

(get1)          (\Delta, _, _, get n; wis, B) --> (\Delta, \Delta(n), _, wis, B)

(get2)          (\Delta, c, _, get n; wis, B) --> (\Delta, c, \Delta(n), wis, B)

(set)           (\Delta, c, _, set n; wis; B) --> (\Delta \oplus (n,c), _, _, wis, B)

(const1)        (\Delta, _, _, const c; wis, B) --> (\Delta, c, _, wis, B)

(const2)        (\Delta, c0, _, const c1; wis, B) --> (\Delta, c0, c1, wis, B)

(add)           (\Delta, c0, c1, add; wis, B) --> (\Delta, c0+c1, _, wis, B) 

(sub)           (\Delta, c0, c1, sub; wis, B) --> (\Delta, c0-c1, _, wis, B) 

(mul)           (\Delta, c0, c1, mul; wis, B) --> (\Delta, c0*c1, _, wis, B) 

                                c0 == c1
(eq1)           ------------------------------------------------------------
                (\Delta, c0, c1, eq; wis, B) --> (\Delta, 1, _, wis, B)


                                c0 /= c1
(eq2)           ------------------------------------------------------------
                (\Delta, c0, c1, eq; wis, B) --> (\Delta, 0, _, wis, B)



                                c0 < c1
(lt1)           ------------------------------------------------------------
                (\Delta, c0, c1, lt; wis, B) --> (\Delta, 1, _, wis, B)


                                c0 >= c1
(lt2)           ------------------------------------------------------------
                (\Delta, c0, c1, lt; wis, B) --> (\Delta, 0, _, wis, B)



(br0Block)      (\Delta, r0, r1, br 0, (block {wis'}, wsi'');B ) --> (\Delta, r0, r1, wis'', B)

(br0Loop)       (\Delta, r0, r1, br 0, (loop {wis'}, wsi'');B ) --> (\Delta, r0, r1, wis', (loop {wis'}, wis'');B)

(brn)           (\Delta, r0, r1, br n, (bi, wis);B ) --> (\Delta, r0, r1, br (n-1), B)

(brIfTn)        (\Delta, 1, _, brIf n;wis, (bi, wsi');B ) --> (\Delta, 1, _, brIf (n-1);wis, B)

(brIfT0Block)   (\Delta, 1, _, brIf 0;wis, (block {wis'}, wis'');B ) --> (\Delta, _, _, wis'', B)

(brIfT0Loop)    (\Delta, 1, _, brIf 0;wis, (loop {wis'}, wis'');B ) --> (\Delta, _, _, wis', (loop {wis'}, wis'');B)

(brIfF)         (\Delta, 0, _, brIf n;wis, B) --> (\Delta, _, _, wis, B)

(block)         (\Delta, r0, r1, block {wis};wis', B) --> (\Delta, r0, r1, wis, (block {wis}, wis'); B)

(loop)          (\Delta, r0, r1, lopp {wis};wis', B) --> (\Delta, r0, r1, wis, (loop {wis}, wis'); B)

(ifT)           (\Delta, 1, _, if {wis} else {wis'};wis'', B) --> (\Delta, _, _, wis, (block {wis}, wis'');B)

(ifF)           (\Delta, 0, _, if {wis} else {wis'};wis'', B) --> (\Delta, _, _, wis', (block {wis'}, wis'');B)

(nop)           (\Delta, r0, r1, nop;wis, B ) --> (\Delta, r0, r1, wis, B )

(empty)         (\Delta, r0, r1, [], (bi, wis');B ) --> (\Delta, r0, r1, wis', B )


-}




-- Lab 4 Task 6.1
{-
PA to Wasm conversion for the extended PA (with begin/call). 

Each PA function block `l: begin f d; ...; l': ret` is converted to a Wasm 
function of signature (i32) -> i32; the function blocks are forward declared 
(Language.Wasm.Builder declare) so that calls, including recursive ones, 
can refer to their indices; the main program is converted to the exported 
Wasm function.

(wCall)     
    M |-_{src} s => wis      W(f) = f_idx
    ------------------------------------------------------
    M |- l: t <- call f s; lis => [ M(t) = call f_idx (wis) ] + wis'
-}

-- | VarEnv M_v maps PA temp variable names to Wasm local variables
type VarEnv = DM.Map String (Loc I32)

-- | FnEnv M_f maps PA function names to Wasm function references
type FnEnv = DM.Map String (Fn (Proxy I32))

-- | M is the code generation environment, a pair of a variable 
-- environment and a function environment
type M = (VarEnv, FnEnv)

-- | A PA function block: (function name, formal argument, the labeled 
-- instructions from begin to ret, both inclusive)
type FunBlock = (String, String, [LabeledInstr])

-- | Split a PA program into its function blocks and the remaining 
-- (main) program.
splitFunBlocks :: [LabeledInstr] -> ([FunBlock], [LabeledInstr])
splitFunBlocks = undefined -- TODO

-- | collect the instructions of a function block, the block ends with 
-- (and includes) the first ret instruction.
collectFunBlock :: [LabeledInstr] -> [LabeledInstr] -> ([LabeledInstr], [LabeledInstr])
collectFunBlock = undefined -- TODO
-- Lab 4 Task 6.1 end

-- Lab 4 Task 6.2
-- | Generate the M environment and generate the variable declarations.
-- entryParam is bound to the (single) i32 parameter of the Wasm function: 
-- "input" for the main program, the formal argument for a function block; 
-- the other names of the block become local variables.
generateMEnv :: String -> FnEnv -> [LabeledInstr] -> GenFun M
generateMEnv entryParam fnEnv lis = undefined -- TODO
-- Lab 4 Task 6.2 end


            



convertInstr :: M -> [LabeledInstr] -> GenFun (Proxy I32)
convertInstr m [] = return Proxy
convertInstr m (li:lis) = case li of
    {-
            M |-_{src} s => wis1    
    (wReturn)-------------------------------------------
            M |- l : rret <- s; l2: ret; => [wis1] + [return]
     in fold form
            M |-_{src} s => wis1     
    (wReturn)-------------------------------------------
            M |- l : rret <- s; l2: ret; => ret wis1
    -}
    (l, IMove (Regstr "_r_ret") s) | not (Prelude.null lis) && isIRet (snd $ Prelude.head lis) -> 
        ret (convertSrcOpr m s) 

    {-
            M |-_{src} s => wis1     M |- lis => wis2
    (wMove)-------------------------------------------
            M |- l : t <- s; lis => [wis1] + [ set M(t)] + wis2
     in fold form
            M |-_{src} s => wis1     M |- lis => wis2
    (wMove)-------------------------------------------
            M |- l : t <- s; lis => [ M(t) = wis1 ] + wis2
    -}
    (l, IMove t s) -> do
        convertDstOpr m t .= convertSrcOpr m s
        convertInstr m lis

    (l1, IDEqual t s1 s2) -> case lis of
        (l2, IIfNot t l3):lis' ->
            case lookup (l3-1) lis' of
                Nothing -> error $ "convertInstr failed: the labels " ++ show (l3-1) ++ " " ++ show l3 ++ " are not continuous"
                {-        
                        (l3-1):goto l4 \in lis'      l4 == l1
                        lis1, lis2 = split(l3, lis') 
                        M |-_{src} s1 => wis1    M |-_{src} s2 => wis2  
                        M |- lis1 => wis3        M|- lis2 => wis4
                (wEqLoop) -----------------------------------------------------------
                        M |- l1: t <- s1 == s2; l2 ; ifn t goto l3; lis' => 
                            wis1 + wis2 + [ eq, if { loop { wis3 + wis1 + wis2 + [ eq; brIf 0] } } else { nop } ] + wis4
                
                  in fold form       
                        (l3-1):goto l4 \in lis'      l4 == l1
                        lis1, lis2 = split(l3, lis') 
                        M |-_{src} s1 => wis1    M |-_{src} s2 => wis2  
                        M |- lis1 => wis3      M|- lis2 => wis4
                (wEqLoop) -----------------------------------------------------------
                        M |- l1: t <- s1 == s2; l2 ; ifn t goto l3; lis' => 
                            [ if (wis1 `eq` wis2) { loop { wis3;  wis1 `eq` wis 2; brIf 0 } } else { nop } ] + wis4
                -}
                Just (IGoto l4) | l4 == l1 -> case splitAtLbl l3 lis' of
                    (lis1, lis2) -> do
                        -- `while pred wis` is a short hand for   
                        -- `if pred { loop { wis;  pred ; brIf 0 } } else { nop }`
                        --  which is defined in Builder.hs
                        while (convertSrcOpr m s1 `eq` convertSrcOpr m s2) $ do
                            { convertInstr m lis1 ; return () }
                        convertInstr m lis2
                {-        
                        (l3-1):goto l4 \in lis'      l4 /= l1
                        lis1, lis2 = split(l3, lis') 
                        lis3, lis4 = split(l4, lis2)
                        M |-_{src} s1 => wis1    M |-_{src} s2 => wis2  
                        M |- lis1 => wis3        M |- lis3 => wis4   M |- lis4 => wis5
                (wEqIf) -----------------------------------------------------------
                        M |- l1: t <- s1 == s2; l2 ; ifn t goto l3; lis' => 
                            wis1 + wis2 + [ eq, if { wis3 } else { wis4 } ] + wis5
                
                 in fold form       
                        (l3-1):goto l4 \in lis'      l4 /= l1
                        lis1, lis2 = split(l3, lis') 
                        is3, lis4 = split(l4, lis2)
                        M |-_{src} s1 => wis1    M |-_{src} s2 => wis2  
                        M |- lis1 => wis3        M |- lis3 => wis4   M |- lis4 => wis5
                (wEqIf) -----------------------------------------------------------
                        M |- l1: t <- s1 == s2; l2 ; ifn t goto l3; lis' => 
                            [ if (wis1 `eq` wis2) { wis3 } else { wis4 } ] + wis5
                -}
                                | otherwise -> case splitAtLbl l3 lis' of
                    (lis1, lis2) -> case splitAtLbl l4 lis2 of
                        (lis3, lis4) -> do
                            if' () (convertSrcOpr m s1 `eq` convertSrcOpr m s2)
                                ( do { convertInstr m lis1 ; return () })
                                ( do { convertInstr m lis3 ; return () })
                            convertInstr m lis4
                Just _ -> error $ "convertInstr failed: the labeled instruction before the else branch " ++ show (l3-1) ++  "is not a goto."
                {-         
                        M |-_{src} s1 => wis1    M |-_{src} s2 => wis2  
                        M |- lis' => wis3        
                        head(lis') is not an ifn instruction.
                (wEq) -----------------------------------------------------------
                        M |- l: t <- s1 == s2; lis' =>  wis1 + wis2 + [ eq ] + wis3
                
                in fold form       
                        M |-_{src} s1 => wis1    M |-_{src} s2 => wis2  
                        M |- lis => wis3        
                        head(lis) is not an ifn instruction.
                (wEq) -----------------------------------------------------------
                        M |- l: t <- s1 == s2; lis =>  wis1 `eq` wis2 + wis3                -}
        _ -> do
            convertSrcOpr m s1 `eq` convertSrcOpr m s2
            convertInstr m lis

        

    (l1, ILThan t s1 s2) -> case lis of
        (l2, IIfNot t l3):lis' ->
            case lookup (l3-1) lis' of
                Nothing -> error $ "convertInstr failed: the labels " ++ show (l3-1) ++ " " ++ show l3 ++ " are not continuous"

                -- Lab 3 Task 3
                {-        
                        (l3-1):goto l4 \in lis'      l4 == l1
                        lis1, lis2 = split(l3, lis') 
                        M |-_{src} s1 => wis1    M |-_{src} s2 => wis2  
                        M |- lis1 => wis3        M|- lis2 => wis4
                (wLThanLoop) -----------------------------------------------------------
                        M |- l1: t <- s1 < s2; l2 ; ifn t goto l3; lis' => 
                            wis1 + wis2 + [ lt, if { loop { wis3 + wis1 + wis2 + [ lt; brIf 0] } } else { nop } ] + wis4
                
                  in fold form       
                        (l3-1):goto l4 \in lis'      l4 == l1
                        lis1, lis2 = split(l3, lis') 
                        M |-_{src} s1 => wis1    M |-_{src} s2 => wis2  
                        M |- lis1 => wis3      M|- lis2 => wis4
                (wLThanLoop) -----------------------------------------------------------
                        M |- l1: t <- s1 < s2; l2 ; ifn t goto l3; lis' => 
                            [ if (wis1 `lt` wis2) { loop { wis3;  wis1 `lt` wis 2; brIf 0 } } else { nop } ] + wis4
                -}
                Just (IGoto l4) | l4 == l1 -> case splitAtLbl l3 lis' of
                    (lis1, lis2) -> undefined -- fixme 
                {-        
                        (l3-1):goto l4 \in lis'      l4 /= l1
                        lis1, lis2 = split(l3, lis') 
                        lis3, lis4 = split(l4, lis2)
                        M |-_{src} s1 => wis1    M |-_{src} s2 => wis2  
                        M |- lis1 => wis3        M |- lis3 => wis4   M |- lis4 => wis5
                (wLThanIf) -----------------------------------------------------------
                        M |- l1: t <- s1 < s2; l2 ; ifn t goto l3; lis' => 
                            wis1 + wis2 + [ lt, if { wis3 } else { wis4 } ] + wis5
                
                 in fold form       
                        (l3-1):goto l4 \in lis'      l4 /= l1
                        lis1, lis2 = split(l3, lis') 
                        is3, lis4 = split(l4, lis2)
                        M |-_{src} s1 => wis1    M |-_{src} s2 => wis2  
                        M |- lis1 => wis3        M |- lis3 => wis4   M |- lis4 => wis5
                (wLThanIf) -----------------------------------------------------------
                        M |- l1: t <- s1 < s2; l2 ; ifn t goto l3; lis' => 
                            [ if (wis1 `lt` wis2) { wis3 } else { wis4 } ] + wis5
                -}
                                | otherwise -> undefined -- fixme 
                -- Lab 3 Task 3 end                 
                Just _ -> error $ "convertInstr failed: the labeled instruction before the else branch " ++ show (l3-1) ++  "is not a goto."
                {-         
                        M |-_{src} s1 => wis1    M |-_{src} s2 => wis2  
                        M |- lis' => wis3        
                        head(lis') is not an ifn instruction.
                (wLThan) -----------------------------------------------------------
                        M |- l: t <- s1 < s2; lis' =>  wis1 + wis2 + [ lt ] + wis3
                
                in fold form       
                        M |-_{src} s1 => wis1    M |-_{src} s2 => wis2  
                        M |- lis => wis3        
                        head(lis) is not an ifn instruction.
                (wLThan) -----------------------------------------------------------
                        M |- l: t <- s1 < s2; lis =>  wis1 `lt` wis2 + wis3                -}
        _ -> do
            convertSrcOpr m s1 `lt_s` convertSrcOpr m s2
            convertInstr m lis 


    {-         
            M |-_{src} s1 => wis1    M |-_{src} s2 => wis2  
            M |- lis' => wis3        
            head(lis') is not a ifn instruction.
    (wPlus) -----------------------------------------------------------
            M |- l: t <- s1 + s2; lis' =>  wis1 + wis2 + [ add, set M(t) ] + wis3
    
    in fold form       
            M |-_{src} s1 => wis1    M |-_{src} s2 => wis2  
            M |- lis => wis3        
            head(lis) is not a ifn instruction.
    (wPlus) -----------------------------------------------------------
            M |- l: t <- s1 + s2; lis =>  M(t) = wis1 `add` wis2 + wis3    
    -}
    (l, IPlus t s1 s2) -> do 
        convertDstOpr m t .= convertSrcOpr m s1 `add` convertSrcOpr m s2
        convertInstr m lis
    
    {-         
            M |-_{src} s1 => wis1    M |-_{src} s2 => wis2  
            M |- lis' => wis3        
            head(lis') is not a ifn instruction.
    (wMinus) -----------------------------------------------------------
            M |- l: t <- s1 - s2; lis' =>  wis1 + wis2 + [ sub, set M(t) ] + wis3
    
    in fold form       
            M |-_{src} s1 => wis1    M |-_{src} s2 => wis2  
            M |- lis => wis3        
            head(lis) is not a ifn instruction.
    (wMinus) -----------------------------------------------------------
            M |- l: t <- s1 - s2; lis =>  M(t) =  wis1 `sub` wis2 + wis3    
    -}
    (l, IMinus t s1 s2) -> do 
        convertDstOpr m t .= convertSrcOpr m s1 `sub` convertSrcOpr m s2
        convertInstr m lis


    {-         
            M |-_{src} s1 => wis1    M |-_{src} s2 => wis2  
            M |- lis' => wis3        
            head(lis') is not a ifn instruction.
    (wMult) -----------------------------------------------------------
            M |- l: t <- s1 * s2; lis' =>  wis1 + wis2 + [ mul, set M(t) ] + wis3
    
    in fold form       
            M |-_{src} s1 => wis1    M |-_{src} s2 => wis2  
            M |- lis => wis3        
            head(lis) is not a ifn instruction.
    (wMult) -----------------------------------------------------------
            M |- l: t <- s1 * s2; lis =>  M(t) = wis1 `mul` wis2 + wis3    
    -}
    (l, IMult t s1 s2) -> do 
        convertDstOpr m t .= convertSrcOpr m s1 `mul` convertSrcOpr m s2
        convertInstr m lis    

    {-
             M |- lis => wis
    (wGoto) ------------------------------------------
            M |- l: goto l'; lis => wis 
    -}
    (l, IGoto _) -> do 
        convertInstr m lis
    
    {-
             M |- lis => wis
    (wBegin) ------------------------------------------
            M |- l: begin f d; lis => wis 
    the begin instruction is structural, the function block is compiled 
    as a separate Wasm function, hence it is skipped here.
    -}
    -- Lab 4 Task 6.3
    (l, IBegin _ _) -> undefined -- TODO

    {-
            M |-_{src} s => wis     W(f) = f_idx
    (wCall) -------------------------------------------
            M |- l: t <- call f s; lis => [ M(t) = call f_idx wis ] + wis'
    -}
    (l, ICall t (AVar f) s) -> undefined -- TODO
    -- Lab 4 Task 6.3 end

-- | split the list of ordered labeled instruction by label.
--  first of the result pair contains those with labels < lbl 
--  second of the result contains those with labels >= lbl
splitAtLbl :: Lang.Simp.IR.PseudoAssembly.Label -> [LabeledInstr] -> ([LabeledInstr], [LabeledInstr])
splitAtLbl lbl = Prelude.span (\(l,i) -> l /= lbl)






-- | convert a source operand into a sequence of wasm instructions
-- |  that read the value of the source operand and insert it into the value stack
-- it is going through the GenFun monad because it generate codes that updates the value stack 
-- M |-_{src} s
convertSrcOpr ::  M -> Opr -> GenFun (Proxy I32)
--  M |-_{src} c => const c 
convertSrcOpr m (IntLit c) = i32c c
--  M |-_{src} t => get M_v(t)
convertSrcOpr (vars, _) (Temp (AVar n)) = produce (vars DM.! n)
convertSrcOpr m (Regstr n) = error $ "convertSrcOpr failed: register " ++ n ++ " should not appear as an operands in Pseudo Assembly."


-- | convert a destination PA operand into a Wasm local variable 
-- | M_v(t)
convertDstOpr :: M -> Opr -> Loc I32
convertDstOpr (vars, _) (Temp (AVar t)) = vars DM.! t
convertDstOpr m (Regstr n) = error $ "convertDstOpr failed: register " ++ n ++ " should not appear as an operands in Pseudo Assembly."



-- Lab 4 Task 6.4
-- | Assemble the module: split the PA program into its function blocks 
-- and the main program; forward declare a Wasm function of signature 
-- (i32) -> i32 for every block with `declare i32 [I32]`, so that calls, 
-- including recursive ones, can refer to the handle; compile the main 
-- program as the exported function; then `implement` the body of each 
-- declared function.
convertMod :: String -> [LabeledInstr] -> Module 
convertMod funcName lis = genMod $ do 
    undefined -- TODO
-- Lab 4 Task 6.4 end


saveMod :: String -> Module ->  IO ()
saveMod wasmFile mod = do
    let binary = encode mod -- binary = encode emptyModule
    writeFile wasmFile binary
