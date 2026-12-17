{-# LANGUAGE OverloadedStrings #-}
module Lang.Simp.Backend.WasmSpec where

import Test.Hspec
import Control.Monad.State (runState)
import Language.Wasm (validate)
import Language.Wasm.Interpreter

import Lang.Simp.Syntax.AST
import Lang.Simp.IR.PseudoAssembly
import Lang.Simp.IR.MMUpDown (Cogen(cogen))
import Lang.Simp.IR.Util (StateInfo(StateInfo))
import Lang.Simp.Backend.Wasm (convertMod)

-- | generate the Pseudo Assembly code of a SIMP program 
genPA :: Program -> [LabeledInstr]
genPA prog = fst (runState (cogen prog) (StateInfo 1 "var" 1))

-- | compile a PA program into a Wasm module, validate it, then 
-- call the exported "main" function with the given input using 
-- the Wasm interpreter.
compileValidateAndRun :: [LabeledInstr] -> Int -> IO (Either String [Value])
compileValidateAndRun lis input = case validate (convertMod "main" lis) of
    Left err -> return (Left (show err))
    Right vmod -> do
        (instEither, store) <- instantiate emptyStore emptyImports vmod
        case instEither of
            Left err -> return (Left err)
            Right inst -> do
                vs <- invokeExport store inst "main" [VI32 (fromIntegral input)]
                return (case vs of
                    Nothing -> Left "the exported function returned no value."
                    Just vs -> Right vs)

spec :: Spec
spec = do
    describe "Wasm backend" $ do

        {-
        x = input;
        s = 0;
        c = 0;
        while c < x {
            s = c + s;
            c = c + 1;
        }
        return s;
        -}
        it "call-free program: sum(3) = 3" $
            let prog = Prog [] [
                    Assign (Var "x") (VarExp (Var "input")),
                    Assign (Var "s") (ConstExp (IntConst 0)),
                    Assign (Var "c") (ConstExp (IntConst 0)),
                    While (LThan (VarExp (Var "c")) (VarExp (Var "x"))) [
                        Assign (Var "s") (Plus (VarExp (Var "c")) (VarExp (Var "s"))),
                        Assign (Var "c") (Plus (VarExp (Var "c")) (ConstExp (IntConst 1)))
                    ],
                    Ret (Var "s")]
                expected = Right [VI32 3]
            in compileValidateAndRun (genPA prog) 3 `shouldReturn` expected

        {-
        // SIMP1 (the notes, Memory Management)
        func plus1 (x:int) int {
            y = x + 1;
            return y;
        }
        z = plus1(0);
        return z;
        -}
        it "SIMP1: z = plus1(0); return z with main(0) = 1" $
            let plus1 = FuncDecl (Var "plus1") (Var "x") IntTy IntTy
                            [ Assign (Var "y") (Plus (VarExp (Var "x")) (ConstExp (IntConst 1)))
                            , Ret (Var "y") ]
                prog = Prog [plus1] [
                    Assign (Var "z") (CallExp (Var "plus1") (ConstExp (IntConst 0))),
                    Ret (Var "z")]
                expected = Right [VI32 1]
            in compileValidateAndRun (genPA prog) 0 `shouldReturn` expected

        {-
        func fact (n:int) int {
            if n < 2 { r = 1; } else { m = fact(n - 1); r = n * m; }
            return r;
        }
        y = fact(5);
        return y;
        -}
        it "recursion: main(5) = fact(5) = 120" $
            let fact = FuncDecl (Var "fact") (Var "n") IntTy IntTy
                            [ If (LThan (VarExp (Var "n")) (ConstExp (IntConst 2)))
                                [ Assign (Var "r") (ConstExp (IntConst 1)) ]
                                [ Assign (Var "m") (CallExp (Var "fact") (Minus (VarExp (Var "n")) (ConstExp (IntConst 1))))
                                , Assign (Var "r") (Mult (VarExp (Var "n")) (VarExp (Var "m"))) ],
                              Ret (Var "r") ]
                prog = Prog [fact] [
                    Assign (Var "y") (CallExp (Var "fact") (ConstExp (IntConst 5))),
                    Ret (Var "y")]
                expected = Right [VI32 120]
            in compileValidateAndRun (genPA prog) 5 `shouldReturn` expected
