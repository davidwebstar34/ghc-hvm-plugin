{-# LANGUAGE OverloadedStrings #-}

module HvmPlugin (plugin) where

import GHC.Plugins

-- | The plugin entry point
plugin :: Plugin
plugin = defaultPlugin
  { installCoreToDos = install
  , pluginRecompile  = purePlugin
  }

-- | Insert our custom pass into GHC's pipeline
install :: [CommandLineOption] -> [CoreToDo] -> CoreM [CoreToDo]
install _ todos = do
  putMsgS "Hello from ghc-hvm-plugin! (install)"
  let myPass = CoreDoPluginPass "HVM-Converter" passHvm
  return (todos ++ [myPass])

-- | Our pass over the whole module's 'CoreProgram'
{- passHvm :: ModGuts -> CoreM ModGuts
passHvm guts = do
  let binds = mg_binds guts  -- all top-level Core binds

  putMsgS ">> passHvm: Generating .hvm code from top-level binds..."
  
  -- We'll gather a big list of lines, then unify them into a single output.
  let hvmLines = concatMap coreBindToHvm binds

  let finalHvm = unlines hvmLines

  -- Write the file
  writeFileViaGhc "generated.hvm" finalHvm

  putMsgS ">> passHvm: Wrote 'generated.hvm'."

  return guts
-}

passHvm :: ModGuts -> CoreM ModGuts
passHvm guts = do
  putMsgS ">> passHvm: Generating a *trivial* .hvm code..."
  
  let finalHvm = "@main = 42\n"
  
  -- Write the file
  writeFileViaGhc "generated.hvm" finalHvm
  
  putMsgS ">> passHvm: Wrote 'generated.hvm' with '@main = 42'."
  
  return guts

-----------------------------------------
--     Translating Binds & Expr
-----------------------------------------

coreBindToHvm :: CoreBind -> [String]
coreBindToHvm (NonRec b expr) =
  let nameStr = occNameString . occName . varName $ b
      -- For demonstration, let's see if it's a function with 1 lambdas, etc.
      exprStr = coreExprToHvm expr
  in [ "@"
       ++ nameStr
       ++ " = " 
       ++ exprStr
       , ""  -- blank line for readability
     ]

coreBindToHvm (Rec binds) =
  -- We'll just handle them individually for now, ignoring actual recursion:
  concatMap (\(b, e) -> coreBindToHvm (NonRec b e)) binds

-- | Convert a 'CoreExpr' to a string representing HVM code.
coreExprToHvm :: CoreExpr -> String
coreExprToHvm expr =
  case expr of
    Var v         -> varToHvm v
    Lit l         -> litToHvm l
    App f x       -> "(App " ++ coreExprToHvm f ++ " " ++ coreExprToHvm x ++ ")"
    Lam b body    -> let vStr = varToHvm b
                     in "{ " ++ vStr ++ " => " ++ coreExprToHvm body ++ " }"
    Let {}        -> "/* Let not handled yet */"
    Case {}       -> "/* Case not handled yet */"
    Cast e _      -> coreExprToHvm e  -- ignoring casts for now
    Tick _ e      -> coreExprToHvm e  -- ignoring ticks for now
    Type _        -> "/* Type expr ignored */"
    Coercion _    -> "/* Coercion ignored */"

varToHvm :: Var -> String
varToHvm v = "Var_" ++ occNameString (occName (varName v))

litToHvm :: Literal -> String
litToHvm lit = case lit of
  LitNumber _ i -> "(LitNumber " ++ show i ++ ")"
  _               -> "(UnsupportedLiteral)"

-----------------------------------------
--     Helper to write a file
-----------------------------------------
writeFileViaGhc :: FilePath -> String -> CoreM ()
writeFileViaGhc path content =
  liftIO $ writeFile path content
