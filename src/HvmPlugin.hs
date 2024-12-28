{-# LANGUAGE OverloadedStrings #-}
module HvmPlugin (plugin) where

import GHC.Plugins
import System.Directory (doesFileExist)

plugin :: Plugin
plugin = defaultPlugin
  { installCoreToDos = install
  , pluginRecompile  = purePlugin
  }

install :: [CommandLineOption] -> [CoreToDo] -> CoreM [CoreToDo]
install _ todos = do
  putMsgS "Hello from ghc-hvm-plugin! (install)"
  let myPass = CoreDoPluginPass "HVM-Converter" passHvm
  return (todos ++ [myPass])

passHvm :: ModGuts -> CoreM ModGuts
passHvm guts = do
  putMsgS ">> passHvm: Generating .hvm code..."

  -- 1) Attempt to read a prelude file that we ship with the plugin.
  let preludeFile = "prelude.hvm"
  preludeExists <- liftIO $ doesFileExist preludeFile
  preludeCode <- if preludeExists 
                   then liftIO (readFile preludeFile)
                   else pure $ "-- No prelude.hvm found --\n"

  -- 2) Translate all top-level binds in the current module.
  let binds = mg_binds guts
  let userHvmLines = concatMap coreBindToHvm binds

  -- Combine them with newlines.
  let userHvmCode = unlines userHvmLines

  -- 3) Final combined HVM code
  let finalHvm = preludeCode
              ++ "\n\n-- Begin user-generated code --\n\n"
              ++ userHvmCode

  -- 4) Write the final file
  writeFileViaGhc "generated.hvm" finalHvm
  
  putMsgS ">> passHvm: Wrote 'generated.hvm'."

  return guts

-----------------------------------------
-- Convert one CoreBind to HVM lines
-----------------------------------------
coreBindToHvm :: CoreBind -> [String]
coreBindToHvm (NonRec b expr) =
  let nameStr  = occNameString . occName . varName $ b
      label    = "@" ++ nameStr
      rootName = nameStr ++ "_root"
  in
    [ label ++ " = " ++ rootName
    , "&! @" ++ rootName ++ " ~ (" ++ coreExprToHvm expr ++ ")"
    , ""
    ]

coreBindToHvm (Rec pairs) =
  concatMap (\(b,e) -> coreBindToHvm (NonRec b e)) pairs

-----------------------------------------
-- Convert a CoreExpr to a pseudo-HVM expression
-----------------------------------------
coreExprToHvm :: CoreExpr -> String
coreExprToHvm expr =
  case expr of
    Var v ->
      let vstr = occNameString (occName (varName v))
      in vstr
    Lit (LitNumber _ i) ->
      "(Num " ++ show i ++ ")"
    App f x ->
      "(" ++ coreExprToHvm f ++ " " ++ coreExprToHvm x ++ ")"
    Lam b body ->
      let bstr = occNameString (occName (varName b))
      in "{ " ++ bstr ++ " => " ++ coreExprToHvm body ++ " }"
    _ ->
      "/* unhandled expr */"

-----------------------------------------
-- Write file from CoreM
-----------------------------------------
writeFileViaGhc :: FilePath -> String -> CoreM ()
writeFileViaGhc path content = liftIO $ writeFile path content
