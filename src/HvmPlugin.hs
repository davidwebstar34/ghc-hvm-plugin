{-# LANGUAGE LambdaCase #-}
module HvmPlugin (plugin) where

import Control.Applicative ((<|>))
import Data.Char (isAlphaNum, isDigit)
import Data.List (find, intercalate, isPrefixOf)
import qualified Data.Set as Set
import GHC.Plugins
import System.Directory (doesFileExist)

data RenderedBinding = RenderedBinding
  { renderedName :: String
  , renderedExpr :: RenderedExpr
  }

data RenderedExpr = RenderedExpr
  { renderedCode :: String
  , renderedLossy :: Bool
  }

plugin :: Plugin
plugin = defaultPlugin
  { installCoreToDos = install
  , pluginRecompile  = purePlugin
  }

install :: [CommandLineOption] -> [CoreToDo] -> CoreM [CoreToDo]
install options todos = do
  putMsgS "ghc-hvm-plugin: installing HVM converter pass"
  let hvmPass = CoreDoPluginPass "HVM-Converter" (passHvm options)
  pure (todos ++ [hvmPass])

passHvm :: [CommandLineOption] -> ModGuts -> CoreM ModGuts
passHvm options guts = do
  putMsgS "ghc-hvm-plugin: generating HVM2 output"

  preludeCode <- loadPrelude options

  let userBindings =
        filter (not . isInternalBinding . fst) $
        concatMap flattenBind (mg_binds guts)
      knownBindingNames =
        Set.fromList $
          map (sanitizeName . occNameString . occName . varName . fst) userBindings
      renderedBindings =
        map (renderTopLevelBinding knownBindingNames) userBindings
      entryBinding = pickEntryBinding renderedBindings
      degradedBindings =
        [ renderedName binding
        | binding <- renderedBindings
        , renderedLossy (renderedExpr binding)
        ]
      generatedLines =
        concat
          [ maybe [] (\source -> [source, ""]) preludeCode
          , if null renderedBindings
              then ["@main = 0"]
              else map formatBinding renderedBindings
          , maybe [] formatEntryBinding entryBinding
          ]

  writeFileViaGhc "generated.hvm" (unlines generatedLines)

  putMsgS $
    "ghc-hvm-plugin: wrote generated.hvm with "
      ++ show (length renderedBindings)
      ++ " user binding(s)"

  if null renderedBindings
    then putMsgS "ghc-hvm-plugin: no user bindings found; emitted a fallback @main = 0"
    else pure ()

  if null degradedBindings
    then pure ()
    else
      putMsgS $
        "ghc-hvm-plugin: used lossy placeholders for "
          ++ intercalate ", " degradedBindings

  pure guts

flattenBind :: CoreBind -> [(Var, CoreExpr)]
flattenBind (NonRec binder expr) = [(binder, expr)]
flattenBind (Rec pairs) = pairs

isInternalBinding :: Var -> Bool
isInternalBinding binder =
  isTyVar binder
    || isCoVar binder
    || case occNameString (occName (varName binder)) of
      '$' : _ -> True
      _ -> False

renderTopLevelBinding :: Set.Set String -> (Var, CoreExpr) -> RenderedBinding
renderTopLevelBinding knownBindingNames (binder, expr) =
  RenderedBinding
    { renderedName = sanitizeName (occNameString (occName (varName binder)))
    , renderedExpr = renderExpr knownBindingNames expr
    }

pickEntryBinding :: [RenderedBinding] -> Maybe RenderedBinding
pickEntryBinding bindings =
  find ((== "main") . renderedName) bindings
    <|> find (not . renderedLossy . renderedExpr) bindings
    <|> case bindings of
      [] -> Nothing
      binding : _ -> Just binding

formatBinding :: RenderedBinding -> String
formatBinding binding =
  "@" ++ renderedName binding ++ " = " ++ renderedCode (renderedExpr binding)

formatEntryBinding :: RenderedBinding -> [String]
formatEntryBinding binding
  | renderedName binding == "main" = []
  | otherwise = ["@main = " ++ renderedCode (renderedExpr binding)]

renderExpr :: Set.Set String -> CoreExpr -> RenderedExpr
renderExpr knownBindingNames expr =
  case stripExpr expr of
    Var var
      | isTyVar var || isCoVar var -> lossyExpr
      | isLocalVar var -> exactExpr (sanitizeName (occNameString (occName (varName var))))
      | otherwise ->
          let varNameText = sanitizeName (occNameString (occName (varName var)))
           in if Set.member varNameText knownBindingNames
                then exactExpr ("@" ++ varNameText)
                else lossyExpr
    Lit literal ->
      case literal of
        LitNumber _ value -> exactExpr (show value)
        _ -> lossyExpr
    App _ _ -> renderApp knownBindingNames expr
    Cast inner _ -> renderExpr knownBindingNames inner
    Tick _ inner -> renderExpr knownBindingNames inner
    _ -> lossyExpr

renderApp :: Set.Set String -> CoreExpr -> RenderedExpr
renderApp knownBindingNames expr =
  let (funExpr, rawArgs) = collectAppArgs (stripExpr expr)
      args = filter (not . isErasedArg) rawArgs
   in case stripExpr funExpr of
        Var var
          | occNameString (occName (varName var)) == "I#"
          , [arg] <- args ->
              renderExpr knownBindingNames arg
        _ ->
          case map (renderExpr knownBindingNames) (funExpr : args) of
            [] -> lossyExpr
            renderedTerms -> foldl1 applyExpr renderedTerms

collectAppArgs :: CoreExpr -> (CoreExpr, [CoreExpr])
collectAppArgs = go []
  where
    go args (App fun arg) = go (arg : args) fun
    go args other = (other, args)

isErasedArg :: CoreExpr -> Bool
isErasedArg = \case
  Type _ -> True
  Coercion _ -> True
  _ -> False

stripExpr :: CoreExpr -> CoreExpr
stripExpr = \case
  Cast expr _ -> stripExpr expr
  Tick _ expr -> stripExpr expr
  other -> other

applyExpr :: RenderedExpr -> RenderedExpr -> RenderedExpr
applyExpr funExpr argExpr =
  RenderedExpr
    { renderedCode = "(" ++ renderedCode funExpr ++ " " ++ renderedCode argExpr ++ ")"
    , renderedLossy = renderedLossy funExpr || renderedLossy argExpr
    }

exactExpr :: String -> RenderedExpr
exactExpr code = RenderedExpr {renderedCode = code, renderedLossy = False}

lossyExpr :: RenderedExpr
lossyExpr = RenderedExpr {renderedCode = "0", renderedLossy = True}

sanitizeName :: String -> String
sanitizeName rawName =
  let sanitized =
        map
          (\char -> if isAlphaNum char || char == '_' then char else '_')
          rawName
   in case sanitized of
        [] -> "binding"
        firstChar : _
          | isDigit firstChar -> "v_" ++ sanitized
          | otherwise -> sanitized

loadPrelude :: [CommandLineOption] -> CoreM (Maybe String)
loadPrelude options =
  case find (isPrefixOf "prelude=") options of
    Nothing -> pure Nothing
    Just option -> do
      let preludePath = drop (length ("prelude=" :: String)) option
      preludeExists <- liftIO $ doesFileExist preludePath
      if preludeExists
        then do
          putMsgS $ "ghc-hvm-plugin: loading prelude from " ++ preludePath
          Just <$> liftIO (readFile preludePath)
        else
          liftIO . ioError . userError $
            "ghc-hvm-plugin: requested prelude file not found: " ++ preludePath

-----------------------------------------
-- Write file from CoreM
-----------------------------------------
writeFileViaGhc :: FilePath -> String -> CoreM ()
writeFileViaGhc path content = liftIO $ writeFile path content
