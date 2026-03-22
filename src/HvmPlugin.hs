{-# LANGUAGE LambdaCase #-}
module HvmPlugin (plugin) where

import Control.Applicative ((<|>))
import Control.Monad (foldM, forM_)
import Data.Char (isAlphaNum, isDigit)
import Data.List (find, intercalate, isPrefixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import GHC.Plugins
import System.Directory (doesFileExist)

data RenderedBinding = RenderedBinding
  { renderedName :: String
  , renderedArity :: Int
  , renderedExpr :: RenderedExpr
  , renderedCore :: String
  }

data RenderedExpr = RenderedExpr
  { renderedCode :: String
  , renderedLossy :: Bool
  }

data EvalContext = EvalContext
  { evalTopLevelBindings :: Map.Map String CoreExpr
  , evalLocalBindings :: [(Var, KnownValue)]
  , evalActiveBindings :: Set.Set String
  }

data KnownValue
  = KnownClosure EvalContext Var CoreExpr
  | KnownInt Integer

data IntOp
  = AddOp
  | MulOp
  | SubOp
  deriving (Eq)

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
      topLevelBindings =
        Map.fromList $
          map
            (\(binder, expr) -> (sanitizeName (occNameString (occName (varName binder))), expr))
            userBindings
      knownBindingNames =
        Set.fromList $
          map (sanitizeName . occNameString . occName . varName . fst) userBindings
      renderedBindings =
        map (renderTopLevelBinding topLevelBindings knownBindingNames) userBindings
      entryBinding = pickEntryBinding renderedBindings
      degradedBindings =
        [ binding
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
    else do
      putMsgS $
        "ghc-hvm-plugin: used lossy placeholders for "
          ++ intercalate ", " (map renderedName degradedBindings)
      forM_ degradedBindings $ \binding ->
        putMsgS $
          "ghc-hvm-plugin: lossy Core for "
            ++ renderedName binding
            ++ " => "
            ++ renderedCore binding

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

renderTopLevelBinding :: Map.Map String CoreExpr -> Set.Set String -> (Var, CoreExpr) -> RenderedBinding
renderTopLevelBinding topLevelBindings knownBindingNames (binder, expr) =
  let bindingName = sanitizeName (occNameString (occName (varName binder)))
      loweredLambdaExpr = lowerLambdaBinding expr
      evaluatedExpr =
        case evalExpr initialEvalContext expr of
          Just (KnownInt value) -> Just (exactExpr (show value))
          _ -> Nothing
      initialEvalContext =
        EvalContext
          { evalTopLevelBindings = topLevelBindings
          , evalLocalBindings = []
          , evalActiveBindings = Set.singleton bindingName
          }
   in RenderedBinding
        { renderedName = bindingName
        , renderedArity = length (fst (collectLambdaBinders (stripExpr expr)))
        , renderedExpr =
            maybe
              (maybe (renderExpr knownBindingNames expr) id evaluatedExpr)
              id
              loweredLambdaExpr
        , renderedCore = showSDocUnsafe (ppr expr)
        }

pickEntryBinding :: [RenderedBinding] -> Maybe RenderedBinding
pickEntryBinding bindings =
  find ((== "main") . renderedName) bindings
    <|> find (\binding -> renderedArity binding == 0 && not (renderedLossy (renderedExpr binding))) bindings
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

lowerLambdaBinding :: CoreExpr -> Maybe RenderedExpr
lowerLambdaBinding expr = do
  let (binders, body) = collectLambdaBinders (stripExpr expr)
  if null binders
    then Nothing
    else do
      let argumentNames = map binderNameText binders
          bodyEnv = Map.fromList (zip argumentNames argumentNames)
      bodyCode <- lowerLambdaBody bodyEnv body
      pure $ exactExpr ("(" ++ bodyCode ++ " " ++ renderArgumentPattern argumentNames ++ ")")

collectLambdaBinders :: CoreExpr -> ([Var], CoreExpr)
collectLambdaBinders = go []
  where
    go binders (Lam binder body) = go (binders ++ [binder]) body
    go binders other = (binders, other)

lowerLambdaBody :: Map.Map String String -> CoreExpr -> Maybe String
lowerLambdaBody bodyEnv expr =
  case stripExpr expr of
    Var var
      | isTyVar var || isCoVar var -> Nothing
      | isLocalVar var ->
          let nameText = binderNameText var
           in Just (Map.findWithDefault nameText nameText bodyEnv)
      | otherwise -> Nothing
    Lit literal ->
      case literal of
        LitNumber _ value -> Just (show value)
        _ -> Nothing
    App _ _ -> lowerLambdaApp bodyEnv expr
    Let (NonRec binder rhs) body -> do
      rhsCode <- lowerLambdaBody bodyEnv rhs
      lowerLambdaBody (Map.insert (binderNameText binder) rhsCode bodyEnv) body
    Case scrutinee binder _ [Alt DEFAULT [] rhs] -> do
      scrutineeCode <- lowerLambdaBody bodyEnv scrutinee
      lowerLambdaBody (Map.insert (binderNameText binder) scrutineeCode bodyEnv) rhs
    Cast inner _ -> lowerLambdaBody bodyEnv inner
    Tick _ inner -> lowerLambdaBody bodyEnv inner
    _ -> Nothing

lowerLambdaApp :: Map.Map String String -> CoreExpr -> Maybe String
lowerLambdaApp bodyEnv expr =
  let (funExpr, rawArgs) = collectAppArgs (stripExpr expr)
      args = filter (not . isErasedArg) rawArgs
   in case stripExpr funExpr of
        Var var ->
          case occNameString (occName (varName var)) of
            "I#" ->
              case args of
                [arg] -> lowerLambdaBody bodyEnv arg
                _ -> Nothing
            "+" -> lowerLambdaIntOp bodyEnv AddOp (dropDictionaryArgument args)
            "-" -> lowerLambdaIntOp bodyEnv SubOp (dropDictionaryArgument args)
            "*" -> lowerLambdaIntOp bodyEnv MulOp (dropDictionaryArgument args)
            "+#" -> lowerLambdaIntOp bodyEnv AddOp args
            "-#" -> lowerLambdaIntOp bodyEnv SubOp args
            "*#" -> lowerLambdaIntOp bodyEnv MulOp args
            _ -> Nothing
        _ -> Nothing

lowerLambdaIntOp :: Map.Map String String -> IntOp -> [CoreExpr] -> Maybe String
lowerLambdaIntOp bodyEnv intOp args =
  case args of
    [leftExpr, rightExpr] -> do
      leftCode <- lowerLambdaBody bodyEnv leftExpr
      rightCode <- lowerLambdaBody bodyEnv rightExpr
      renderLambdaIntOp intOp leftExpr leftCode rightExpr rightCode
    _ -> Nothing

renderLambdaIntOp :: IntOp -> CoreExpr -> String -> CoreExpr -> String -> Maybe String
renderLambdaIntOp intOp leftExpr leftCode rightExpr rightCode =
  case (extractIntLiteral leftExpr, extractIntLiteral rightExpr) of
    (Just leftValue, Just rightValue) ->
      Just . show $
        case intOp of
          AddOp -> leftValue + rightValue
          MulOp -> leftValue * rightValue
          SubOp -> leftValue - rightValue
    (Nothing, Just rightValue) ->
      Just $ renderRightConstantOp intOp rightValue leftCode
    (Just leftValue, Nothing)
      | intOp `elem` [AddOp, MulOp] ->
          Just $ renderRightConstantOp intOp leftValue rightCode
    (Nothing, Nothing) ->
      Just $
        case intOp of
          AddOp -> "$([+] $(" ++ leftCode ++ " " ++ rightCode ++ "))"
          MulOp -> "$([*] $(" ++ leftCode ++ " " ++ rightCode ++ "))"
          SubOp -> "$([-] $(" ++ leftCode ++ " " ++ rightCode ++ "))"
    _ -> Nothing

renderRightConstantOp :: IntOp -> Integer -> String -> String
renderRightConstantOp intOp value termCode =
  "$(["
    ++ case intOp of
      AddOp -> "+" ++ show value
      MulOp -> "*" ++ show value
      SubOp -> ":-" ++ show value
    ++ "] "
    ++ termCode
    ++ ")"

extractIntLiteral :: CoreExpr -> Maybe Integer
extractIntLiteral expr =
  case stripExpr expr of
    Lit (LitNumber _ value) -> Just value
    App fun arg
      | Var var <- stripExpr fun
      , occNameString (occName (varName var)) == "I#" ->
          extractIntLiteral arg
    _ -> Nothing

renderArgumentPattern :: [String] -> String
renderArgumentPattern argumentNames =
  case argumentNames of
    [] -> "unit"
    [argumentName] -> argumentName
    argumentName : remainingArgumentNames ->
      "(" ++ argumentName ++ " " ++ renderArgumentPattern remainingArgumentNames ++ ")"

binderNameText :: Var -> String
binderNameText binder =
  sanitizeName (occNameString (occName (varName binder)))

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

evalExpr :: EvalContext -> CoreExpr -> Maybe KnownValue
evalExpr context expr =
  case stripExpr expr of
    Var var
      | isTyVar var || isCoVar var -> Nothing
      | isLocalVar var -> lookupLocalValue context var
      | otherwise -> lookupTopLevelValue context (sanitizeName (occNameString (occName (varName var))))
    Lit literal ->
      case literal of
        LitNumber _ value -> Just (KnownInt value)
        _ -> Nothing
    Lam binder body ->
      Just (KnownClosure context binder body)
    App _ _ -> evalApp context expr
    Let (NonRec binder rhs) body -> do
      rhsValue <- evalExpr context rhs
      evalExpr
        context
          { evalLocalBindings = (binder, rhsValue) : evalLocalBindings context
          }
        body
    Case scrutinee binder _ [Alt DEFAULT [] rhs] -> do
      scrutineeValue <- evalExpr context scrutinee
      evalExpr
        context
          { evalLocalBindings = (binder, scrutineeValue) : evalLocalBindings context
          }
        rhs
    Cast inner _ -> evalExpr context inner
    Tick _ inner -> evalExpr context inner
    _ -> Nothing

evalApp :: EvalContext -> CoreExpr -> Maybe KnownValue
evalApp context expr =
  let (funExpr, rawArgs) = collectAppArgs (stripExpr expr)
      args = filter (not . isErasedArg) rawArgs
   in case stripExpr funExpr of
        Var var ->
          case occNameString (occName (varName var)) of
            "I#" ->
              case args of
                [arg] -> evalExpr context arg
                _ -> Nothing
            "+" -> evalIntPrimitive context (+) (dropDictionaryArgument args)
            "-" -> evalIntPrimitive context (-) (dropDictionaryArgument args)
            "*" -> evalIntPrimitive context (*) (dropDictionaryArgument args)
            "+#" -> evalIntPrimitive context (+) args
            "-#" -> evalIntPrimitive context (-) args
            "*#" -> evalIntPrimitive context (*) args
            _ -> applyEvaluatedFunction context funExpr args
        _ -> applyEvaluatedFunction context funExpr args

applyEvaluatedFunction :: EvalContext -> CoreExpr -> [CoreExpr] -> Maybe KnownValue
applyEvaluatedFunction context funExpr args = do
  funValue <- evalExpr context funExpr
  argValues <- traverse (evalExpr context) args
  foldM applyKnownValue funValue argValues

applyKnownValue :: KnownValue -> KnownValue -> Maybe KnownValue
applyKnownValue (KnownClosure capturedContext binder body) argValue =
  evalExpr
    capturedContext
      { evalLocalBindings = (binder, argValue) : evalLocalBindings capturedContext
      }
    body
applyKnownValue (KnownInt _) _ = Nothing

evalIntPrimitive :: EvalContext -> (Integer -> Integer -> Integer) -> [CoreExpr] -> Maybe KnownValue
evalIntPrimitive context operation args =
  case args of
    [leftExpr, rightExpr] -> do
      KnownInt leftValue <- evalExpr context leftExpr
      KnownInt rightValue <- evalExpr context rightExpr
      pure (KnownInt (operation leftValue rightValue))
    _ -> Nothing

dropDictionaryArgument :: [CoreExpr] -> [CoreExpr]
dropDictionaryArgument args =
  case args of
    _dictionary : valueArgs@[_, _] -> valueArgs
    _ -> args

lookupLocalValue :: EvalContext -> Var -> Maybe KnownValue
lookupLocalValue context binder =
  lookup binder (evalLocalBindings context)

lookupTopLevelValue :: EvalContext -> String -> Maybe KnownValue
lookupTopLevelValue context bindingName
  | Set.member bindingName (evalActiveBindings context) = Nothing
  | otherwise = do
      bindingExpr <- Map.lookup bindingName (evalTopLevelBindings context)
      evalExpr
        context
          { evalActiveBindings = Set.insert bindingName (evalActiveBindings context)
          }
        bindingExpr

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
