{-# LANGUAGE OverloadedStrings #-}

module HvmPlugin (plugin) where

import GHC.Plugins

plugin :: Plugin
plugin = defaultPlugin
  { installCoreToDos = install
  , pluginRecompile = purePlugin
  }

install :: [CommandLineOption] -> [CoreToDo] -> CoreM [CoreToDo]
install _ todos = do
  putMsgS "Hello from ghc-hvm-plugin!"
  -- Just for demonstration, we add no new pass:
  return todos

