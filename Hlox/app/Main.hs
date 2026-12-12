module Main (main) where

import Interpreter
import System.IO          (hFlush, stdout, isEOF)
import System.Exit        (exitWith, ExitCode (..))
import System.Environment (getArgs)

import qualified Data.ByteString.Char8 as BS

runFile :: FilePath -> IO ()
runFile path = do
  source <- BS.readFile path
  interp <- interpreterInit
  result <- interpRun interp source
  -- exit codes from Crafting Interpreters (sysexits.h)
  case result of
    RUN_OK            -> pure ()
    RUN_STATIC_ERROR  -> exitWith (ExitFailure 65)
    RUN_RUNTIME_ERROR -> exitWith (ExitFailure 70)

runRepl :: IO ()
runRepl = do
  putStrLn "-----------------------------------------"
  putStrLn "                 LOX REPL                "
  putStrLn "-----------------------------------------"
  interpreterInit >>= loop
  where
    loop interp = do
      putStr ">>> "
      hFlush stdout
      eof <- isEOF
      if eof
        then putStrLn ""
        else do
          line <- BS.getLine
          case BS.unpack (BS.strip line) of
            v | v == ":q" || v == "exit" -> pure ()
            "cls" -> do
              putStr "\ESC[2J\ESC[H"
              loop interp
            _ -> do
              _ <- interpRun interp line
              loop interp

main :: IO ()
main = do
  args <- getArgs
  case args of
    []  -> runRepl
    [p] -> runFile p
    _   -> do
      putStrLn "Usage: Hlox [script]"
      exitWith (ExitFailure 64)
