
module Anf (main) where

import Data.IORef (IORef,newIORef,readIORef,writeIORef)
import Text.Printf (printf)
import Data.Map (Map)
import Data.Map qualified as Map

main :: IO ()
main = do
  putStrLn ("example: " ++ prettyE example)
  anf <- convert example
  putStrLn "anf..."
  mapM_ putStrLn (prettyA anf)

prettyE :: Exp -> String
prettyE = \case
  EVar x -> x
  ENum n -> show n
  EOp1 e1 -> printf "op1( %s )" (prettyE e1)
  EOp2 e1 e2 -> printf "op2( %s, %s )" (prettyE e1) (prettyE e2)
  ELet x rhs body -> printf "let %s = %s in %s" x (prettyE rhs) (prettyE body)

prettyA :: Anf -> [String]
prettyA = \case
  AReturn u -> [prettyU u]
  ALet u rhs body -> printf "let %s = %s" (prettyU u) (prettyB rhs) : prettyA body

prettyB :: Base -> String
prettyB = \case
  BNum n -> show n
  BOp1 u1 -> printf "op1( %s )" (prettyU u1)
  BOp2 u1 u2 -> printf "op2( %s, %s )" (prettyU u1) (prettyU u2)
--  BName x -> printf "alias( %s )" x

prettyU :: Unique -> String
prettyU (Unique i) = printf "u%d" i

example :: Exp
example = ELet "x" (ELet "y" (ENum 2) (EOp2 (EVar "y") (ENum 1))) (EOp2 (EVar "x") (ENum 3))

type Name = String

data Exp
  = ENum Int
  | EOp1 Exp
  | EOp2 Exp Exp
  | ELet Name Exp Exp
  | EVar Name

data Anf
  = AReturn Unique
  | ALet Unique Base Anf

data Base
  = BNum Int
  | BOp1 Unique
  | BOp2 Unique Unique
--  | BName Name -- TODO: avoid

newtype Unique = Unique Int


type Res = IO Anf
type Env = Map Name Unique

convert :: Exp -> IO Anf
convert e0 = do
  counter :: IORef Int <- newIORef 1
  let
    fresh :: IO Unique
    fresh = do
      i <- readIORef counter
      writeIORef counter (i+1)
      pure (Unique i)

    naming :: Base -> (Unique -> Res) -> Res
    naming rhs k = do
      x <- fresh
      body <- k x
      pure (ALet x rhs body)

    conv :: Env -> Exp -> (Unique -> Res) -> Res
    conv q = \case
      EVar x -> \k -> do
        let err = error $ show ("lookup",x)
        k (maybe err id $ Map.lookup x q)
      ENum n -> \k -> do
        naming (BNum n) k
      EOp1 e1 -> \k -> do
        conv q e1 \u1 -> do
          naming (BOp1 u1) k
      EOp2 e1 e2 -> \k -> do
        conv q e1 \u1 -> do
          conv q e2 \u2 -> do
            naming (BOp2 u1 u2) k
      ELet name rhs body -> \k -> do
        conv q rhs \uRhs -> do
          conv (Map.insert name uRhs q) body k

  let q0 = Map.empty
  let k0 x = pure (AReturn x)
  conv q0 e0 k0
