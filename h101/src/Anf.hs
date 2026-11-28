
module Anf (main) where

import Data.IORef (IORef,newIORef,readIORef,writeIORef)
import Text.Printf (printf)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.List (sort)
import Control.Monad (ap,liftM)

collate :: Ord k => [(k,v)] -> [(k,[v])]
collate xs = Map.toList (Map.fromListWith (++) [ (k,[v]) | (k,v) <- xs ])

main :: IO ()
main = do
  putStrLn ("{example} " ++ prettyE example)
  xs :: [(String,String)] <- sequence
    [ do
        anf <- conv example
        let s = unlines (prettyA anf)
        pure (s,tag)
    | (tag,conv) <- convs
    ]
  sequence_
    [ do print ("Versions:",sort tags); putStr res
    | (res,tags) <- collate xs
    ]

convs :: [(String,Exp -> IO Anf)]
convs =
  [ ("Kont",convertK)
  , ("Func",convertF)
  , ("Func(M)",convertFM)
  , ("Hole",convertM)
  , ("Pipe",convertP)
  , ("PipeX",convertPX)
  ]

example :: Exp
example = ELet "x" (ELet "y" (EOp1 (ENum 2)) (EOp2 (EVar "y") (ENum 1))) (EOp2 (EVar "x") (ENum 3))
--example = ELet "user" (ENum 100) (EOp1 (EVar "user"))
--example = EVar "free"

----------------------------------------------------------------------
-- source language

data Exp
  = ENum Int
  | EOp1 Exp
  | EOp2 Exp Exp
  | ELet Name Exp Exp
  | EVar Name

type Name = String

----------------------------------------------------------------------
-- target language

data Anf
  = AReturn Unique
  | ALet Unique Base Anf
  | AHole (IORef (Maybe Anf))

data Base
  = BNum Int
  | BOp1 Unique
  | BOp2 Unique Unique
  | BAlias Unique

newtype Unique = Unique Int

----------------------------------------------------------------------
-- pretty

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
  AHole{} -> ["HOLE"]

prettyB :: Base -> String
prettyB = \case
  BNum n -> show n
  BOp1 u1 -> printf "op1( %s )" (prettyU u1)
  BOp2 u1 u2 -> printf "op2( %s, %s )" (prettyU u1) (prettyU u2)
  BAlias x -> printf "alias( %s )" (prettyU x)

prettyU :: Unique -> String
prettyU (Unique i) = printf "u%d" i

----------------------------------------------------------------------
-- env; fresh-vars; holes
type Env = Map Name Unique

look :: Env -> Name -> Unique
look q x = do
  let err = Unique (-999) --error $ show ("look",x)
  maybe err id $ Map.lookup x q

fresh :: IORef Int -> IO Unique
fresh counter = do
  i <- readIORef counter
  writeIORef counter (i+1)
  pure (Unique i)

fillHole :: Anf -> IORef (Maybe Anf) -> IO ()
fillHole anf hole = writeIORef hole (Just anf)

eliminateFilledHoles :: Anf -> IO Anf
eliminateFilledHoles = \case
  a@AReturn{} -> pure a
  ALet u r body -> ALet u r <$> eliminateFilledHoles body
  AHole hole -> do
    readIORef hole >>= \case
      Just a -> eliminateFilledHoles a
      Nothing -> error "unfilled hole"

----------------------------------------------------------------------
type Res = IO Anf
convertK :: Exp -> IO Anf
convertK e0 = do
  counter :: IORef Int <- newIORef 1
  let
    naming :: Base -> (Unique -> Res) -> Res
    naming rhs k = do
      u <- fresh counter
      body <- k u
      pure (ALet u rhs body)
    conv :: Env -> Exp -> (Unique -> Res) -> Res
    conv q = \case
      EVar x -> \k -> do
        k (look q x)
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

----------------------------------------------------------------------
type Res2 = IO (Unique, (Anf -> Anf))
convertF :: Exp -> IO Anf
convertF e0 = do
  counter :: IORef Int <- newIORef 1
  let
    naming :: Base -> Res2
    naming rhs = do
      u <- fresh counter
      let f a = ALet u rhs a
      pure (u,f)
    conv :: Env -> Exp -> Res2
    conv q = \case
      EVar x -> do
        pure (look q x, id)
      ENum n -> do
        naming (BNum n)
      EOp1 e1 -> do
        (u1,f1) <- conv q e1
        (u2,f2) <- naming (BOp1 u1)
        pure (u2, f1 . f2)
      EOp2 e1 e2 -> do
        (u1,f1) <- conv q e1
        (u2,f2) <- conv q e2
        (u3,f3) <- naming (BOp2 u1 u2)
        pure (u3, f1 . f2 . f3)
      ELet name rhs body -> do
        (uRhs,f1) <- conv q rhs
        (uBody,f2) <- conv (Map.insert name uRhs q) body
        pure (uBody, f1 . f2)
  let q0 = Map.empty
  (u,f) <- conv q0 e0
  pure (f (AReturn u))

----------------------------------------------------------------------
type Res3 = IO (Unique, Anf, IORef (Maybe Anf))
convertM :: Exp -> IO Anf
convertM e0 = do
  counter :: IORef Int <- newIORef 1
  let
    naming :: Base -> Res3
    naming rhs = do
      u <- fresh counter
      hole <- newIORef Nothing
      let frag = ALet u rhs (AHole hole)
      pure (u,frag,hole)
    conv :: Env -> Exp -> Res3
    conv q = \case
      EVar x -> do
        let u = look q x
        naming (BAlias u)
      ENum n -> do
        naming (BNum n)
      EOp1 e1 -> do
        (u1,frag1,hole1) <- conv q e1
        (u2,frag2,hole2) <- naming (BOp1 u1)
        fillHole frag2 hole1
        pure (u2,frag1,hole2)
      EOp2 e1 e2 -> do
        (u1,frag1,hole1) <- conv q e1
        (u2,frag2,hole2) <- conv q e2
        (u3,frag3,hole3) <- naming (BOp2 u1 u2)
        fillHole frag2 hole1
        fillHole frag3 hole2
        pure (u3,frag1,hole3)
      ELet name rhs body -> do
        (u1,frag1,hole1) <- conv q rhs
        (u2,frag2,hole2) <- conv (Map.insert name u1 q) body
        fillHole frag2 hole1
        pure (u2,frag1,hole2)
  let q0 = Map.empty
  (u,frag,h) <- conv q0 e0
  fillHole (AReturn u) h
  eliminateFilledHoles frag

----------------------------------------------------------------------
data Pipe = Pipe Anf (IORef (Maybe Anf))

joinPipe :: Pipe -> Pipe -> IO Pipe
joinPipe (Pipe f1 h1) (Pipe f2 h2) = do
  fillHole f2 h1
  pure (Pipe f1 h2)

applyPipe :: Anf -> Pipe -> IO Anf
applyPipe anf (Pipe frag hole) = do
  fillHole anf hole
  pure frag

type Res4 = IO (Unique, Pipe)
convertP :: Exp -> IO Anf
convertP e0 = do
  counter :: IORef Int <- newIORef 1
  let
    naming :: Base -> Res4
    naming rhs = do
      u <- fresh counter
      hole <- newIORef Nothing
      let frag = ALet u rhs (AHole hole)
      pure (u,Pipe frag hole)
    conv :: Env -> Exp -> Res4
    conv q = \case
      EVar x -> do
        let u = look q x
        naming (BAlias u)
      ENum n -> do
        naming (BNum n)
      EOp1 e1 -> do
        (u1,pipe1) <- conv q e1
        (u2,pipe2) <- naming (BOp1 u1)
        pipe12 <- joinPipe pipe1 pipe2
        pure (u2,pipe12)
      EOp2 e1 e2 -> do
        (u1,pipe1) <- conv q e1
        (u2,pipe2) <- conv q e2
        (u3,pipe3) <- naming (BOp2 u1 u2)
        pipe12 <- joinPipe pipe1 pipe2
        pipe123 <- joinPipe pipe12 pipe3
        pure (u3,pipe123)
      ELet name rhs body -> do
        (u1,pipe1) <- conv q rhs
        (u2,pipe2) <- conv (Map.insert name u1 q) body
        pipe12 <- joinPipe pipe1 pipe2
        pure (u2,pipe12)
  let q0 = Map.empty
  (u,pipe) <- conv q0 e0
  frag <- applyPipe (AReturn u) pipe
  eliminateFilledHoles frag

----------------------------------------------------------------------
data PipeX = PipeX0 | PipeX Anf (IORef (Maybe Anf))

joinPipeX :: PipeX -> PipeX -> IO PipeX
joinPipeX = \case
  PipeX0 -> \pipe -> pure pipe
  pipe1@(PipeX f1 h1) -> \case
    PipeX0 -> pure pipe1
    PipeX f2 h2 -> do
      fillHole f2 h1
      pure (PipeX f1 h2)

applyPipeX :: Anf -> PipeX -> IO Anf
applyPipeX anf = \case
  PipeX0 -> pure anf
  PipeX frag hole -> do
    fillHole anf hole
    pure frag

type Res5 = IO (Unique, PipeX)
convertPX :: Exp -> IO Anf
convertPX e0 = do
  counter :: IORef Int <- newIORef 1
  let
    naming :: Base -> Res5
    naming rhs = do
      u <- fresh counter
      hole <- newIORef Nothing
      let frag = ALet u rhs (AHole hole)
      pure (u,PipeX frag hole)
    conv :: Env -> Exp -> Res5
    conv q = \case
      EVar x -> do
        let u = look q x
        pure (u, PipeX0)
      ENum n -> do
        naming (BNum n)
      EOp1 e1 -> do
        (u1,pipe1) <- conv q e1
        (u2,pipe2) <- naming (BOp1 u1)
        pipe12 <- joinPipeX pipe1 pipe2
        pure (u2,pipe12)
      EOp2 e1 e2 -> do
        (u1,pipe1) <- conv q e1
        (u2,pipe2) <- conv q e2
        (u3,pipe3) <- naming (BOp2 u1 u2)
        pipe12 <- joinPipeX pipe1 pipe2
        pipe123 <- joinPipeX pipe12 pipe3
        pure (u3,pipe123)
      ELet name rhs body -> do
        (u1,pipe1) <- conv q rhs
        (u2,pipe2) <- conv (Map.insert name u1 q) body
        pipe12 <- joinPipeX pipe1 pipe2
        pure (u2,pipe12)
  let q0 = Map.empty
  (u,pipe) <- conv q0 e0
  frag <- applyPipeX (AReturn u) pipe
  eliminateFilledHoles frag

----------------------------------------------------------------------
convertFM :: Exp -> IO Anf
convertFM e0 = do
  counter :: IORef Int <- newIORef 1
  runFM do
  let
    conv :: Env -> Exp -> FM Unique
    conv q = \case
      EVar x -> do
        pure (look q x)
      ENum n -> do
        namingFM counter (BNum n)
      EOp1 e1 -> do
        u1 <- conv q e1
        namingFM counter (BOp1 u1)
      EOp2 e1 e2 -> do
        u1 <- conv q e1
        u2 <- conv q e2
        namingFM counter (BOp2 u1 u2)
      ELet name rhs body -> do
        uRhs <- conv q rhs
        conv (Map.insert name uRhs q) body

  let q0 = Map.empty
  conv q0 e0

data FM a = FMX (IO (a,(Anf -> Anf)))

namingFM :: IORef Int -> Base -> FM Unique
namingFM counter rhs = do
  u <- mIO (fresh counter)
  let f body = ALet u rhs body
  FMX (pure (u, f))

pureFM :: a -> FM a
pureFM a = FMX (pure (a,id))

bindFM :: FM a -> (a -> FM b) -> FM b
bindFM (FMX io) g = FMX do
  (a,f1) <- io
  let (FMX io2) = g a
  (b,f2) <- io2
  pure (b, f1 . f2)

runFM :: FM Unique -> IO Anf
runFM (FMX io) = do
  (a,f) <- io
  pure (f (AReturn a))

mIO :: IO a -> FM a
mIO io = FMX do
  a <- io
  pure (a,id)

instance Functor FM where fmap = liftM
instance Applicative FM where (<*>) = ap; pure = pureFM
instance Monad FM where (>>=) = bindFM
