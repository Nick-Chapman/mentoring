
module CompilingPatterns (main) where

import Text.Printf (printf)
import Data.Map (Map)
import Data.List (intercalate)
import Data.Map qualified as Map
import Control.Monad (ap,liftM)

main :: IO ()
main = do
  putStrLn "[EXP]"
  putStrLn (prettyE example <> "\n")
  anf <- runM (convertStart example)
  putStrLn "[ANF]"
  putStr (unlines (prettyA anf))

example :: Exp
example =
  ECases (ENum 1)
  [ (PCon2 "C1" (PVar "a") (PCon2 "C2" (PVar "b") (PVar "c")) ,EOp3 (EVar "a") (EVar "b") (EVar "c"))
  , (PCon2 "C3" (PCon2 "C4" (PVar "z") (PVar "a")) (PCon2 "C5" (PVar "b") (PVar "c")) ,EOp3 (EVar "a") (EVar "b") (EVar "c"))
  ]

----------------------------------------------------------------------
-- source language

data Exp
  = ENum Int
  | EOp1 Exp
  | EOp2 Exp Exp
  | EOp3 Exp Exp Exp
  | ELet Name Exp Exp
  | EVar Name
  | ECases Exp [Arm]

type Arm = (Pat,Exp) -- TODO guards
type Name = String
type Con = String

data Pat -- TODO: as-patterns, PNum
  = PVar Name
  | PCon2 Con Pat Pat

----------------------------------------------------------------------
-- target language

data Anf
  = AReturn Unique
  | ALet Unique Base Anf
  | ACases Unique [ARule] Anf
  | AFail

type ARule = (APat,Anf) -- Anf version of an Arm

data APat
  = APVar Unique
  | APCon2 Con Unique Unique

data Base
  = BNum Int
  | BOp1 Unique
  | BOp2 Unique Unique
  | BOp3 Unique Unique Unique

newtype Unique = Unique Int

----------------------------------------------------------------------
-- pretty

prettyE :: Exp -> String
prettyE = \case
  EVar x -> x
  ENum n -> show n
  EOp1 e1 -> printf "op1( %s )" (prettyE e1)
  EOp2 e1 e2 -> printf "op2( %s, %s )" (prettyE e1) (prettyE e2)
  EOp3 e1 e2 e3 -> printf "op3( %s, %s, %s )" (prettyE e1) (prettyE e2) (prettyE e3)
  ELet x rhs body -> printf "let %s = %s in %s" x (prettyE rhs) (prettyE body)
  ECases scrut arms ->
    printf "(case %s of %s)"
    (prettyE scrut)
    (intercalate ";" (map prettyArm arms))

prettyArm :: Arm -> String
prettyArm (pat,rhs) = printf "%s -> %s" (prettyP pat) (prettyE rhs)

prettyP :: Pat -> String
prettyP = \case
  PVar x -> x
  PCon2 con p1 p2 -> printf "%s( %s, %s )" con (prettyP p1) (prettyP p2)

prettyA :: Anf -> [String]
prettyA = \case
  AReturn u -> [prettyU u]
  ALet u rhs body -> printf "let %s = %s" (prettyU u) (prettyB rhs) : prettyA body
  ACases scrut rules def ->
    [printf "case %s of" (prettyU scrut)]
    ++ tab (concat [prettyRule rule | rule <- rules]
            ++ [printf "_ ->"] ++ tab (prettyA def))
  AFail -> ["FAIL"]

prettyRule :: ARule -> [String]
prettyRule (pat,rhs) =
  [printf "%s ->" (prettyAP pat)]
  ++ tab (prettyA rhs)

tab :: [String] -> [String]
tab xs = ["  "++x | x <-xs ]

prettyAP :: APat -> String
prettyAP = \case
  APVar u -> prettyU u
  APCon2 con u1 u2 -> printf "%s( %s, %s )" con (prettyU u1) (prettyU u2)

prettyB :: Base -> String
prettyB = \case
  BNum n -> show n
  BOp1 u1 -> printf "op1( %s )" (prettyU u1)
  BOp2 u1 u2 -> printf "op2( %s, %s )" (prettyU u1) (prettyU u2)
  BOp3 u1 u2 u3 -> printf "op3( %s, %s, %s )" (prettyU u1) (prettyU u2) (prettyU u3)

prettyU :: Unique -> String
prettyU (Unique i) = printf "u%d" i

----------------------------------------------------------------------
-- convert

convertStart :: Exp -> M Anf
convertStart = convert Map.empty

convert :: Env -> Exp -> M Anf
convert q = \case
  ECases scrut arms -> do
    conv q scrut \scrut -> do
      arms <- sequence [ convArm q arm | arm <- arms ]
      pure (ACases scrut arms AFail)
  e0 -> do
    conv q e0 \x -> do
      pure (AReturn x)

convArm :: Env -> Arm -> M ARule
convArm q (pat,rhs) = do
  convP q pat \q apat -> do
    rhs <- convert q rhs
    pure (apat,rhs)

convP :: Env -> Pat -> (Env -> APat -> M ARule) -> M ARule
convP q pat k = case pat of
  PVar name -> do
    u <- FreshM
    let q' = Map.insert name u q
    k q' (APVar u)
  PCon2 con p1 p2 -> do
    convPu q p1 \q u1 -> do
      convPu q p2 \q u2 -> do
        k q (APCon2 con u1 u2)

convPu :: Env -> Pat -> (Env -> Unique -> M ARule) -> M ARule
convPu q pat k = do
  convP q pat \q -> \case
    APVar u -> k q u
    pat -> do
      u <- FreshM
      (patOuter,res) <- k q u
      pure (patOuter, ACases u [(pat,res)] AFail) -- TODO: use fail continuation

conv :: Env -> Exp -> (Unique -> M Anf) -> M Anf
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
  EOp3 e1 e2 e3 -> \k -> do
    conv q e1 \u1 -> do
      conv q e2 \u2 -> do
        conv q e3 \u3 -> do
          naming (BOp3 u1 u2 u3) k
  ELet name rhs body -> \k -> do
    conv q rhs \uRhs -> do
      conv (Map.insert name uRhs q) body k
  ECases{} -> do
    undefined -- TODO -- need a version of cases in Base?

type Env = Map Name Unique

look :: Env -> Name -> Unique
look q x = do
  let err = error $ show ("look",x)
  maybe err id $ Map.lookup x q

naming :: Base -> (Unique -> M Anf) -> M Anf
naming rhs k = do
  u <- FreshM
  body <- k u
  pure (ALet u rhs body)

----------------------------------------------------------------------
-- Monad for Fresh Vars

instance Functor M where fmap = liftM
instance Applicative M where (<*>) = ap; pure = PureM
instance Monad M where (>>=) = BindM

data M a where
  PureM :: a -> M a
  BindM :: M a -> (a -> M b) -> M b
  FreshM :: M Unique

runM :: M a -> IO a
runM m0 = loop 1 m0 k0
  where
    k0 _ = pure
    loop :: State -> M a -> (State -> a -> IO b) -> IO b
    loop s m k = case m of
      PureM a -> k s a
      BindM m g -> loop s m \s a -> loop s (g a) k
      FreshM -> k (s+1) (Unique s)

type State = Int
