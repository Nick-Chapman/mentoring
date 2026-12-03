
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
  putStr (unlines (prettyAnf anf))

explode :: Bool
explode = False

example :: Exp
example =
  ELam "a" $ ECases (ea)
--  [ (this a (that b c), rhs "case1" [ea,eb,ec])
--  , (that (this z a) (this b c), rhs "case2" [ea,eb,ec])
--  , (p1, rhs "case-num-1" [])
--  [ (this (k 1) ("b" `as` k 2), rhs "case-12" [ea,eb])
--  [ (this (k 1) ("b" `as` c), rhs "case-12" [ea,eb,ec])
--  , (this ("b" `as` k 3) (k 4), rhs "case-34" [ea,eb])
--  [ "b" `as` ("c" `as` d) --> rhs "catch" [ea,eb,ec,ed]
--  , ("b" `as` this (k 1) ("c" `as` k 2), rhs "case-12" [ea,eb,ec])

--  [ (that a b, comp ea eb) ?--> rhs "that-AA" [ea,eb]
--  , this (k 1) a --> rhs "this-1?" [ea]
--  , a --> ea
--  , that a (k 2) --> rhs "that-?2" [ea]

--  [ this (k 1) (k 2) --> rhs "this-12" []
--  , k 3 --> rhs "just-3" []

  [ this (k 1) (k 2) --> rhs "this-12" []
  , this (k 3) (k 4) --> rhs "this-34" []
  ]
  where
    comp a b = EOp [ETxt "eq",a,b]
    (-->) p e = (p,Nothing,e)
    (?-->) (p,g) e = (p,Just g,e)
    op1 e = EOp [ETxt "op1", e]
    p1 = PNum 1
    p2 = PNum 2
    p3 = PNum 3
    k = PNum
    rhs txt args = EOp (ETxt txt : args)
    this x y = PCon "This" [x,y]
    that x y = PCon "That" [x,y]
    txt `as` sub = PVar txt (Just sub)
    a = var "a"
    b = var "b"
    c = var "c"
    d = var "d"
    z = var "z"
    var x = PVar x Nothing
    ea = EVar "a"
    eb = EVar "b"
    ec = EVar "c"
    ed = EVar "d"
    _hold = (z,p1,p2,p3,op1,that,a,b,c,d,ea,eb,ec,ed,(as),this,rhs,k,(?-->),comp)

----------------------------------------------------------------------
-- source language

data Exp
  = ENum Int
  | ETxt String
  | EOp [Exp]
  | ELet Name Exp Exp
  | EVar Name
  | ELam Name Exp
  | ECases Exp [Arm]

type Arm = (Pat,Maybe Exp,Exp)
type Name = String
type Con = String

data Pat
  = PVar Name (Maybe Pat)
  | PNum Int
  | PCon Con [Pat]

----------------------------------------------------------------------
-- target language

data Anf
  = AReturn Base
  | ALam Unique Anf
  | ALet Unique Base Anf
  | ACases Atom [ARule]
  | AFail

aIf :: Atom -> (Anf,Anf) -> Anf
aIf i (t,e) = ACases i [(apTrue,t),(apFalse,e)]
  where
    apTrue = APCon "True" []
    apFalse = APCon "False" []

data Atom
  = AVar Unique
  | ATxt String

data Base
  = BNum Int
  | BOp [Atom]
  | BAlias Atom

type ARule = (APat,Anf) -- Anf version of an Arm

data APat
  = APAtom Atom
  | APWild
  | APNum Int -- if we make Num an atom, then we wont need this
  | APCon Con [Atom]

newtype Unique = Unique Int

----------------------------------------------------------------------
-- pretty (Source)

prettyE :: Exp -> String
prettyE = \case
  EVar x -> x
  ENum n -> show n
  ETxt t -> show t
  EOp es -> printf "op( %s )" (intercalate ", " $ map prettyE es)
  ELet x rhs body -> printf "let %s = %s in %s" x (prettyE rhs) (prettyE body)
  ELam x body -> printf "\\%s -> %s" x (prettyE body)
  ECases scrut arms ->
    printf "(case %s of %s)"
    (prettyE scrut)
    (intercalate ";" (map prettyArm arms))

prettyArm :: Arm -> String
prettyArm = \case
  (pat,Nothing,rhs) ->
    printf "%s -> %s" (prettyP pat) (prettyE rhs)
  (pat,Just guard,rhs) ->
    printf "%s | %s -> %s" (prettyP pat) (prettyE guard) (prettyE rhs)

prettyP :: Pat -> String
prettyP = \case
  PVar x Nothing -> x
  PVar x (Just sub) -> printf "%s as(%s)" x (prettyP sub)
  PNum n -> show n
  PCon con [] -> con
  PCon con ps -> printf "%s( %s )" con (intercalate ", " $ map prettyP ps)

----------------------------------------------------------------------
-- pretty (Target)

prettyAnf :: Anf -> [String]
prettyAnf = \case
  AReturn base -> [prettyBase base]
  ALam u body ->
    [printf "\\%s ->" (prettyU u)]
    ++ tab (prettyAnf body)
  ALet u rhs body ->
    [printf "let %s = %s" (prettyU u) (prettyBase rhs)]
    ++ prettyAnf body
  ACases scrut rules ->
    [printf "case %s of" (prettyAtom scrut)]
    ++ tab (concat [prettyRule rule | rule <- rules])
  AFail -> ["FAIL"]

prettyBase :: Base -> String
prettyBase = \case
  BNum n -> show n
  BOp atoms -> printf "op( %s )" (intercalate ", " $ map prettyAtom atoms)
  BAlias atom -> prettyAtom atom

prettyAtom :: Atom -> String
prettyAtom = \case
  AVar u -> prettyU u
  ATxt t -> show t

prettyRule :: ARule -> [String]
prettyRule (pat,rhs) =
  [printf "%s ->" (prettyAP pat)]
  ++ tab (prettyAnf rhs)

tab :: [String] -> [String]
tab xs = ["  "++x | x <-xs ]

prettyAP :: APat -> String
prettyAP = \case
  APAtom atom -> prettyAtom atom
  APWild -> "_"
  APNum n -> show n
  APCon con xs -> printf "%s( %s )" con (intercalate ", " $ map prettyAtom xs)

prettyU :: Unique -> String
prettyU (Unique i) = printf "u%d" i

----------------------------------------------------------------------
-- convert

convertStart :: Exp -> M Anf
convertStart = convert Map.empty (pure AFail)

type Env = Map Name Atom

look :: Env -> Name -> Atom
look q x = do
  let err = error $ show ("look",x)
  maybe err id $ Map.lookup x q

convert :: Env -> M Anf -> Exp -> M Anf
convert q fail = \case
  ECases scrut arms -> do
    convA q scrut \scrut -> do
      convertArmsTop q scrut fail arms
  ELam name body -> do
    u <- FreshM
    body <- convert (Map.insert name (AVar u) q) (pure AFail) body
    pure (ALam u body)
  e0 -> do
    convB q e0 \b -> do
      pure (AReturn b)

convertArmsTop :: Env -> Atom -> M Anf -> [Arm] -> M Anf
convertArmsTop q scrut fail arms = do
  arms <- convArms q scrut fail arms
--  fail <- fail
--  pure (ACases scrut (arms++[(APWild,fail)]))
  pure (ACases scrut arms)

convArms :: Env -> Atom -> M Anf -> [Arm] -> M [ARule]
convArms q scrut fail = \case
  [] -> do
    fail <- fail
    pure [(APWild,fail)]
  arm:arms -> do
    case explode of
      True -> do
        let fail' = convertArmsTop q scrut fail arms
        rule <- convArm q fail' arm
        pure [rule]
      False -> do
        rule <- convArm q fail arm
        rules <- convArms q scrut fail arms
        pure (rule:rules)

convB :: Env -> Exp -> (Base -> M Anf) -> M Anf
convB q = \case
  EVar x -> \k -> do
    k (BAlias (look q x))
  ENum n -> \k -> do
    k (BNum n)
  ETxt t -> \k -> do
    k (BAlias (ATxt t))
  EOp es -> \k -> do
    convAs q es \xs -> do
      k (BOp xs)
  ELet name rhs body -> \k -> do
    convA q rhs \rhs -> do
      convB (Map.insert name rhs q) body k
  e -> \k -> do
    convA q e \x -> k (BAlias x)

convA :: Env -> Exp -> (Atom -> M Anf) -> M Anf
convA q = \case
  EVar x -> \k -> do
    k (look q x)
  ENum n -> \k -> do
    naming (BNum n) k -- numbers must be named
  ETxt t -> \k -> do
    k (ATxt t) -- but not text (just to see the difference!)
  EOp es -> \k -> do
    convAs q es \xs -> do
      naming (BOp xs) k
  ELet name rhs body -> \k -> do
    convA q rhs \rhs -> do
      convA (Map.insert name rhs q) body k
  ELam{} -> do
    undefined
  ECases{} -> do
    undefined -- TODO -- need name arb Anf

convAs :: Env -> [Exp] -> ([Atom] -> M Anf) -> M Anf
convAs q = \case
  [] -> \k -> k []
  e:es -> \k -> do
    convA q e \x -> do
      convAs q es \xs -> do
        k (x:xs)

convArm :: Env -> M Anf -> Arm -> M ARule
convArm q fail = \case
  (pat,Nothing,rhs) -> do
    convPat q fail pat \q apat -> do
      rhs <- convert q fail rhs
      pure (apat,rhs)
  (pat,Just guard,rhs) -> do
    convPat q fail pat \q apat -> do
      guardedRhs <- do
        convA q guard \guard -> do
          rhs <- convert q fail rhs
          fail <- fail
          pure (aIf guard (rhs,fail))
      pure (apat,guardedRhs)

convPat :: Env -> M Anf -> Pat -> (Env -> APat -> M ARule) -> M ARule
convPat q fail = \case
  PNum n -> \k -> do
    k q (APNum n)
  PCon con ps -> \k -> do
    convPas q fail ps \q xs -> do
      k q (APCon con xs)
  PVar name Nothing -> \k -> do
    atom <- AVar <$> FreshM
    k (Map.insert name atom q) (APAtom atom)
  PVar name (Just pat) -> \k -> do
    convPa q fail pat \q atom -> do
      k (Map.insert name atom q) (APAtom atom)

convPa :: Env -> M Anf -> Pat -> (Env -> Atom -> M ARule) -> M ARule
convPa q fail pat k = do
  convPat q fail pat \q -> \case
    APAtom atom -> k q atom -- optimization to avoid alias names
    pat -> do
      atom <- AVar <$> FreshM -- not (yet) bound to any name
      (patOuter,res) <- k q atom
      fail <- fail
      let res' = ACases atom [(pat,res),(APWild,fail)]
      --let res' = ACases atom [(pat,res)]
      pure (patOuter, res')

convPas :: Env -> M Anf -> [Pat] -> (Env -> [Atom] -> M ARule) -> M ARule
convPas q fail = \case
  [] -> \k -> k q []
  p:ps -> \k -> do
    convPa q fail p \q x -> do
      convPas q fail ps \q xs -> do
        k q (x:xs)

naming :: Base -> (Atom -> M Anf) -> M Anf
naming rhs k = do
  u <- FreshM
  body <- k (AVar u)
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

runM :: M a -> IO a -- TODO: manage Env here too
runM m0 = loop 1 m0 k0
  where
    k0 _ = pure
    loop :: State -> M a -> (State -> a -> IO b) -> IO b
    loop s m k = case m of
      PureM a -> k s a
      BindM m g -> loop s m \s a -> loop s (g a) k
      FreshM -> k (s+1) (Unique s)

type State = Int
