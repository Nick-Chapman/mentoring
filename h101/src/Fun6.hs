
module Fun6 where -- (main) where

main :: IO ()
main = do
  print "Fun6"
{-  let
    sam = do
      let add8 =
            Abs8 $ \arg ->
              LetAdc (arg,arg,Zero1) (\(res,_) -> res)
      let times3 =
            Abs8 $ \arg -> Ret8 (add8(add8 (arg,arg),arg))

      let prog =
            Get8 $ \arg -> Put8 (times3 arg) Halt

      prog

  print sam


data E8 where
  LetAdc :: (E8,E8,E1) -> ((E8,E1) -> E8) -> E8

data E1 where
  Zero1 :: E1
-}

{-
data Prog where
  Halt :: Prog
  SetMem :: E16 -> E8 -> Prog -> Prog
  ReadMem :: E16 -> (E8 -> Prog) -> Prog


data E8 where
  Lit8 :: V8 -> E8
  LetAdc :: (E8,E8,E1) -> ((E8,E1) -> 

data R8

type Addr = V16
type Byte = V8
type Cond = V1

data V16
data V8
data V1

data E16
data E8
data E1
-}
