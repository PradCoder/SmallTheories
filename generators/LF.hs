module LF where

import Prelude hiding (all)

import Data.Functor

-- TODO : Understanding Code
-- What is a logical framework (not really that useful)
-- How is MLTT a logical framework (I don't think so)
-- Encode-Decode maaay be helped with this, non-trivial likelihood
-- Understanding the code is more useful here to get things to work fast

-- * De Bruijn Bullshit

-- | De Bruijn levels
newtype Lvl = Lvl { unLvl :: Int }
  deriving (Show, Eq)

-- | De Bruijn indicies
newtype Idx = Idx { unIdx :: Int }
  deriving (Show)

-- * Theory presentations

data Operation =
  Operation
  { args :: [Sort]
  -- ^ Types of the arguments.
  , ret  :: Sort
  -- ^ Return type.
  }
  deriving (Show)

-- Term data type
data Tm
  = Var Idx
  | App Lvl [Tm]
  deriving (Show)

-- Equation
data Equation = Equation [Sort] Tm Tm
  deriving (Show)

-- | A theory.
data Thy =
  Thy
  { sorts :: Int
  , operations :: [Operation]
  , equations :: [Equation]
  }
  deriving (Show)

-- Empty theory record
emptyThy :: Thy
emptyThy = Thy { sorts = 0, operations = [], equations = [] }

-- * Term-builders

-- | Idea here is that we keep track of the size of the local context.
newtype TB a = TB { runTB :: Int -> a }
  deriving (Functor)

-- Term builder applicative
instance Applicative TB where
  pure a = TB (\_ -> a)
  tbf <*> tba = TB \n -> (runTB tbf n) (runTB tba n)

-- DeBruijn levels
-- local variables are indices
-- levels are for global context
-- no need to worry about shifting terms while extending
-- context
lvl :: Lvl -> TB Tm
lvl (Lvl x) = TB \n -> Var (Idx (n - x - 1))

-- Clarify DeBruijn levels vs indices
-- read context like a list (queue) instead of a snoc list (stack)
scope :: (TB Tm -> TB a) -> TB a
scope k = TB \n ->
  runTB (k (lvl (Lvl n))) (n + 1)

all :: Sort -> (TB Tm -> TB Equation) -> TB Equation
all alpha k = scope k <&> \(Equation tps lhs rhs) -> Equation (alpha : tps) lhs rhs

(===) :: TB Tm -> TB Tm -> TB Equation
(===) = liftA2 (Equation [])

app :: Lvl -> [TB Tm] -> TB Tm
app f xs = App f <$> sequenceA xs

-- * Elaboration

newtype ElabM a = ElabM { runElabM :: Thy -> (Thy, a) }

elaborate :: ElabM a -> Thy
elaborate m = fst $ runElabM m emptyThy

newtype Sort = Sort { unSort :: Lvl }
  deriving (Show, Eq)

data Tp
  = Sort :-> Tp
  | El Sort

infixr 4 :->

instance Functor ElabM where
  fmap f m = ElabM \thy0 ->
    let (thy1, a) = runElabM m thy0
    in (thy1, f a)

instance Applicative ElabM where
  pure a = ElabM \thy0 -> (thy0, a)
  mf <*> ma = ElabM \thy0 ->
    let
      (thy1, f) = runElabM mf thy0
      (thy2, a) = runElabM ma thy1
    in (thy2, f a)

instance Monad ElabM where
  return = pure
  m >>= f = ElabM \thy0 ->
    let (thy1, a) = runElabM m thy0
    in runElabM (f a) thy1

defineOperation :: Operation -> ElabM Lvl
defineOperation o = ElabM \thy -> (thy { operations = o:operations thy }, Lvl (length (operations thy)))

defineEquation :: Equation -> ElabM ()
defineEquation e = ElabM \thy -> (thy { equations = e:equations thy }, ())

sort :: ElabM Sort
sort = ElabM \thy0 ->
  (thy0 { sorts = sorts thy0 + 1 }, Sort (Lvl (sorts thy0)))

equation :: TB Equation -> ElabM ()
equation tb =
  let e = runTB tb 0
  in defineEquation e

operation :: Tp -> ElabM ([TB Tm] -> TB Tm)
operation alpha = do
  f <- defineOperation (mkOperation alpha)
  pure (\xs -> app f xs)
  where
    mkOperation :: Tp -> Operation
    mkOperation (alpha :-> beta) =
      let o = mkOperation beta
      in (o { args = alpha : args o })
    mkOperation (El alpha) = Operation [] alpha

constant :: Tp -> ElabM (TB Tm)
constant alpha = do
  o <- operation alpha
  pure (o [])

pointedMagma = do
  carrier <- sort
  mul <- operation (carrier :-> carrier :-> El carrier)
  pt <- constant (El carrier)
  pure (carrier, mul, pt)

monoid = do
  (carrier, mul, pt) <- pointedMagma
  equation $ all carrier \x -> mul [ x , pt ] === x
  equation $ all carrier \x -> mul [ pt , x ] === x
  equation $ all carrier \x -> all carrier \y -> all carrier \z -> mul [ x , mul [ y , z ] ] === mul [ mul [ x , y ], z ]
  pure (carrier, mul, pt)

actionOn a = do
  b <- sort
  f <- operation (a :-> b :-> El b)
  pure (b, f)

monoidAction = do
  (carrier, mul, unit) <- monoid
  (set, act) <- actionOn carrier
  equation $ all carrier \m -> all carrier \n -> all set \x -> act [ mul [ m, n ] , x ] === act [ m, act [ n, x ] ]
  equation $ all set \x -> act [ unit , x ] === x


-- | Fair disjunction.
interleave :: [a] -> [a] -> [a]
interleave [] ys = ys
interleave (x:xs) ys = x:interleave ys xs

interleaves :: [[a]] -> [a]
interleaves = foldr interleave []

-- | Fair conjunction.
(>>-) :: [a] -> (a -> [b]) -> [b]
[] >>- f = []
(x:xs) >>- f = interleave (f x) (xs >>- f)

(-<<) :: (a -> [b]) -> [a] -> [b]
(-<<) = flip (>>-)

enumerate :: [Thy]
enumerate = enumerateExtensions emptyThy

enumerateExtensions :: Thy -> [Thy]
enumerateExtensions thy =
  thy : interleaves
  [ enumerateOperations thy >>- \o -> enumerateExtensions (addOperation thy o)
  , enumerateEquations thy [] >>- \e -> enumerateExtensions (addEquation thy e)
  , enumerateExtensions (addSort thy)
  ]

addSort :: Thy -> Thy
addSort t = t { sorts = sorts t + 1 }

addOperation :: Thy -> Operation -> Thy
addOperation t o = t { operations = o:operations t }

addEquation :: Thy -> Equation -> Thy
addEquation t e = t { equations = e:equations t }

pickSort :: Thy -> [Sort]
pickSort thy = [ Sort (Lvl i) | i <- [0.. sorts thy - 1] ]

pickOperation :: Thy -> Sort -> [(Lvl, Operation)]
pickOperation thy alpha = filter (\(_, o) -> ret o == alpha) $ zip [ Lvl i | i <- [0..] ] (operations thy)

pushSort :: Sort -> Operation -> Operation
pushSort alpha o = o { args = alpha:args o }

enumerateOperations :: Thy -> [Operation]
enumerateOperations thy =
  pickSort thy >>- \alpha ->
  Operation [] alpha : (pushSort alpha <$> enumerateOperations thy)

pickVar :: [Sort] -> Sort -> [Idx]
pickVar gamma alpha =
  fmap fst $ filter (\(i, beta) -> alpha == beta) $ zip [ Idx i | i <- [0..] ] gamma

enumerateTermsOfDepth :: Thy -> [Sort] -> Sort -> Int -> [Tm]
enumerateTermsOfDepth thy gamma alpha 0 = Var <$> pickVar gamma alpha
enumerateTermsOfDepth thy gamma alpha depth =
  pickOperation thy alpha >>- \(f, o) ->
  App f <$> traverse (\beta -> enumerateTermsOfDepth thy gamma beta (depth - 1)) (args o)

enumerateTerms :: Thy -> [Sort] -> Sort -> [Tm]
enumerateTerms thy gamma alpha =
  -- We use iterative deepening to avoid blowing up when we try
  -- to generate an unquantified equation in a theory with an endomap.

  -- HACK: iterative deepening has a bug somewhere, but it goes away if we add an
  -- upper bound here!
  enumerateTermsOfDepth thy gamma alpha -<< [0..10]

enumerateEquations :: Thy -> [Sort] -> [Equation]
enumerateEquations thy gamma =
  pickSort thy >>- \alpha ->
    interleave
      (enumerateTerms thy gamma alpha >>- \lhs -> enumerateTerms thy gamma alpha >>- \rhs -> pure (Equation gamma lhs rhs))
      (enumerateEquations thy (alpha:gamma))
