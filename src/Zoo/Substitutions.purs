-- | The Morphism Zoo - Type Substitution Pages
-- |
-- | Each morphism gets a sequence of algebraic substitution steps showing
-- | how the abstract type signature specializes to a concrete example.
-- | These are the "math book" pages — Tufte-styled, click-through from
-- | the children's book panels.
module Zoo.Substitutions where

-- | A single substitution step: a type expression with an annotation
-- | explaining what changed.
type Step =
  { signature :: String    -- The type expression at this step
  , annotation :: String   -- What substitution was applied
  , highlight :: String    -- Which part changed (for future GUP highlighting)
  }

-- | A complete substitution page for one morphism.
type SubstitutionPage =
  { morphism :: String         -- Name
  , tagline :: String          -- Short description
  , general :: String          -- The fully general signature
  , usageCode :: String        -- Concrete usage example
  , example :: String          -- What concrete example we're specializing to
  , substitutions :: String    -- "f = ExprF, a = Int" etc.
  , steps :: Array Step        -- The substitution sequence
  , punchline :: String        -- The final insight
  }

-- =============================================================================
-- CATA: Evaluate an expression tree
-- =============================================================================

cataPage :: SubstitutionPage
cataPage =
  { morphism: "Catamorphism"
  , tagline: "Folds a structure from the bottom up"
  , general: "cata :: Functor f => (f a -> a) -> Fix f -> a"
  , usageCode: "-- Evaluate an expression tree\neval :: Expr -> Int\neval = cata $ case _ of\n  LitF n     -> n\n  AddF x y   -> x + y\n  MulF x y   -> x * y\n  SubF x y   -> x - y"
  , example: "Evaluating (2 * 3) + (10 - 2) = 14"
  , substitutions: "f = ExprF, a = Int"
  , steps:
      [ { signature: "cata :: Functor f => (f a -> a) -> Fix f -> a"
        , annotation: "The general signature. f is any functor, a is the result type."
        , highlight: "f a"
        }
      , { signature: "cata :: (ExprF a -> a) -> Fix ExprF -> a"
        , annotation: "Substitute f = ExprF. Our functor is the expression language."
        , highlight: "ExprF"
        }
      , { signature: "cata :: (ExprF Int -> Int) -> Fix ExprF -> Int"
        , annotation: "Substitute a = Int. We're folding to integer results."
        , highlight: "Int"
        }
      , { signature: "cata :: (ExprF Int -> Int) -> Expr -> Int"
        , annotation: "Fix ExprF is just Expr — the recursive expression type."
        , highlight: "Expr"
        }
      , { signature: "cata evalAlgebra :: Expr -> Int"
        , annotation: "Apply the algebra. evalAlgebra :: ExprF Int -> Int handles each case:"
        , highlight: "evalAlgebra"
        }
      , { signature:
            """evalAlgebra (LitF n)   = n
evalAlgebra (AddF x y) = x + y
evalAlgebra (MulF x y) = x * y
evalAlgebra (SubF x y) = x - y"""
        , annotation: "Each constructor gets its children already folded to Int. The algebra just combines them."
        , highlight: "x + y"
        }
      , { signature: "eval :: Expr -> Int\neval = cata evalAlgebra"
        , annotation: "The final program. cata handles the recursion — the algebra handles one layer."
        , highlight: "eval"
        }
      ]
  , punchline: "Separation of concerns: the algebra says what to do at each node. cata says how to walk the tree."
  }

-- =============================================================================
-- ANA: Build a countdown list
-- =============================================================================

anaPage :: SubstitutionPage
anaPage =
  { morphism: "Anamorphism"
  , tagline: "Unfolds a structure from the top down"
  , general: "ana :: Functor f => (a -> f a) -> a -> Fix f"
  , usageCode: "-- Build a countdown list from n to 1\ncountdown :: Int -> List Int\ncountdown = ana $ \\n ->\n  if n <= 0\n    then NilF\n    else ConsF n (n - 1)"
  , example: "Building the list [4, 3, 2, 1] from the seed 4"
  , substitutions: "f = ListF Int, a = Int"
  , steps:
      [ { signature: "ana :: Functor f => (a -> f a) -> a -> Fix f"
        , annotation: "The general signature. A seed of type a grows into a recursive structure."
        , highlight: "a -> f a"
        }
      , { signature: "ana :: (a -> ListF Int a) -> a -> Fix (ListF Int)"
        , annotation: "Substitute f = ListF Int. We're building a list of integers."
        , highlight: "ListF Int"
        }
      , { signature: "ana :: (Int -> ListF Int Int) -> Int -> Fix (ListF Int)"
        , annotation: "Substitute a = Int. The seed is an integer (the starting count)."
        , highlight: "Int"
        }
      , { signature: "ana :: (Int -> ListF Int Int) -> Int -> ListR Int"
        , annotation: "Fix (ListF Int) is just ListR Int — the recursive list type."
        , highlight: "ListR Int"
        }
      , { signature: "ana rangeCoalgebra :: Int -> ListR Int"
        , annotation: "Apply the coalgebra. rangeCoalgebra :: Int -> ListF Int Int decides each layer:"
        , highlight: "rangeCoalgebra"
        }
      , { signature:
            """rangeCoalgebra n
  | n <= 0    = NilF          -- stop: no more layers
  | otherwise = ConsF n (n-1) -- emit n, seed the next layer with n-1"""
        , annotation: "Each call produces one list cell. The seed for the next layer is n-1."
        , highlight: "ConsF n (n-1)"
        }
      , { signature: "range :: Int -> ListR Int\nrange = ana rangeCoalgebra"
        , annotation: "The final program. ana handles the recursion — the coalgebra handles one layer."
        , highlight: "range"
        }
      ]
  , punchline: "Mirror image of cata: the coalgebra says how to produce one layer. ana says how to keep going."
  }

-- =============================================================================
-- HYLO: Factorial (unfold then fold, fused)
-- =============================================================================

hyloPage :: SubstitutionPage
hyloPage =
  { morphism: "Hylomorphism"
  , tagline: "Unfolds then folds — but never builds the middle!"
  , general: "hylo :: Functor f => (f b -> b) -> (a -> f a) -> a -> b"
  , usageCode: "-- Factorial: unfold to list, fold with multiply\n-- But the list is never actually built!\nfactorial :: Int -> Int\nfactorial = hylo multiply countdown\n  where\n  multiply NilF = 1\n  multiply (ConsF n acc) = n * acc"
  , example: "Factorial: 4 -> [4,3,2,1] -> 24, but the list is never built"
  , substitutions: "f = ListF Int, a = Int, b = Int"
  , steps:
      [ { signature: "hylo :: Functor f => (f b -> b) -> (a -> f a) -> a -> b"
        , annotation: "The general signature. An algebra AND a coalgebra, fused together."
        , highlight: "(f b -> b) -> (a -> f a)"
        }
      , { signature: "hylo :: (ListF Int b -> b) -> (a -> ListF Int a) -> a -> b"
        , annotation: "Substitute f = ListF Int. The intermediate structure is a list."
        , highlight: "ListF Int"
        }
      , { signature: "hylo :: (ListF Int Int -> Int) -> (Int -> ListF Int Int) -> Int -> Int"
        , annotation: "Substitute a = Int, b = Int. Seed and result are both integers."
        , highlight: "Int"
        }
      , { signature:
            """hylo productAlgebra rangeCoalgebra :: Int -> Int

-- The coalgebra UNFOLDS:        4 -> ConsF 4 3
-- The algebra FOLDS:            ConsF 4 (result of 3) -> 4 * (result of 3)
-- But they run TOGETHER — no list is allocated!"""
        , annotation: "Apply both. The intermediate ListF structure is consumed as fast as it's produced."
        , highlight: "productAlgebra rangeCoalgebra"
        }
      , { signature:
            """productAlgebra :: ListF Int Int -> Int
productAlgebra NilF          = 1
productAlgebra (ConsF n acc) = n * acc"""
        , annotation: "The algebra: multiply the element by the accumulated product."
        , highlight: "n * acc"
        }
      , { signature:
            """rangeCoalgebra :: Int -> ListF Int Int
rangeCoalgebra n
  | n <= 0    = NilF
  | otherwise = ConsF n (n - 1)"""
        , annotation: "The coalgebra: count down from n."
        , highlight: "ConsF n (n - 1)"
        }
      , { signature: "factorial :: Int -> Int\nfactorial = hylo productAlgebra rangeCoalgebra"
        , annotation: "The fusion law: cata alg <<< ana coalg = hylo alg coalg. No intermediate Fix f is ever built."
        , highlight: "factorial"
        }
      ]
  , punchline: "The magic of hylo: unfold and fold cancel out. The intermediate structure exists only in the types, never at runtime."
  }

-- =============================================================================
-- PARA: Factorial with memory
-- =============================================================================

paraPage :: SubstitutionPage
paraPage =
  { morphism: "Paramorphism"
  , tagline: "Folds with memory of the original"
  , general: "para :: Functor f => (f (Tuple (Fix f) a) -> a) -> Fix f -> a"
  , usageCode: "-- Get all suffixes: [1,2,3] -> [[1,2,3],[2,3],[3],[]]\ntails :: List a -> List (List a)\ntails = para $ case _ of\n  NilF -> [[]]\n  ConsF x (Tuple originalTail results) ->\n    (x : originalTail) : results"
  , example: "Factorial: n! = n * (n-1)!, needing both n and (n-1)!"
  , substitutions: "f = NatF, a = Int"
  , steps:
      [ { signature: "para :: Functor f => (f (Tuple (Fix f) a) -> a) -> Fix f -> a"
        , annotation: "Like cata, but the algebra receives a Tuple: (original subtree, recursive result)."
        , highlight: "Tuple (Fix f) a"
        }
      , { signature: "para :: (NatF (Tuple (Fix NatF) a) -> a) -> Fix NatF -> a"
        , annotation: "Substitute f = NatF. We're folding natural numbers."
        , highlight: "NatF"
        }
      , { signature: "para :: (NatF (Tuple Nat Int) -> Int) -> Nat -> Int"
        , annotation: "Substitute a = Int, and Fix NatF = Nat."
        , highlight: "Tuple Nat Int"
        }
      , { signature:
            """-- At each step, the algebra sees:
--   Tuple Nat Int = (the original sub-number, the already-computed factorial)

-- For n = 3 (Succ (Succ (Succ Zero))):
--   Step 1: algebra (SuccF (Tuple (Succ (Succ Zero)), 2))
--           original = 2, result = 2! = 2
--           answer = (2+1) * 2 = 6 = 3!"""
        , annotation: "The Tuple gives you BOTH: the original subtree to inspect AND the recursive result to use."
        , highlight: "Tuple"
        }
      , { signature:
            """algebra :: NatF (Tuple Nat Int) -> Int
algebra ZeroF = 1
algebra (SuccF (Tuple original result)) =
  (natToInt original + 1) * result"""
        , annotation: "natToInt original gives us n-1, so (n-1)+1 = n. Multiply by (n-1)! = result."
        , highlight: "(natToInt original + 1) * result"
        }
      , { signature: "factorialPara :: Nat -> Int\nfactorialPara = para algebra"
        , annotation: "cata only gives you the result. para gives you the result AND the original — decide based on structure, act on results."
        , highlight: "factorialPara"
        }
      ]
  , punchline: "Para is cata with memory. The original subtree lets you make decisions that cata can't — like checking structure while using pre-computed results."
  }

-- =============================================================================
-- APO: Insert into sorted list
-- =============================================================================

apoPage :: SubstitutionPage
apoPage =
  { morphism: "Apomorphism"
  , tagline: "Unfolds with the power of early exit"
  , general: "apo :: Functor f => (a -> f (Either (Fix f) a)) -> a -> Fix f"
  , usageCode: "-- Insert into sorted list, reusing the tail\ninsert :: Int -> List Int -> List Int\ninsert n = apo $ \\xs -> case xs of\n  x:rest | n > x -> ConsF x (Right rest)  -- keep going\n  _              -> ConsF n (Left xs)     -- done! reuse xs"
  , example: "Inserting 5 into [2, 4, 7, 9] to get [2, 4, 5, 7, 9]"
  , substitutions: "f = ListF Int, a = ListR Int"
  , steps:
      [ { signature: "apo :: Functor f => (a -> f (Either (Fix f) a)) -> a -> Fix f"
        , annotation: "Like ana, but the coalgebra can return Either: Left to STOP, Right to CONTINUE."
        , highlight: "Either (Fix f) a"
        }
      , { signature: "apo :: (a -> ListF Int (Either (ListR Int) a)) -> a -> ListR Int"
        , annotation: "Substitute f = ListF Int. Building a list, with early exit."
        , highlight: "ListF Int"
        }
      , { signature: "apo :: (ListR Int -> ListF Int (Either (ListR Int) (ListR Int))) -> ListR Int -> ListR Int"
        , annotation: "Substitute a = ListR Int. The seed is an existing sorted list."
        , highlight: "ListR Int"
        }
      , { signature:
            """-- Either (ListR Int) (ListR Int) means:
--   Left existingList  -> STOP: splice this list in as-is
--   Right seedList     -> CONTINUE: keep unfolding

-- Inserting 5 into [2, 4, 7, 9]:
--   See 2: 5 > 2, emit 2, Right [4,7,9]  (keep going)
--   See 4: 5 > 4, emit 4, Right [7,9]    (keep going)
--   See 7: 5 <= 7, emit 5, Left [7,9]    (STOP! reuse tail)"""
        , annotation: "Left means 'I'm done — use this subtree verbatim.' No more unfolding."
        , highlight: "Left [7,9]"
        }
      , { signature:
            """coalgebra :: ListR Int -> ListF Int (Either (ListR Int) (ListR Int))
coalgebra (Fix NilF)          = ConsF x (Left nil)
coalgebra t@(Fix (ConsF h rest))
  | x <= h    = ConsF x (Left t)      -- insert here, reuse rest
  | otherwise = ConsF h (Right rest)   -- keep searching"""
        , annotation: "Left t reuses the entire remaining list — no copying needed."
        , highlight: "Left t"
        }
      , { signature: "insertSorted :: Int -> ListR Int -> ListR Int\ninsertSorted x = apo coalgebra"
        , annotation: "ana must unfold everything. apo can quit early and reuse existing structure."
        , highlight: "insertSorted"
        }
      ]
  , punchline: "Apo is ana with an escape hatch. Left means 'stop here and reuse what exists' — essential for efficiency when you only need to change part of a structure."
  }

-- =============================================================================
-- HISTO: Fibonacci with full history
-- =============================================================================

histoPage :: SubstitutionPage
histoPage =
  { morphism: "Histomorphism"
  , tagline: "Folds with full history at each step"
  , general: "histo :: Functor f => (f (Cofree f a) -> a) -> Fix f -> a"
  , usageCode: "-- Fibonacci with full history\nfib :: Nat -> Int\nfib = histo $ case _ of\n  ZeroF -> 0\n  SuccF (Cofree _ ZeroF) -> 1\n  SuccF (Cofree a (SuccF (Cofree b _))) -> a + b"
  , example: "Fibonacci: fib(5) needs fib(4) AND fib(3)"
  , substitutions: "f = NatF, a = Int"
  , steps:
      [ { signature: "histo :: Functor f => (f (Cofree f a) -> a) -> Fix f -> a"
        , annotation: "Like cata, but the algebra receives Cofree: a chain of ALL previous results."
        , highlight: "Cofree f a"
        }
      , { signature: "histo :: (NatF (Cofree NatF a) -> a) -> Fix NatF -> a"
        , annotation: "Substitute f = NatF. Folding natural numbers with history."
        , highlight: "NatF"
        }
      , { signature: "histo :: (NatF (Cofree NatF Int) -> Int) -> Nat -> Int"
        , annotation: "Substitute a = Int, Fix NatF = Nat."
        , highlight: "Cofree NatF Int"
        }
      , { signature:
            """-- Cofree NatF Int is a chain of annotated natural numbers:
--
-- For fib(5), the algebra at n=5 sees:
--   SuccF (Cofree 5        -- fib(4) = 5  <- extract gives this
--           (SuccF (Cofree 3        -- fib(3) = 3  <- one level deeper
--                   (SuccF (Cofree 2  -- fib(2) = 2
--                           (...))))))
--
-- extract cofree   = fib(n-1)     -- immediate child
-- unwrap  cofree   = the tail     -- dig deeper for fib(n-2)"""
        , annotation: "Cofree is a value (the result) paired with structure (more results). You can look arbitrarily deep."
        , highlight: "extract"
        }
      , { signature:
            """algebra :: NatF (Cofree NatF Int) -> Int
algebra ZeroF = 0
algebra (SuccF cofree) = case unwrap cofree of
  ZeroF        -> 1
  SuccF prev   -> extract cofree + extract prev
                -- fib(n-1)      + fib(n-2)"""
        , annotation: "extract cofree is fib(n-1). Peel one more layer with unwrap to reach fib(n-2)."
        , highlight: "extract cofree + extract prev"
        }
      , { signature: "fibHisto :: Nat -> Int\nfibHisto = histo algebra"
        , annotation: "cata only sees children's results. histo sees the entire computation history — dynamic programming for free."
        , highlight: "fibHisto"
        }
      ]
  , punchline: "Histo is cata with a time machine. The Cofree comonad remembers every result computed so far — no memoization table needed."
  }

-- =============================================================================
-- FUTU: Generate pairs (1,1,2,2,3,3,...)
-- =============================================================================

futuPage :: SubstitutionPage
futuPage =
  { morphism: "Futumorphism"
  , tagline: "Unfolds multiple layers at once"
  , general: "futu :: Functor f => (a -> f (Free f a)) -> a -> Fix f"
  , usageCode: "-- Generate pairs: 1,1,2,2,3,3...\npairs :: Int -> List Int\npairs = futu $ \\n ->\n  if n <= 0 then NilF\n  else ConsF n           -- first n\n         (Free (ConsF n  -- second n\n           (Pure (n+1))))  -- then recurse with n+1"
  , example: "Generating [1,1,2,2,3,3,...] — two elements per step"
  , substitutions: "f = ListF Int, a = Int"
  , steps:
      [ { signature: "futu :: Functor f => (a -> f (Free f a)) -> a -> Fix f"
        , annotation: "Like ana, but the coalgebra returns Free: it can emit MULTIPLE layers before recursing."
        , highlight: "Free f a"
        }
      , { signature: "futu :: (a -> ListF Int (Free (ListF Int) a)) -> a -> Fix (ListF Int)"
        , annotation: "Substitute f = ListF Int. Building a list, multiple cells at a time."
        , highlight: "ListF Int"
        }
      , { signature: "futu :: (Int -> ListF Int (Free (ListF Int) Int)) -> Int -> ListR Int"
        , annotation: "Substitute a = Int, Fix (ListF Int) = ListR Int."
        , highlight: "Free (ListF Int) Int"
        }
      , { signature:
            """-- Free (ListF Int) Int means:
--   Pure n                    -> seed for more unfolding (like ana's Right)
--   Roll (ConsF x next)      -> emit a layer NOW without recursing
--
-- One coalgebra call can emit multiple list cells:
--   ConsF 3                        -- first layer (normal)
--     (Roll (ConsF 3               -- second layer (emitted directly!)
--             (Pure 4)))           -- THEN recurse with seed 4"""
        , annotation: "Roll embeds extra structure inline. Pure hands off a seed for the next coalgebra call."
        , highlight: "Roll"
        }
      , { signature:
            """coalgebra :: Int -> ListF Int (Free (ListF Int) Int)
coalgebra n
  | n <= 0    = NilF
  | otherwise = ConsF n (Roll (ConsF n (Pure (n + 1))))
  --                 ^1st n    ^2nd n   ^then continue with n+1"""
        , annotation: "Each call emits n twice, then seeds the next step with n+1."
        , highlight: "ConsF n (Roll (ConsF n (Pure (n + 1))))"
        }
      , { signature: "pairs :: Int -> ListR Int\npairs = futu coalgebra"
        , annotation: "ana emits one layer per step. futu emits as many as it wants — the dual of histo's ability to SEE multiple layers."
        , highlight: "pairs"
        }
      ]
  , punchline: "Futu is ana with foresight. Where histo looks back at multiple past results, futu looks forward and emits multiple future layers."
  }

-- =============================================================================
-- ZYGO: Two folds working together
-- =============================================================================

zygoPage :: SubstitutionPage
zygoPage =
  { morphism: "Zygomorphism"
  , tagline: "Two folds working together"
  , general: "zygo :: Functor f => (f b -> b) -> (f (Tuple b a) -> a) -> Fix f -> a"
  , usageCode: "-- Check palindrome using length as helper\nisPalindrome :: Eq a => List a -> Bool\nisPalindrome = zygo len check\n  where\n  len NilF = 0\n  len (ConsF _ n) = n + 1\n  check NilF = True\n  check (ConsF x (Tuple len (rest, ok))) =\n    ok && (len <= 1 || x == last rest)"
  , example: "Checking if an expression is 'simple' while evaluating it"
  , substitutions: "f = ExprF, a = Int, b = Boolean"
  , steps:
      [ { signature: "zygo :: Functor f => (f b -> b) -> (f (Tuple b a) -> a) -> Fix f -> a"
        , annotation: "Two algebras running in parallel: a helper (f b -> b) and a main (f (Tuple b a) -> a)."
        , highlight: "(f b -> b) -> (f (Tuple b a) -> a)"
        }
      , { signature: "zygo :: (ExprF b -> b) -> (ExprF (Tuple b a) -> a) -> Expr -> a"
        , annotation: "Substitute f = ExprF, Fix ExprF = Expr."
        , highlight: "ExprF"
        }
      , { signature: "zygo :: (ExprF Boolean -> Boolean) -> (ExprF (Tuple Boolean Int) -> Int) -> Expr -> Int"
        , annotation: "Substitute b = Boolean (helper tracks simplicity), a = Int (main computes value)."
        , highlight: "Tuple Boolean Int"
        }
      , { signature:
            """-- At each node, both algebras run. The main algebra sees:
--   Tuple Boolean Int = (is this subtree simple?, what does it evaluate to?)

-- For (2 + 3) * 5:
--   Leaf 2:  helper=True,  main=2
--   Leaf 3:  helper=True,  main=3
--   2 + 3:   helper=False, main=5   (additions aren't 'simple')
--   Leaf 5:  helper=True,  main=5
--   * node:  helper=False, main=25  (can see that left child wasn't simple)"""
        , annotation: "The helper's Boolean result is available at each step of the main fold."
        , highlight: "helper=False"
        }
      , { signature:
            """isSimple :: ExprF Boolean -> Boolean
isSimple (LitF _)   = true
isSimple (MulF a b) = a && b    -- simple only if both children are
isSimple _          = false      -- additions/subtractions aren't simple

evalWithSimplicity :: ExprF (Tuple Boolean Int) -> Int
evalWithSimplicity (LitF n)              = n
evalWithSimplicity (MulF (Tuple _ x) (Tuple _ y)) = x * y
evalWithSimplicity (AddF (Tuple sL x) (Tuple sR y))
  | sL && sR  = x + y           -- both simple: just add
  | otherwise  = (x + y) * 2    -- penalty for complexity!"""
        , annotation: "The helper fold informs the main fold — like a shadow computation running alongside."
        , highlight: "sL && sR"
        }
      , { signature: "smartEval :: Expr -> Int\nsmartEval = zygo isSimple evalWithSimplicity"
        , annotation: "Without zygo you'd need two passes (one for simplicity, one for eval) or thread state manually."
        , highlight: "smartEval"
        }
      ]
  , punchline: "Zygo is cata with a sidekick. The helper fold computes auxiliary information that the main fold can use at every step — two folds for the price of one traversal."
  }

-- =============================================================================
-- All pages
-- =============================================================================

allPages :: Array SubstitutionPage
allPages = [ cataPage, anaPage, hyloPage, paraPage, apoPage, histoPage, futuPage, zygoPage ]
