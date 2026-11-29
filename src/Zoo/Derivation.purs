-- | What changed between two steps of a derivation, worked out by comparing
-- | the two signatures as Sigil parses them. Nothing here is typed by hand:
-- | the substitution `f ↦ ExpressionF` is read off the compiled signatures.
module Zoo.Derivation
  ( Change(..)
  , changes
  , tellsMoreThan
  ) where

import Prelude
import Prim hiding (Constraint)

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), contains, split)
import Data.String.Regex (split) as Regex
import Data.String.Regex.Flags (noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)
import Sigil.Types (Constraint, RenderType(..))

data Change
  -- | A type variable was given an instance.
  = Substituted String RenderType
  -- | A type synonym was expanded in place.
  | Expanded String
  -- | A class constraint was discharged by an instance.
  | Discharged String
  -- | The first argument was supplied: the type is what was its result.
  | Supplied RenderType

derive instance Eq Change

-- | The changes that turn the first signature into the second, each once.
changes :: RenderType -> RenderType -> Array Change
changes before after = case body before of
  TArrow argument result | result == body after -> [ Supplied argument ]
  _ -> Array.nubEq (match (body before) (body after) <> discharged)
  where
  discharged =
    (\constraint -> Discharged constraint.className)
      <$> Array.filter (\constraint -> not (Array.elem constraint.className (_.className <$> constraintsOf after))) (constraintsOf before)

-- | Strip the quantifier and the constraints: the shape of the type itself.
body :: RenderType -> RenderType
body = case _ of
  TForall _ inner -> body inner
  TConstrained _ inner -> body inner
  TParens inner -> body inner
  other -> other

constraintsOf :: RenderType -> Array Constraint
constraintsOf = case _ of
  TForall _ inner -> constraintsOf inner
  TConstrained constraints inner -> constraints <> constraintsOf inner
  _ -> []

match :: RenderType -> RenderType -> Array Change
match before after
  | before == after = []
  | otherwise = case before, after of
      TParens inner, _ -> match inner after
      _, TParens inner -> match before inner
      TVar name, instance_ -> [ Substituted name instance_ ]
      TArrow argument result, TArrow argument' result' -> match argument argument' <> match result result'
      TApp function arguments, TApp function' arguments'
        | Array.length arguments == Array.length arguments' ->
            match function function' <> Array.concat (Array.zipWith match arguments arguments')
      TApp (TCon synonym) _, _ -> [ Expanded synonym ]
      _, _ -> case synonymOf before of
        Just synonym -> [ Expanded synonym ]
        Nothing -> []

synonymOf :: RenderType -> Maybe String
synonymOf = case _ of
  TCon name -> Just name
  _ -> Nothing

-- | Does this change say something the step's prose does not? The prose
-- | already says it when every name the change mentions appears in the
-- | prose's `backticked` code.
tellsMoreThan :: String -> Change -> Boolean
tellsMoreThan prose change = case change of
  Expanded _ | says "xpand" -> false
  Discharged _ | says "discharge" -> false
  _ -> not (Array.all (\name -> Array.elem name spoken) (mentioned change))
  where
  says word = contains (Pattern word) prose
  spoken = Array.concatMap words (Array.mapMaybe codeSpan (Array.mapWithIndex (\index part -> { index, part }) (split (Pattern "`") prose)))
  codeSpan { index, part } = if index `mod` 2 == 1 then Just part else Nothing
  words = Array.filter (_ /= "") <<< Regex.split (unsafeRegex "[^A-Za-z0-9_']+" noFlags)

mentioned :: Change -> Array String
mentioned = case _ of
  Substituted variable instance_ -> [ variable ] <> namesIn instance_
  Expanded synonym -> [ synonym ]
  Discharged className -> [ className ]
  Supplied argument -> namesIn argument

-- | The constructors and variables a type mentions.
namesIn :: RenderType -> Array String
namesIn = case _ of
  TVar name -> [ name ]
  TCon name -> [ name ]
  TApp function arguments -> namesIn function <> Array.concatMap namesIn arguments
  TArrow argument result -> namesIn argument <> namesIn result
  TConstrained constraints inner -> (_.className <$> constraints) <> namesIn inner
  TForall _ inner -> namesIn inner
  TRecord fields _ -> Array.concatMap (namesIn <<< _.value) fields
  TRow fields _ -> Array.concatMap (namesIn <<< _.value) fields
  TParens inner -> namesIn inner
  TKinded inner kind -> namesIn inner <> namesIn kind
  TString _ -> []
  TWildcard -> []
  TOperator left operator right -> namesIn left <> [ operator ] <> namesIn right
