{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Morloc.CodeGenerator.DimContract
Description : The dimension relations a command's input must meet (DIM-3)
Copyright   : (c) Zebulun Arendsee, 2016-2026
License     : Apache-2.0
Maintainer  : z@morloc.io

A command's input is outside data, so every relation its signature states
between the lengths and label values of its arguments is checked when the
command is called (DIM-3, the data level): a Nat two arguments share must
be the same length in both, and every Nat position of the signature must
be non-negative (KIND-4) at the values the input gives. The nexus reads
the relations from the command's manifest entry as a @dims@ constraint.

A Nat is bound where it is a Vector's length (DIM-8), found by following
an argument's type through lists, tuples, records, `data` types, optionals
and aliases,
or where a label binds it to an argument's value.

A record, newtype or `data` type that omits a Nat has one of its own in each
value (DIM-12), so its relations form a contract that each such value meets.
-}
module Morloc.CodeGenerator.DimContract
  ( dimConstraints
  , uncoveredCondition
  ) where

import Morloc.Data.Zip (indexed, zipExact)
import qualified Data.List as List
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Morloc.BaseTypes as MBT
import Morloc.CodeGenerator.DimFit (Relation (..), checkable, increasing, relationVars)
import Morloc.CodeGenerator.Namespace
import qualified Morloc.Data.GMap as GMap
import Morloc.Data.Doc (pretty, render, squotes, (<+>))
import Morloc.Data.Json (jsonArr, jsonInt, jsonObj, jsonStr)
import qualified Morloc.Data.Text as MT
import qualified Morloc.Monad as MM
import qualified Morloc.TypeEval as TE
import Morloc.Typecheck.Internal (apply, dischargeConstraints, emptyGamma, explainCondition, natPositionsIn, rowConditions, rowOperatorScope, typeUChildren, typeUToNatExpr, unqualify)
import qualified Morloc.Typecheck.NatDecide as ND
import qualified Morloc.Typecheck.NatSolver as NS

-- | Why no constraint can be written: a state the earlier passes rule out,
-- or a program whose dimensions cannot be checked.
data Problem = Bug Text | Refuse Text

-- | One step from a value toward the value a binding reads. A step into a
-- constructor's arguments, as a tuple, holds its position and how many
-- constructors the type has.
data Step = Each | Field Int | Some | Arm Int Int
  deriving (Eq)

-- | Where a Nat is read: the argument, the path into it, and whether it is
-- that value's length or its integer value. A length that is an expression
-- binds a variable named for it, which must equal the expression.
data Binding = Binding
  { bindVar :: TVar
  , bindArg :: Int
  , bindPath :: [Step]
  , bindValue :: Bool
  , bindEq :: Maybe NS.NatExpr
  , bindHeader :: Maybe (Text, Int)
  -- ^ For a newtype header's value: what it is, and how many trailing
  -- steps of the path lie inside the header
  }

-- | What checking a type's values needs.
data Need
  = Reads Binding
  | -- | Each value the path reaches in the argument meets a contract of its
    -- own, given as the members of its JSON object.
    Occurs Int [Step] [(Text, Text)]
  | -- | A type that omits a Nat, met again inside itself.
    Again TypeU

-- | The @dims@ constraint of the command exported as the term at @i@, if
-- its signature relates the lengths or label values of its arguments.
dimConstraints :: Int -> MorlocMonad [Text]
dimConstraints i = do
  scope <- MM.gets stateGeneralTypedefs
  headers <- MM.gets stateNewtypeHeaders
  name <- MM.metaName i
  (et, _) <- commandType i
  case contract scope headers (maybe "" unEVar name) et of
    Right cs -> return cs
    Left (Bug e) -> MM.throwCompilerBug (pretty e)
    Left (Refuse e) -> MM.throwSourcedError i ("In" <+> squotes (pretty (maybe "" unEVar name)) <> ":" <+> pretty e)

-- | A condition on names that the signature of the export at @i@ states and
-- no check at a command's start covers (TAB-7).
uncoveredCondition :: Int -> MorlocMonad (Maybe MDoc)
uncoveredCondition i = do
  scope <- MM.gets stateGeneralTypedefs
  (_, conditions) <- commandType i
  case dischargeConstraints scope emptyGamma {gammaConstraints = map ((,) i) conditions} of
    Left (_, e) -> MM.throwSourcedError i (pretty e)
    Right cs -> return (explainCondition . snd <$> listToMaybe cs)

-- | The type of an export with its labels, and the conditions on names it
-- states. An export without a signature is held to the type inferred for it.
commandType :: Int -> MorlocMonad ((TypeU, Map.Map TVar Int), [Constraint])
commandType i = do
  sgmap <- MM.gets stateSignatures
  scope <- MM.gets stateGeneralTypedefs
  inferred <- MM.gets (Map.lookup i . stateExportTypes)
  case GMap.lookup i sgmap of
    GMapJust (Monomorphic (TermTypes (Just et) _ _)) -> return ((etype et, enatLabels et), stated et)
    GMapJust (Polymorphic _ _ et) -> return ((etype et, enatLabels et), stated et)
    _ -> case inferred of
      Just t -> return ((t, Map.empty), rowConditions (rowOperatorScope scope) t)
      Nothing -> do
        name <- MM.metaName i
        MM.throwCompilerBug $
          "command" <+> pretty (maybe "" unEVar name) <+> "has neither a signature nor an inferred type"

-- | The conditions on names a signature states.
stated :: EType -> [Constraint]
stated et = filter (\c -> case c of Constraint _ _ -> False; _ -> True) (Set.toList (econs et))

contract :: Scope -> Headers -> Text -> (TypeU, Map.Map TVar Int) -> Either Problem [Text]
contract scope headers name (et, labels) = do
  needs <- concat <$> mapM needsOf (indexed args)
  own <- contractOver scope name Nothing t labels [b | Reads b <- needs]
  return $ case (own, [occurrence k path c | Occurs k path c <- needs]) of
    (Nothing, []) -> []
    (c, each) ->
      [ jsonObj
          [ ("type", jsonStr "dims")
          , ("value", jsonObj (fromMaybe none c <> [("each", jsonArr each) | not (null each)]))
          ]
      ]
  where
    none = [("vars", jsonArr []), ("bind", jsonArr []), ("conds", jsonArr []), ("name", jsonStr name)]
    occurrence k path c =
      jsonObj (c <> [("arg", jsonInt k), ("path", jsonArr (map (jsonStr . stepText) path))])
    t = snd (unqualify et)
    args = fst (uncurryU t)
    labelArgs = Map.fromList [(k, v) | (v, k) <- Map.toList labels]
    needsOf (k, a) = case Map.lookup k labelArgs of
      Just v | intLabel a -> return [Reads (Binding v k [] True Nothing Nothing)]
      _ -> lengths scope headers name k [] a
    -- A label of an integer argument binds a Nat or an Int; any other
    -- binds a value no Nat position holds.
    intLabel = integral Set.empty
    integral seen a = case a of
      VarU v | v `elem` [MBT.int, MBT.i8, MBT.i16, MBT.i32, MBT.i64, MBT.uint, MBT.u8, MBT.u16, MBT.u32, MBT.u64] -> True
      _ -> case TE.evaluateStep scope a of
        Just a' | a' /= a, Set.notMember a' seen -> integral (Set.insert a' seen) a'
        _ -> False

-- | The members of the contract over the bindings of a type's values, if
-- they are related. Where only some of the type's variables are the
-- contract's own, a condition on none of them is left to another.
contractOver :: Scope -> Text -> Maybe (Set.Set TVar) -> TypeU -> Map.Map TVar Int -> [Binding] -> Either Problem (Maybe [(Text, Text)])
contractOver scope name own t labels binds
  | null conds && null eqs && null multiples && null roots && not (any shared vars) = return Nothing
  | (r : _) <- unfit =
      Left . Refuse $
        MT.intercalate " and " (List.nub (map relationText r))
          <> " cannot be checked when the input gives no value of "
          <> MT.intercalate " or " (List.nub [display v | v <- Set.toList (Set.unions (map relationVars r)), v `notElem` constant, not (unnamed v)])
          <> " (an empty list, an absent optional or another constructor)"
  | otherwise = do
      bindJs <- mapM bindJson binds
      condJs <- sequence (map rootJson roots <> map condJson conds <> map eqJson eqs <> map multipleJson multiples)
      return . Just $
        [ ("vars", jsonArr [jsonStr (display v) | v <- allVars])
        , ("bind", jsonArr bindJs)
        , ("conds", jsonArr condJs)
        , ("name", jsonStr name)
        ]
  where
    vars = List.nub (map bindVar binds)
    -- A length or header that is an expression with a variable no slot
    -- binds gives that expression a value, so it stands for the expression
    -- wherever the expression occurs.
    known =
      List.nub
        [ (e, NS.NatVar v)
        | Binding v _ _ _ (Just e) _ <- binds
        , not (NS.isGround e)
        , not (all (`elem` vars) (NS.freeNatVars e))
        ]
    -- A variable an expression alone determines is solved from the first
    -- such expression: `v + c`, `c - v`, `v - c` and `c * v` (which also
    -- needs a multiple of `c`) directly, and any other of `+` and `*` in
    -- that variable by the checker's search, since such an expression
    -- never decreases as the variable grows. Any other expression in the
    -- variable is then checked as an equation.
    -- Each solution can leave another expression with one variable to
    -- solve, so they are taken one at a time until none is left.
    chosen = choose vars known
    choose given pending =
      case [ (v, w, e, inv)
           | (e, x@(NS.NatVar w)) <- pending
           , [v] <- [filter (`notElem` given) (Set.toList (NS.freeNatVars e))]
           , let inv = invert v e x
           , isJust inv || monotone e
           ] of
        [] -> []
        (c@(v, w, _, _) : _) -> c : choose (v : given) [k | k@(_, x) <- pending, x /= NS.NatVar w]
    solved = [(v, x') | (v, _, _, Just (x', _)) <- chosen]
    -- The variables of the expressions a variable was solved from: their
    -- equations hold by construction.
    solving = [w | (_, w, _, _) <- chosen]
    roots = [(w, v, e) | (v, w, e, Nothing) <- chosen]
    monotone e = case e of
      NS.NatAdd a b -> monotone a && monotone b
      NS.NatMul a b -> monotone a && monotone b
      NS.NatLit c -> c >= 0
      NS.NatVar _ -> True
      _ -> False
    given = vars <> List.nub [v | (_, v, _) <- roots]
    allVars = given <> List.nub (concatMap (filter (`notElem` given) . Set.toList . relationVars) loose)
    multiples = [(w, c, e) | (_, w, e, Just (_, Just c)) <- chosen]
    -- `e = x` solved for `v`, its one variable no slot binds, when `e` is
    -- linear in `v`; a division by a number needs `x` a multiple of it.
    invert v e x = case e of
      NS.NatVar u | u == v -> Just (x, Nothing)
      NS.NatAdd a b
        | has a && not (has b) -> fst' (invert v a (NS.NatSub x b))
        | has b && not (has a) -> fst' (invert v b (NS.NatSub x a))
      NS.NatSub a b
        | has a && not (has b) -> fst' (invert v a (NS.NatAdd x b))
        | has b && not (has a) -> fst' (invert v b (NS.NatSub a x))
      NS.NatMul (NS.NatLit c) a | c > 0, NS.NatVar u <- a, u == v -> Just (NS.NatDiv x (NS.NatLit c), Just c)
      NS.NatMul a (NS.NatLit c) | c > 0, NS.NatVar u <- a, u == v -> Just (NS.NatDiv x (NS.NatLit c), Just c)
      _ -> Nothing
      where
        has y = Set.member v (NS.freeNatVars y)
        -- A multiple is checked only of a length or header itself.
        fst' r = case r of
          Just (y, Nothing) -> Just (y, Nothing)
          _ -> Nothing
    sub = subExcept Nothing
    -- The substitution for the binding of `self`, which its own
    -- expression does not stand for.
    subExcept self e = case lookup e [k | k@(_, x) <- known, Just x /= self] of
      Just x -> x
      Nothing -> case e of
        NS.NatVar v | Just x <- lookup v solved -> subExcept self x
        NS.NatAdd a b -> NS.NatAdd (subExcept self a) (subExcept self b)
        NS.NatSub a b -> NS.NatSub (subExcept self a) (subExcept self b)
        NS.NatMul a b -> NS.NatMul (subExcept self a) (subExcept self b)
        NS.NatDiv a b -> NS.NatDiv (subExcept self a) (subExcept self b)
        _ -> e
    eqs = [(v, e) | EqualTo v e <- held (map (uncurry EqualTo) allEqs)]
    allEqs =
      List.nub
        [ (v, e')
        | b <- binds
        , Just e <- [bindEq b]
        , let v = bindVar b
        , v `notElem` solving
        , let e' = subExcept (Just (NS.NatVar v)) e
        , e' /= NS.NatVar v
        ]
    -- A header value is a Nat, which is never negative (KIND-4).
    headerNats =
      List.nub
        [ NS.NatVar v
        | Binding v _ _ True eq (Just _) <- binds
        , maybe True (not . NS.isGround) eq
        , Map.notMember v labels
        ]
    index v = case List.elemIndex v allVars of
      Just j -> Right j
      Nothing -> Left . Bug $ "the dimension constraint of `" <> name <> "` refers to `" <> display v <> "`, which no argument binds"
    shared v = length [() | b <- binds, bindVar b == v] > 1
    -- The relations over what the arguments give, and those of the others
    -- that can be checked for some value of the variables no slot binds.
    held rs = [r | r <- rs, bound r || r `elem` loose]
    bound r = all (`elem` given) (relationVars r)
    loose =
      concat
        [ g
        | g <- groups [r | r <- map NonNegative allConds <> map (uncurry EqualTo) allEqs, not (bound r)]
        , not (any signed g)
        , checkable (Set.difference (Set.unions (map relationVars g)) (Set.fromList given)) g
        ]
    signed r = case r of
      NonNegative e -> any (`notElem` given) (NS.intVars e)
      EqualTo _ e -> any (`notElem` given) (NS.intVars e)
      MultipleOf _ _ -> False
    never = Set.difference (Set.unions (map relationVars loose)) (Set.fromList given)
    -- Relations grouped so that no two groups share a variable that may
    -- lack a value.
    groups [] = []
    groups (r : rs) = let (g, rest) = grow [r] rs in g : groups rest
    grow g rs =
      let names = Set.difference (Set.unions (map relationVars g)) (Set.fromList constant)
       in case List.partition (not . Set.disjoint names . relationVars) rs of
            ([], rest) -> (g, rest)
            (more, rest) -> grow (g <> more) rest
    constant = [v | v <- vars, null (slotsOf v)]
    -- What the runtime must decide where a variable lacks a value. That a
    -- variable is itself a natural always holds there.
    relations =
      [EqualTo w (subExcept (Just (NS.NatVar w)) e) | (w, _, e) <- roots]
        <> [NonNegative e | e <- conds, not (isVar e)]
        <> map (uncurry EqualTo) eqs
        <> [MultipleOf w (fromIntegral c) | (w, c, _) <- multiples]
    isVar e = case e of
      NS.NatVar _ -> True
      NS.IntVar _ -> True
      _ -> False
    unfit =
      [ g
      | g0 <- groups relations
      , let lacking = [o | o <- optional, not (Set.disjoint o (Set.unions (map relationVars g0)))]
      , g <- if length lacking > 8 then [g0] else concatMap (undecided g0) (filter (not . someGiven . Set.unions) (drop 1 (List.subsequences lacking)))
      ]
    undecided g0 lacking =
      let absent = unfound (Set.unions lacking)
          -- A variable whose equation does not depend on it is left open.
          vacuous = [EqualTo w (subExcept (Just (NS.NatVar w)) e) | (w, v, e) <- roots, Set.singleton v `elem` lacking]
       in [ g
          | g <- groups [r | r <- g0, not (Set.disjoint absent (relationVars r)), r `notElem` vacuous]
          , not (checkable absent g)
          ]
    -- The sets of variables that may lack a value, each set at once: those
    -- read only under lists and optionals, together where they are read
    -- under the same ones, and each one searched for in an equation that a
    -- factor 0 can make independent of it. Those that no slot binds always
    -- lack one, as does one searched for in an equation that is not known.
    optional =
      Map.elems (Map.fromListWith Set.union [(ks, Set.singleton v) | v <- vars, ks@(_ : _) <- [slotsOf v]])
        <> [Set.singleton v | (_, v, e) <- roots, not (increasing v e)]
    unfound vs = foldl (\acc (w, v, e) -> if any (`Set.member` acc) (w : List.delete v (Set.toList (NS.freeNatVars e))) then Set.insert v acc else acc) (Set.union never vs) roots
    slotsOf v
      | someGiven (Set.singleton v) = []
      | otherwise =
          List.sort . List.nub $
            [ (bindArg b, map stepText (reverse (dropWhile (not . mayLack) (reverse (bindPath b)))))
            | b <- binds
            , bindVar b == v
            ]
    -- Whether every input gives a value to one of the variables at least.
    someGiven vs = any always (Map.fromListWith (<>) [(bindArg b, [bindPath b]) | b <- binds, Set.member (bindVar b) vs])
    -- Whether every value reaches the end of one of the paths at least.
    always paths = any null paths || any reached (List.nub [step | (step : _) <- paths])
      where
        under step = [rest | (step' : rest) <- paths, step' == step]
        reached step = case step of
          Field _ -> always (under step)
          Arm _ n -> all (\i -> always (under (Arm i n))) [0 .. n - 1]
          _ -> False
    mayLack step = case step of
      Field _ -> False
      Arm _ n -> n > 1
      _ -> True
    -- The variable of a length whose type is an expression has no name in
    -- the signature.
    unnamed v = "#" `MT.isPrefixOf` display v
    relationText r = case r of
      NonNegative e -> "`" <> natText e <> " >= 0`"
      EqualTo v e | unnamed v -> "a length of `" <> natText e <> "`"
      EqualTo v e -> "`" <> natText (NS.NatVar v) <> " = " <> natText e <> "`"
      MultipleOf v c -> "`" <> natText (NS.NatVar v) <> "` a multiple of " <> MT.show' c
    -- Each Nat position that is not non-negative for every value, after the
    -- conditions of each division written in one. A quotient that those
    -- conditions make a natural needs none of its own.
    conds = [e | NonNegative e <- held (map NonNegative allConds)] <> headerNats <> map snd solvedThrough
    allConds =
      List.nub
        [ e
        | p <- natPositionsIn scope t
        , Just e0 <- [typeUToNatExpr p]
        , maybe True (not . Set.disjoint (NS.freeNatVars e0)) own
        , let sides = ND.sideConditions (ND.NatGe e0 (NS.NatLit 0))
        , e <- map sub ([if b == NS.NatLit 0 then a else NS.NatSub a b | ND.NatGe a b <- sides] <> [e0 | null sides || not (follows sides e0)])
        , not (NS.isGround e)
        , not (NS.nonNegativeEverywhere e)
        ]
    follows sides e = case ND.decideAssuming (NS.freeNatVars e) sides [ND.NatGe e (NS.NatLit 0)] of
      ND.Holds _ -> True
      _ -> False
    -- Each solution in the input's own variables, through the solutions
    -- taken before it.
    solvedThrough = [(v, sub x) | (v, x) <- solved]
    bindJson b = do
      j <- index (bindVar b)
      return . jsonObj $
        [ ("var", jsonInt j)
        , ("arg", jsonInt (bindArg b))
        , ("path", jsonArr (map (jsonStr . stepText) (bindPath b)))
        , ("of", jsonStr (if bindValue b then "value" else "length"))
        ]
          <> [ ("header", jsonObj [("desc", jsonStr d), ("depth", jsonInt n)])
             | Just (d, n) <- [bindHeader b]
             ]
    eqJson (v, e) = do
      j <- index v
      ex <- postfix e
      return $ jsonObj
        [ ("len", jsonInt j)
        , ("expr", jsonArr (map jsonStr ex))
        , ("text", jsonStr (natText e))
        ]
    rootJson (w, v, e) = do
      jw <- index w
      jv <- index v
      ex <- postfix (subExcept (Just (NS.NatVar w)) e)
      return $ jsonObj
        [ ("len", jsonInt jw)
        , ("root", jsonInt jv)
        , ("expr", jsonArr (map jsonStr ex))
        , ("text", jsonStr (natText e))
        ]
    multipleJson (w, c, e) = do
      jw <- index w
      return $ jsonObj
        [ ("len", jsonInt jw)
        , ("multiple", jsonInt (fromIntegral c))
        , ("expr", jsonArr [])
        , ("text", jsonStr (natText e))
        ]
    condJson e = do
      ex <- postfix e
      return $ jsonObj
        [ ("expr", jsonArr (map jsonStr ex))
        , ("text", jsonStr (maybe (natText e) display (lookup e [(x, v) | (v, x) <- solvedThrough])))
        ]
    postfix :: NS.NatExpr -> Either Problem [Text]
    postfix e = case e of
      NS.NatLit n -> return [MT.show' n]
      NS.NatVar v -> (\j -> ["v" <> MT.show' j]) <$> index v
      NS.IntVar v -> (\j -> ["v" <> MT.show' j]) <$> index v
      NS.NatAdd x y -> op "+" x y
      NS.NatSub x y -> op "-" x y
      NS.NatMul x y -> op "*" x y
      NS.NatDiv x y -> op "/" x y
    op o x y = (\px py -> px <> py <> [o]) <$> postfix x <*> postfix y

-- | A variable as the signature writes it. One that stands for an
-- expression is named for it.
display :: TVar -> Text
display (TV v) = MT.takeWhile (/= '@') v

-- | A Nat expression as a user would write it: the terms of a sum with a
-- positive coefficient first, then those subtracted, then the constant;
-- with no positive term, the constant comes first.
natText :: NS.NatExpr -> Text
natText e0 = case vars' <> (if null vars' then lit <> negs else negs <> lit) of
  [] -> "0"
  ((s, x) : rest) -> (if s then x else "-" <> x) <> mconcat [(if s' then " + " else " - ") <> y | (s', y) <- rest]
  where
    ts = flat True e0
    vars' = [(True, atom x) | (True, x) <- ts, not (isLit x)]
    negs = [(False, atom x) | (False, x) <- ts, not (isLit x)]
    c = sum [if s then n else negate n | (s, NS.NatLit n) <- ts]
    lit = [(c >= 0, MT.show' (abs c)) | c /= 0]
    isLit (NS.NatLit _) = True
    isLit _ = False
    flat s e = case e of
      NS.NatAdd a b -> flat s a <> flat s b
      NS.NatSub a b -> flat s a <> flat (not s) b
      NS.NatMul (NS.NatLit (-1)) x -> flat (not s) x
      NS.NatMul x (NS.NatLit (-1)) -> flat (not s) x
      NS.NatMul (NS.NatLit k) x | k < 0 -> [(not s, NS.NatMul (NS.NatLit (negate k)) x)]
      NS.NatLit k | k < 0 -> [(not s, NS.NatLit (negate k))]
      _ -> [(s, e)]
    atom e = case e of
      NS.NatLit n -> MT.show' n
      NS.NatVar v -> named v
      NS.IntVar v -> named v
      NS.NatMul a b -> factor a <> " * " <> factor b
      NS.NatDiv a b -> factor a <> " / " <> factor b
      _ -> natText e
    named v = case MT.uncons (display v) of
      Just ('#', x) -> "(" <> x <> ")"
      _ -> display v
    factor e = case e of
      NS.NatAdd _ _ -> "(" <> natText e <> ")"
      NS.NatSub _ _ -> "(" <> natText e <> ")"
      NS.NatLit n | n < 0 -> "(" <> MT.show' n <> ")"
      _ -> atom e

-- | A newtype's representation at the given arguments, with each header
-- label's description, the tuple fields that reach it and the argument it
-- holds.
representation :: Scope -> Headers -> TypeU -> Maybe ([(Text, [Int], TypeU)], TypeU)
representation scope headers t = case t of
  AppU (VarU v) ts -> at v ts
  VarU v -> at v []
  _ -> Nothing
  where
    at v ts = case Map.lookup v scope of
      Just ((ps, body, _, _, TypedefNewtype) : _)
        | NamU{} <- body -> Nothing
        | params <- [p | Left (p, _) <- ps]
        , length params == length ps
        , Just args <- zipExact params ts ->
            let hs =
                  [ (display l <> " in the " <> unTVar v <> " header", fields, n)
                  | (l, fields) <- Map.findWithDefault [] v headers
                  , Just n <- [lookup l args]
                  ]
             in Just (hs, TE.parsubAll args body)
      _ -> Nothing

-- | The variable a length or value that is an expression binds. One that
-- is a number gets a variable of its own slot, so that two slots holding
-- the same number are not taken to share it.
synthetic :: Int -> [Step] -> NS.NatExpr -> TVar
synthetic k path e
  | NS.isGround e = TV ("#" <> natText e <> "@" <> MT.show' k <> mconcat (map stepText path))
  | otherwise = TV ("#" <> natText e)

stepText :: Step -> Text
stepText Each = "*"
stepText (Field k) = "f" <> MT.show' k
stepText Some = "?"
stepText (Arm k _) = "a" <> MT.show' k

-- | Each newtype's header labels: the parameter and the tuple fields that
-- reach its integer.
type Headers = Map.Map TVar [(TVar, [Int])]

-- | What is met on the way to a type: the recursive type names being
-- unfolded, the abstract instances already walked, the arguments whose need
-- for a check is being decided, and the types that omit a Nat.
data Walk = Walk
  { names :: Set.Set TVar
  , walked :: Set.Set TypeU
  , deciding :: Set.Set TypeU
  , omitting :: Set.Set TypeU
  }

-- | The Vector lengths and header values a value of a type binds, by path
-- from the value. A literal length is left to the decoders; a literal
-- header value is not, since no decoder reads it.
lengths :: Scope -> Headers -> Text -> Int -> [Step] -> TypeU -> Either Problem [Need]
lengths scope headers name = go (Walk Set.empty Set.empty Set.empty Set.empty)
  where
    go st k path t = case t of
      AppU (VarU v) [n, a]
        | v == MBT.vector -> (<>) <$> lengthOf k path n <*> go st k (path <> [Each]) a
      AppU (VarU v) [a]
        | v == MBT.list -> go st k (path <> [Each]) a
      AppU (VarU v) ts
        | v == MBT.tuple (length ts) -> concat <$> sequence [go st k (path <> [Field j]) x | (j, x) <- indexed ts]
      AppU (VarU v) [n, _]
        | MBT.isTableVar v -> rowsOf k path n
      AppU (VarU v) ts
        | Just (locals, t') <- opened v ts ->
            if Set.member t (omitting st)
              then return [Again t]
              else occurrence st {omitting = Set.insert t (omitting st)} k path t (Set.fromList locals) t'
      NamU _ _ _ rs -> concat <$> sequence [go st k (path <> [Field j]) x | (j, (_, x)) <- indexed rs]
      OptionalU a -> go st k (path <> [Some]) a
      _ -> case [v | Just v <- [TE.headName t], recursive v] of
        [v] | Set.member v (names st) -> reenter st v k path t
        named -> unfold st {names = Set.union (names st) (Set.fromList named)} k path t
    -- A record, newtype or `data` type with each Nat it omits named.
    opened v ts = case Map.lookup v scope of
      Just ((ps, _, _, _, kind) : _)
        | kind `elem` [TypedefNewtype, TypedefEnum]
        , Just pairs <- zipExact ps ts
        , locals@(_ : _) <- [local p | (Left (p, _), NatVoidU) <- pairs] ->
            Just (locals, AppU (VarU v) [case x of (Left (p, _), NatVoidU) -> NatVarU (local p); (_, a) -> a | x <- pairs])
      _ -> Nothing
    local (TV p) = TV (p <> "@own")
    -- The needs of a value whose type omits the Nats `locals`: those that
    -- read them are met by each such value alone.
    occurrence st k path t locals t' = do
      inner <- go st k [] t'
      let isOwn b = not (Set.disjoint locals (reads' b))
          own = [b | Reads b <- inner, isOwn b]
          outer = [Reads b {bindPath = path <> bindPath b} | Reads b <- inner, not (isOwn b)]
          within = [Occurs j (path <> p) c | Occurs j p c <- inner]
          others = [Again x | Again x <- inner, x /= t]
          again = or [x == t | Again x <- inner]
      if any (\b -> not (reads' b `Set.isSubsetOf` locals)) own
        then Left . Refuse $
          "the dimensions of " <> render (pretty t) <> " cannot be checked: a length in it depends both on one"
            <> " the type omits and on one it states; state both"
        else do
          c <- contractOver scope name (Just locals) t' Map.empty own
          let checks = [Occurs k path fields | Just fields <- [c]] <> within
          if again && not (null checks && null outer)
            then refuse t
            else return (checks <> outer <> others)
    reads' b = maybe (Set.singleton (bindVar b)) NS.freeNatVars (bindEq b)
    unfold st k path t = case representation scope headers t of
      Just (hs, body) -> (<>) <$> (concat <$> mapM (header k path) hs) <*> go st k path body
      Nothing | Just arms <- constructors t ->
        concat <$> sequence
          [ go st k (path <> [Arm i (length arms), Field j]) x
          | (i, xs) <- indexed arms
          , (j, x) <- indexed xs
          ]
      Nothing -> case TE.evaluateStep scope t of
        Just t' | t' /= t -> go st k path t'
        _ -> return []
    -- The argument types of each constructor of a `data` type.
    constructors t = do
      (v, ts) <- case t of
        AppU (VarU v) ts -> Just (v, ts)
        VarU v -> Just (v, [])
        _ -> Nothing
      arms <- dataCtorsOfName scope v
      ps <- listToMaybe [ps | (ps, _, _, _, TypedefEnum) <- Map.findWithDefault [] v scope]
      return [map (instantiateParams (paramPairs ps ts)) xs | (_, xs) <- arms]
    -- A recursive type met again inside itself repeats at every depth, where
    -- no binding path reaches, so it is accepted only if nothing below this
    -- depth binds anything: then whatever it holds the decoders check. Each
    -- argument is replaced by a stand-in of its kind that holds a check
    -- exactly when the argument does, and the instance is walked as any
    -- other type.
    reenter st v k path t = do
      inst <- abstract st v t
      if Set.member inst (walked st)
        then return []
        else case unfold st {walked = Set.insert inst (walked st)} k path inst of
          Right [] -> return []
          Right _ -> refuse t
          Left (Refuse _) -> refuse t
          Left e -> Left e
    abstract st v t = case (t, Map.findWithDefault [] v scope) of
      (AppU h args, (ps, _, _, _, _) : _)
        | Just kinds <- mapM paramKind ps
        , Just pairs <- zipExact kinds args ->
            AppU h <$> mapM (uncurry (standIn st v)) pairs
      (VarU _, _) -> return t
      _ -> refuse t
    paramKind p = case p of
      Left (_, kind) -> Just kind
      Right _ -> Nothing
    standIn st v kind x = case kind of
      KindType
        | headParam v -> if reaches dimensioned [x] then refuse x else return x
        | otherwise -> (\c -> if c then AppU (VarU MBT.vector) [NatVarU checked, VarU MBT.int] else VarU MBT.int) <$> holds st kind x
      KindNat -> (\c -> if c then NatVarU checked else NatLitU 0) <$> holds st kind x
      KindInt -> (\c -> if c then IntVarU checked else NatLitU 0) <$> holds st kind x
      _ -> if reaches dimensioned [x] || hasSize x then refuse x else return x
    checked = TV "#checked"
    -- Whether a value of the type, or a Nat position holding the argument,
    -- needs a binding.
    --
    -- An argument met again while its own need is being decided adds
    -- nothing: whatever a check below it needs, the first visit reaches
    -- by a shorter path.
    holds st kind x = case kind of
      KindType
        | Set.member x (deciding st) -> return False
        | otherwise -> needs (go (Walk Set.empty Set.empty (Set.insert x (deciding st)) Set.empty) 0 [] x)
      _ -> needs (lengthOf 0 [] x)
    needs r = case r of
      Right [] -> return False
      Right _ -> return True
      Left (Refuse _) -> return True
      Left e -> Left e
    -- Whether a definition of the name applies one of its Type parameters
    -- to arguments, which a stand-in cannot.
    headParam v = or
      [ applied [p | Left (p, _) <- ps] body
      | (ps, body, _, _, _) <- Map.findWithDefault [] v scope
      ]
    applied params x = case x of
      AppU (VarU p) ts -> p `elem` params || any (applied params) ts
      AppU h ts -> any (applied params) (h : ts)
      _ -> any (applied params) (typeUChildren x)
    refuse t = Left . Refuse $
      "the dimensions of " <> render (pretty t) <> " cannot be checked: the type is"
        <> " recursive, so a length or header value inside it lies at no fixed depth"
    dimensioned w = w == MBT.vector || Map.member w headers || MBT.isTableVar w
    -- Whether a type name's definition reaches the name again.
    recursive v = reaches (== v) (bodiesOf v)
    -- Whether a definition reached from these types names a type the test
    -- picks out.
    reaches p xs0 = reach Set.empty xs0
      where
        reach _ [] = False
        reach vis (x : xs) = case x of
          VarU w
            | p w -> True
            | Set.member w vis -> reach vis xs
            | otherwise -> reach (Set.insert w vis) (bodiesOf w <> xs)
          AppU h ts -> reach vis (h : ts <> xs)
          _ -> reach vis (typeUChildren x <> xs)
    bodiesOf w = [b | (_, b, _, _, _) <- Map.findWithDefault [] w scope]
    header k path (desc, fields, n) =
      let at = path <> map Field fields
          h = Just (desc, length fields)
       in case n of
            NatVarU v -> return [Reads (Binding v k at True Nothing h)]
            IntVarU v -> return [Reads (Binding v k at True Nothing h)]
            VoidU _ -> return []
            _ -> do
              e <- natExpr ("the " <> desc) n
              return [Reads (Binding (synthetic k at e) k at True (Just e) h)]
    -- No decoder reads a table's row count, so a literal one is checked
    -- here too.
    -- A Nat position with its aliases and ground sizes reduced. A literal
    -- length that only reduction reveals is checked here too, since the
    -- decoders read the type as written.
    reduced n = unlabel (apply emptyGamma (either (const n) id (TE.evaluateType scope n)))
    unlabel x = case x of
      LabeledU _ y -> unlabel y
      OpU op ys -> OpU op (map unlabel ys)
      _ -> x
    natExpr what n = case typeUToNatExpr (reduced n) of
      Just e -> return e
      Nothing
        | hasSize (reduced n) -> Left . Refuse $
            what <> " is " <> render (pretty n) <> ", which counts the fields of a row"
              <> " that is not known until the command runs; its run-time check cannot read it"
        | otherwise -> Left . Bug $ what <> " holds " <> render (pretty n) <> ", which is not a Nat expression"
    hasSize x = case x of
      SizeU _ -> True
      _ -> any hasSize (typeUChildren x)
    rowsOf k path n = case n of
      NatVarU _ -> lengthOf k path n
      IntVarU _ -> lengthOf k path n
      VoidU _ -> return []
      _ -> do
        e <- natExpr "a row count" n
        return [Reads (Binding (synthetic k path e) k path False (Just e) Nothing)]
    lengthOf k path n = case n of
      NatVarU v -> return [Reads (Binding v k path False Nothing Nothing)]
      IntVarU v -> return [Reads (Binding v k path False Nothing Nothing)]
      VoidU _ -> return []
      _ -> do
        e <- natExpr "a length" n
        return $ if NS.isGround e && reduced n == n
          then []
          else [Reads (Binding (synthetic k path e) k path False (Just e) Nothing)]
