module Apini.Subst where

import           Apini.Ast
import           Apini.FreeVar
import qualified Data.Set      as Set

lfSubstInLfTerm :: LfSubst -> LfContextHat -> LfTerm -> LfTerm
lfSubstInLfTerm ls lch (LTmAbs i ltm)
  | current i `Set.notMember` lfFvInLfSubst ls
  , current i `Set.notMember` lfBVInLfContextHat lch
  = LTmAbs i (lfSubstInLfTerm (LSbSnoc ls (LTmVar i)) (LCHSnoc lch i) ltm)
  | otherwise
  = undefined -- require renaming
lfSubstInLfTerm ls lch (LTmApp ltm0 ltm1) = LTmApp (lfSubstInLfTerm ls lch ltm0) (lfSubstInLfTerm ls lch ltm1)
lfSubstInLfTerm ls lch (LTmVar i)
  | Just m <- lfSubstLookup ls lch i
  = m
  | otherwise
  = LTmVar i
lfSubstInLfTerm _ _ (LTmConst i) = LTmConst i
lfSubstInLfTerm ls lch (LTmUnbox mt ls') = LTmUnbox mt (lfSubstInLfSubst ls lch ls')

lfSubstInLfSubst :: LfSubst -> LfContextHat -> LfSubst -> LfSubst
lfSubstInLfSubst _ _ LSbNil = LSbNil
lfSubstInLfSubst ls0 lch0 (LSbWk lch1) = truncateLfSubst ls0 lch0 lch1
lfSubstInLfSubst ls0 lch (LSbSnoc ls1 ltm) = LSbSnoc (lfSubstInLfSubst ls0 lch ls1) (lfSubstInLfTerm ls0 lch ltm)

truncateLfSubst :: LfSubst -> LfContextHat -> LfContextHat -> LfSubst
truncateLfSubst LSbNil LCHNil LCHNil = LSbNil
truncateLfSubst (LSbWk _) _ lch = LSbWk lch
truncateLfSubst (LSbSnoc ls _) (LCHSnoc lch0 _) lch1@(LCHVar _) = truncateLfSubst ls lch0 lch1
truncateLfSubst (LSbSnoc ls lt) (LCHSnoc lch0 i0) lch1@(LCHSnoc lch1' i1)
  | current i0 == current i1
  = LSbSnoc (truncateLfSubst ls lch0 lch1') lt
  | otherwise
  = truncateLfSubst ls lch0 lch1
truncateLfSubst _ _ _ = error "truncateLfSubst: structure mismatch of lf substitution and lf contexts"

lfSubstLookup :: LfSubst -> LfContextHat -> Identifier -> Maybe LfTerm
lfSubstLookup (LSbWk lch0) lch1 i
  | lcheq
  , current i `Set.member` lfBVInLfContextHat lch1
  = Just (LTmVar i)
  | lcheq
  = Nothing
  | otherwise
  = error "lfSubstLookup: structure mismatch of lf substitution and lf context"
  where
    lcheq = lch0 == lch1
lfSubstLookup (LSbSnoc ls lt) (LCHSnoc lch i0) i1
  | current i0 == current i1
  = Just lt
  | otherwise
  = lfSubstLookup ls lch i1
lfSubstLookup LSbNil LCHNil _ = Nothing
lfSubstLookup _ _ _ = error "lfSubstLookup: structure mismatch of lf substitution and lf context"
