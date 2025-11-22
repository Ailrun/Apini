module Apini.FreeVar where

import           Apini.Ast
import           Data.Set  (Set)
import qualified Data.Set  as Set
import           Data.Text (Text)

-- | Bound LF variables in a LF context
lfBVInLfContext :: LfContext -> Set Text
lfBVInLfContext LCxNil = mempty
lfBVInLfContext (LCxVar _) = mempty
lfBVInLfContext (LCxSnoc lc i _) = Set.insert (currentName . lfVarId $ i) (lfBVInLfContext lc)

-- | Bound LF variables in an erased LF context
lfBVInLfContextHat :: LfContextHat -> Set Text
lfBVInLfContextHat LCHNil = mempty
lfBVInLfContextHat (LCHVar _) = mempty
lfBVInLfContextHat (LCHSnoc lc i) = Set.insert (current i) (lfBVInLfContextHat lc)

-- | Free LF variables in a LF term
lfFVInLfTerm :: LfTerm -> Set Text
lfFVInLfTerm (LTmAbs i ltm) = Set.delete (current i) (lfFVInLfTerm ltm)
lfFVInLfTerm (LTmApp ltm0 ltm1) = lfFVInLfTerm ltm0 <> lfFVInLfTerm ltm1
lfFVInLfTerm (LTmVar i) = Set.singleton (current i)
lfFVInLfTerm (LTmConst _) = mempty
lfFVInLfTerm (LTmUnbox mt ls) = lfFvInMetaTerm mt <> lfFvInLfSubst ls

-- | Free LF variables in a LF substitution
lfFvInLfSubst :: LfSubst -> Set Text
lfFvInLfSubst LSbNil = mempty
lfFvInLfSubst (LSbWk _) = mempty
lfFvInLfSubst (LSbSnoc ls ltm) = lfFvInLfSubst ls <> lfFVInLfTerm ltm

-- | Free LF variables in a contextual term
lfFvInCtxTerm :: CtxTerm -> Set Text
lfFvInCtxTerm (CTmGeneral lc ltm) = lfFVInLfTerm ltm Set.\\ lfBVInLfContext lc

-- | Free LF variables in a meta term
lfFvInMetaTerm :: MetaTerm -> Set Text
lfFvInMetaTerm (MTmTyVar _) = mempty
lfFvInMetaTerm (MTmTyBox _) = mempty
lfFvInMetaTerm (MTmTyPi _ mt0 mt1) = lfFvInMetaTerm mt0 <> lfFvInMetaTerm mt1
lfFvInMetaTerm (MTmCxPi _ mt) = lfFvInMetaTerm mt
lfFvInMetaTerm (MTmTmVar _) = mempty
lfFvInMetaTerm (MTmTmBox ctm) = lfFvInCtxTerm ctm
lfFvInMetaTerm (MTmRec mbs _ mts) = mconcat (fmap lfFvInMetaBranch mbs) <> mconcat (fmap lfFvInMetaTerm mts)
lfFvInMetaTerm (MTmAbs _ mt) = lfFvInMetaTerm mt
lfFvInMetaTerm (MTmApp mt0 mt1) = lfFvInMetaTerm mt0 <> lfFvInMetaTerm mt1

-- | Free LF variables in a meta branch
lfFvInMetaBranch :: MetaBranch -> Set Text
lfFvInMetaBranch (MBrGeneral mc mt) = lfFvInMetaContext mc <> lfFvInMetaTerm mt

-- | Free LF variables in a meta context
lfFvInMetaContext :: MetaContext -> Set Text
lfFvInMetaContext MCxNil = mempty
lfFvInMetaContext (MCxTySnoc mc _ mt) = lfFvInMetaContext mc <> lfFvInMetaTerm mt
lfFvInMetaContext (MCxCxSnoc mc _) = lfFvInMetaContext mc
