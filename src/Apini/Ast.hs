{-# LANGUAGE DuplicateRecordFields #-}
module Apini.Ast where

import           Data.Text (Text)

data Identifier
  = Identifier
    { originalName :: Text
    , currentName :: Text
    }
  deriving stock (Show, Eq)

newtype LfVariable = LfVariable { identifier :: Identifier }
  deriving stock (Show, Eq)

newtype LfConstant = LfConstant { identifier :: Identifier }
  deriving stock (Show, Eq)

newtype MetaVariable = MetaVariable { identifier :: Identifier }
  deriving stock (Show, Eq)

data LfKind where
  LKiType :: LfKind
  LKiPi :: LfVariable -> LfType -> LfKind -> LfKind
  deriving stock (Show)

data LfType where
  LTyApp :: LfConstant -> [LfTerm] -> LfType
  LTyPi :: LfVariable -> LfType -> LfType -> LfType
  deriving stock (Show)

data LfTerm where
  LTmAbs :: LfVariable -> LfTerm -> LfTerm
  LTmApp :: LfTerm -> LfTerm -> LfTerm
  LTmVar :: LfVariable -> LfTerm
  LTmConst :: LfConstant -> LfTerm
  LTmUnbox :: MetaTerm -> LfSubst -> LfTerm
  deriving stock (Show)

data LfContext where
  LCxNil :: LfContext
  LCxVar :: MetaVariable -> LfContext
  LCxSnoc :: LfContext -> LfVariable -> LfType -> LfContext
  deriving stock (Show)

data LfContextHat where
  LCHNil :: LfContextHat
  LCHVar :: MetaVariable -> LfContextHat
  LCHSnoc :: LfContextHat -> LfVariable -> LfContextHat
  deriving stock (Show, Eq)

data LfSubst where
  LSbNil :: LfSubst
  LSbWk :: LfContextHat -> LfSubst
  LSbSnoc :: LfSubst -> LfTerm -> LfSubst
  deriving stock (Show)

data LfSignature where
  LSgNil :: LfSignature
  LSgKiSnoc :: LfSignature -> LfConstant -> LfKind -> LfSignature
  LSgTySnoc :: LfSignature -> LfConstant -> LfType -> LfSignature

data CtxType where
  CTyGeneral :: LfContext -> LfType -> CtxType
  CTyVar :: LfContext -> LfType -> CtxType
  deriving stock (Show)

data CtxTerm where
  CTmGeneral :: LfContext -> LfTerm -> CtxTerm
  deriving stock (Show)

newtype Sort = Sort Integer
  deriving stock (Show)

data MetaTerm where
  MTmTyVar :: MetaVariable -> MetaTerm
  MTmTyBox :: CtxType -> MetaTerm
  MTmTyPi :: MetaVariable -> MetaTerm -> MetaTerm -> MetaTerm
  MTmCxPi :: MetaVariable -> MetaTerm -> MetaTerm
  MTmTmVar :: MetaVariable -> MetaTerm
  MTmTmBox :: CtxTerm -> MetaTerm
  MTmRec :: [MetaBranch] -> LfContext -> [MetaTerm] -> MetaTerm
  MTmAbs :: MetaVariable -> MetaTerm -> MetaTerm
  MTmApp :: MetaTerm -> MetaTerm -> MetaTerm
  deriving stock (Show)

data MetaBranch where
  MBrGeneral :: MetaContext -> MetaTerm -> MetaBranch
  deriving stock (Show)

data MetaContext where
  MCxNil :: MetaContext
  MCxTySnoc :: MetaContext -> MetaVariable -> MetaTerm -> MetaContext
  MCxCxSnoc :: MetaContext -> MetaVariable -> MetaContext
  deriving stock (Show)


