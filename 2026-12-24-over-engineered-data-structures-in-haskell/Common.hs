-- | Shared stand-in domain types used by every approach.
--
-- 'Document' plays the role of a datatype coming from an external
-- dependency: approaches 1 and 5 have to redefine it, the others use it
-- as-is. Replace these with whatever you need.
module Common where

data Secret = Secret deriving (Show, Eq)

data Confidential = Confidential deriving (Show, Eq)

data Internal = Internal deriving (Show, Eq)

data Public = Public deriving (Show, Eq)

data Document where
  SecretDocument :: Secret -> Document
  ConfidentialDocument :: Confidential -> Document
  InternalDocument :: Internal -> Document
  PublicDocument :: Public -> Document
  deriving (Show, Eq)

data Admin = Admin deriving (Show, Eq)

data Member = Member deriving (Show, Eq)

data Guest = Guest deriving (Show, Eq)

data Reason = Reason deriving (Show, Eq)

data Timestamp = Timestamp deriving (Show, Eq)
