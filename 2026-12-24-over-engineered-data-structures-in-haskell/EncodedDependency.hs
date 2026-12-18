{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

-- | Approach 5: "Encoding the data dependencies in the types".
module EncodedDependency where

import Common hiding (Document (..))
import Data.Kind (Constraint, Type)
import GHC.TypeLits (ErrorMessage (..), TypeError)
import Optics.Core

data UserLabel where
  AdminLabel :: UserLabel
  MemberLabel :: UserLabel
  GuestLabel :: UserLabel

-- | 'Document' indexed by the list of users allowed to access it.
data Document :: [UserLabel] -> Type where
  SecretDocument :: Secret -> Document '[AdminLabel]
  ConfidentialDocument :: Confidential -> Document '[AdminLabel]
  InternalDocument :: Internal -> Document '[MemberLabel]
  PublicDocument :: Public -> Document '[MemberLabel, GuestLabel]

deriving instance Show (Document users)

deriving instance Eq (Document users)

type family (∈) (el :: a) (els :: [a]) :: Constraint where
  x ∈ (x ': xs) = ()
  x ∈ (y ': xs) = x ∈ xs
  x ∈ '[] = TypeError ('Text "This user is not allowed to access this document")

data User :: UserLabel -> Type where
  AdminUser :: Admin -> User AdminLabel
  MemberUser :: Member -> User MemberLabel
  GuestUser :: Guest -> User GuestLabel

deriving instance Show (User user)

deriving instance Eq (User user)

type family NeedReason (user :: UserLabel) :: Type where
  NeedReason GuestLabel = ()
  NeedReason _ = Reason

-- The record syntax is purely documentary here: GHC generates no selector for
-- a field whose type mentions an existential variable, and 'Generic' cannot be
-- derived either, so there are no @#rUser@-style labels to rely on.
data Event where
  Event ::
    forall user users.
    (user ∈ users) =>
    { rTimestamp :: Timestamp,
      rDocument :: Document users,
      rUser :: User user,
      rReason :: NeedReason user
    } ->
    Event

-- 'Show' and 'Eq' can neither be derived nor reached through a free constraint,
-- because 'NeedReason user' is a stuck type family as long as 'user' is the
-- hidden existential. We recover a concrete type by matching on the 'User'
-- witness, which refines 'user' and reduces 'NeedReason user' to '()' or
-- 'Reason'. The price is that both instances are written out by hand.

instance Show Event where
  show (Event m i o@(AdminUser _) e) = unwords ["Event", show m, show i, show o, show e]
  show (Event m i o@(MemberUser _) e) = unwords ["Event", show m, show i, show o, show e]
  show (Event m i o@(GuestUser _) e) = unwords ["Event", show m, show i, show o, show e]

instance Eq Event where
  Event m1 i1 o1 e1 == Event m2 i2 o2 e2 =
    m1 == m2 && sameDocument i1 i2 && sameUser
    where
      sameUser = case (o1, o2) of
        (AdminUser a1, AdminUser a2) -> a1 == a2 && e1 == e2
        (MemberUser a1, MemberUser a2) -> a1 == a2 && e1 == e2
        (GuestUser a1, GuestUser a2) -> a1 == a2
        _ -> False

-- | 'Eq' for 'Document' only compares values sharing the same index, whereas
-- two existential 'Event's may carry different ones.
sameDocument :: Document a -> Document b -> Bool
sameDocument (SecretDocument a) (SecretDocument b) = a == b
sameDocument (ConfidentialDocument a) (ConfidentialDocument b) = a == b
sameDocument (InternalDocument a) (InternalDocument b) = a == b
sameDocument (PublicDocument a) (PublicDocument b) = a == b
sameDocument _ _ = False

rReasonAT :: AffineTraversal' Event Reason
rReasonAT =
  atraversal
    ( \r@(Event _ _ o e) -> case o of
        AdminUser _ -> Right e
        MemberUser _ -> Right e
        GuestUser _ -> Left r
    )
    ( \r@(Event m i o _) e -> case o of
        AdminUser _ -> Event m i o e
        MemberUser _ -> Event m i o e
        GuestUser _ -> r
    )

example :: Event
example =
  Event
    { rTimestamp = Timestamp,
      rDocument = InternalDocument Internal,
      rUser = MemberUser Member,
      rReason = Reason
    }
