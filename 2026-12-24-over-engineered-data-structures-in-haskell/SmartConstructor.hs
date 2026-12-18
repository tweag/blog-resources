{-# LANGUAGE GADTs #-}

-- | Approach 3: "Close to the root, behind a smart constructor".
--
-- Same flat 'Event' as in "CloseToRoot", but its constructor is not exported:
-- the only way to build one is through one smart constructor per admissible
-- case. Read-only accessors are exported, and so is an optic preserving the
-- invariants. Note that this is a convenience, not a real answer: the type itself
-- still admits the impossible cases, which functions working on it must handle.
module SmartConstructor
  ( Event,
    rTimestamp,
    rDocument,
    rUser,
    rReason,
    mkAdminSecret,
    mkAdminConfidential,
    mkMemberInternal,
    mkMemberPublic,
    mkGuestPublic,
    rReasonAT,
    example,
  )
where

import CloseToRoot (User (..))
import Common
import Optics.Core

data Event where
  Event ::
    { rTimestamp :: Timestamp,
      rDocument :: Document,
      rUser :: User,
      rReason :: Maybe Reason
    } ->
    Event
  deriving (Show, Eq)

-- | One smart constructor per admissible combination of 'User' and 'Document'.
-- Each one takes exactly what its case needs, so there is nothing left to check
-- at runtime, and no 'Maybe' in the result.
mkAdminSecret :: Timestamp -> Admin -> Secret -> Reason -> Event
mkAdminSecret t a d r = Event t (SecretDocument d) (AdminUser a) (Just r)

mkAdminConfidential :: Timestamp -> Admin -> Confidential -> Reason -> Event
mkAdminConfidential t a d r = Event t (ConfidentialDocument d) (AdminUser a) (Just r)

mkMemberInternal :: Timestamp -> Member -> Internal -> Reason -> Event
mkMemberInternal t m d r = Event t (InternalDocument d) (MemberUser m) (Just r)

mkMemberPublic :: Timestamp -> Member -> Public -> Reason -> Event
mkMemberPublic t m d r = Event t (PublicDocument d) (MemberUser m) (Just r)

mkGuestPublic :: Timestamp -> Guest -> Public -> Event
mkGuestPublic t g d = Event t (PublicDocument d) (GuestUser g) Nothing

-- | Only ever replaces a 'Reason' that is already there, so the invariants hold.
rReasonAT :: AffineTraversal' Event Reason
rReasonAT =
  atraversal
    (\r -> maybe (Left r) Right (rReason r))
    (\r e -> maybe r (const r {rReason = Just e}) (rReason r))

example :: Event
example = mkGuestPublic Timestamp Guest Public
