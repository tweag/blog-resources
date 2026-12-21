{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLabels #-}

-- | Approach 4: "'Reason' in the user".
--
-- 'Event' stays flat as in "Close to the root", but the 'Reason' is carried by
-- the users that require it. The user/'Reason' dependency is therefore
-- enforced by a plain ADT, without any type-level machinery. The
-- 'Document'/user dependency is still left to the caller.
module ReasonInUser where

import Common
import GHC.Generics (Generic)
import Optics.Core

data User where
  AdminUser :: Admin -> Reason -> User
  MemberUser :: Member -> Reason -> User
  GuestUser :: Guest -> User
  deriving (Show, Eq)

data Event where
  Event ::
    { eTimestamp :: Timestamp,
      eDocument :: Document,
      eUser :: User
    } ->
    Event
  deriving (Show, Eq, Generic)

-- A single hand-written traversal, one level below the root.
rReasonAT :: AffineTraversal' Event Reason
rReasonAT =
  #eUser
    % atraversal
      ( \case
          AdminUser _ e -> Right e
          MemberUser _ e -> Right e
          o@(GuestUser _) -> Left o
      )
      ( \o e -> case o of
          AdminUser a _ -> AdminUser a e
          MemberUser m _ -> MemberUser m e
          GuestUser _ -> o
      )

-- Something to poke at. A 'Guest' cannot carry a 'Reason' here, but nothing stops
-- us from giving it a 'SecretDocument'.
example :: Event
example =
  Event
    { eTimestamp = Timestamp,
      eDocument = SecretDocument Secret,
      eUser = GuestUser Guest
    }
