{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedLabels #-}

-- | Approach 2: "Close to the root".
--
-- Everything is lifted to the top of 'Event'. Neither the
-- 'Document'/user nor the user/'Reason' dependency is enforced by the types:
-- both must be checked by the caller.
module CloseToRoot where

import Common
import GHC.Generics (Generic)
import Optics.Core

data User where
  AdminUser :: Admin -> User
  MemberUser :: Member -> User
  GuestUser :: Guest -> User
  deriving (Show, Eq)

data Event where
  Event ::
    { eTimestamp :: Timestamp,
      eDocument :: Document,
      eUser :: User,
      eReason :: Maybe Reason
    } ->
    Event
  deriving (Show, Eq, Generic)

rReasonAT :: AffineTraversal' Event Reason
rReasonAT = #eReason % _Just

-- Something to poke at. Nothing stops you from writing a nonsensical value such
-- as a 'GuestUser' together with @Just Reason@; the type won't complain.
example :: Event
example =
  Event
    { eTimestamp = Timestamp,
      eDocument = InternalDocument Internal,
      eUser = GuestUser Guest,
      eReason = Just Reason
    }
