{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLabels #-}

-- | Approach 1: "'Document' by user".
--
-- 'Document' has one constructor per kind of user, each carrying the kinds
-- of documents that user may access.
module DocumentByUser where

import Common hiding (Document (..))
import GHC.Generics (Generic)
import Optics.Core

data Document where
  AdminDocument :: Admin -> Reason -> Either Secret Confidential -> Document
  MemberDocument :: Member -> Reason -> Either Internal Public -> Document
  GuestDocument :: Guest -> Public -> Document
  deriving (Show, Eq)

data Event where
  Event ::
    { rTimestamp :: Timestamp,
      rDocument :: Document
    } ->
    Event
  deriving (Show, Eq, Generic)

-- The label optic down to 'Document' is clean, but reaching into it still
-- means matching every constructor by hand.
rReasonAT :: AffineTraversal' Event Reason
rReasonAT =
  #rDocument
    % atraversal
      ( \case
          AdminDocument _ e _ -> Right e
          MemberDocument _ e _ -> Right e
          p -> Left p
      )
      ( flip $ \e -> \case
          AdminDocument a _ c -> AdminDocument a e c
          MemberDocument m _ c -> MemberDocument m e c
          p -> p
      )

-- Something to poke at.
example :: Event
example =
  Event
    { rTimestamp = Timestamp,
      rDocument = AdminDocument Admin Reason (Left Secret)
    }
