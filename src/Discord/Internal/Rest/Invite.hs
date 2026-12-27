{-# LANGUAGE GADTs #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Provides actions for Channel API interactions
module Discord.Internal.Rest.Invite
  ( InviteRequest(..)
  , GetInviteOpts(..)
  ) where

import Network.HTTP.Req ((/:))
import qualified Network.HTTP.Req as R
import qualified Data.Text as T
import Data.Default (Default, def)

import Discord.Internal.Rest.Prelude
import Discord.Internal.Types

instance Request (InviteRequest a) where
  majorRoute = inviteMajorRoute
  jsonRequest = inviteJsonRequest

-- | Options for `GetInviteDetailed` requests
--
-- See <https://discord.com/developers/docs/resources/invite#get-invite>
data GetInviteOpts = GetInviteOpts
  { -- | Whether to include the approximate member counts
    getInviteOptsWithCounts :: Bool
  , -- | The scheduled event to include with the invite
    getInviteOptsScheduledEventId :: Maybe ScheduledEventId
  } deriving (Show, Read, Eq, Ord)

instance Default GetInviteOpts where
  def = GetInviteOpts False Nothing

-- | Data constructor for requests. See <https://discord.com/developers/docs/resources/ API>
data InviteRequest a where
  -- | Get invite for given code
  GetInvite :: T.Text -> InviteRequest Invite
  -- | Get invite for given code, with its member counts or a scheduled event
  GetInviteDetailed :: T.Text -> GetInviteOpts -> InviteRequest Invite
  -- | Delete invite by code
  DeleteInvite :: T.Text -> InviteRequest Invite

inviteMajorRoute :: InviteRequest a -> String
inviteMajorRoute c = case c of
  (GetInvite _) ->     "invite "
  (GetInviteDetailed _ _) -> "invite "
  (DeleteInvite _) ->  "invite "

invite :: R.Url 'R.Https
invite = baseUrl /: "invites"

inviteJsonRequest :: InviteRequest r -> JsonRequest
inviteJsonRequest c = case c of
  (GetInvite g) -> Get (invite R./: g) mempty
  (GetInviteDetailed g (GetInviteOpts counts event)) ->
      let options = "with_counts" R.=: counts
                 <> maybe mempty (("guild_scheduled_event_id" R.=:) . show) event
      in Get (invite R./: g) options
  (DeleteInvite g) -> Delete (invite R./: g) mempty
