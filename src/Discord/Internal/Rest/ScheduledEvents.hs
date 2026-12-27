{-# LANGUAGE GADTs #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Provides actions for Scheduled Event API
module Discord.Internal.Rest.ScheduledEvents
    ( ScheduledEventRequest(..)
    , ScheduledEventUsersTiming(..)

    , maxScheduledEventUsersRequestNumber
    ) where
import           Data.Aeson                     ( ToJSON(toJSON) )
import           Discord.Internal.Rest.Prelude  ( JsonRequest(..)
                                                , Request
                                                    ( jsonRequest
                                                    , majorRoute
                                                    )
                                                , baseUrl
                                                )
import           Discord.Internal.Types.Prelude ( GuildId
                                                , ScheduledEventId
                                                , UserId
                                                )
import           Discord.Internal.Types.ScheduledEvents
                                                ( CreateScheduledEventData
                                                , ModifyScheduledEventData
                                                , ScheduledEvent
                                                , ScheduledEventUser
                                                )
import qualified Network.HTTP.Req              as R
import           Network.HTTP.Req               ( (/:), (/~) )

-- | Data constructor for requests.
-- See <https://discord.com/developers/docs/resources/guild-scheduled-event>
data ScheduledEventRequest a where
  -- | Gets all the Scheduled Events of a Guild, with the number of users subscribed to each
  ListScheduledEvents    ::GuildId
                         -> ScheduledEventRequest [ScheduledEvent]
  -- | Creates a new ScheduledEvent
  CreateScheduledEvent   ::GuildId
                         -> CreateScheduledEventData
                         -> ScheduledEventRequest ScheduledEvent
  -- | Gets the information about an Event, with the number of users subscribed to it
  GetScheduledEvent      ::GuildId
                         -> ScheduledEventId
                         -> ScheduledEventRequest ScheduledEvent
  -- | Modifies a Scheduled Event's information
  ModifyScheduledEvent   ::GuildId
                         -> ScheduledEventId
                         -> ModifyScheduledEventData
                         -> ScheduledEventRequest ScheduledEvent
  -- | Delete a ScheduledEvent
  DeleteScheduledEvent   ::GuildId
                         -> ScheduledEventId
                         -> ScheduledEventRequest ()
  -- | Gets the Users that subscribed to the event, with their guild member data, at most
  --   `maxScheduledEventUsersRequestNumber` per request and in ascending order of user id. To read
  --   every user, request again with 'AfterScheduledEventUser' set to the last user of the previous
  --   page.
  GetScheduledEventUsers ::GuildId
                         -> ScheduledEventId
                         -> (Int, ScheduledEventUsersTiming)
                         -> ScheduledEventRequest [ScheduledEventUser]

-- | Data constructor for `GetScheduledEventUsers` requests.
--
-- See <https://discord.com/developers/docs/resources/guild-scheduled-event#get-guild-scheduled-event-users>
data ScheduledEventUsersTiming = BeforeScheduledEventUser UserId
                               | AfterScheduledEventUser UserId
                               | FirstScheduledEventUsers
  deriving (Show, Read, Eq, Ord)

-- | The maximum number of users you can get in one `GetScheduledEventUsers` request, 100. See the
-- @limit@ query parameter at <https://discord.com/developers/docs/resources/guild-scheduled-event#get-guild-scheduled-event-users>.
maxScheduledEventUsersRequestNumber :: Int
maxScheduledEventUsersRequestNumber = 100

sevEndpoint :: GuildId -> R.Url 'R.Https
sevEndpoint gid = baseUrl /: "guilds" /~ gid /: "scheduled-events"

scheduledEventUsersTimingToQuery :: ScheduledEventUsersTiming -> R.Option 'R.Https
scheduledEventUsersTimingToQuery t = case t of
  (BeforeScheduledEventUser snow) -> "before" R.=: show snow
  (AfterScheduledEventUser snow) -> "after" R.=: show snow
  FirstScheduledEventUsers -> mempty

instance Request (ScheduledEventRequest a) where
    majorRoute = const "scheduledEvent"
    jsonRequest rq = case rq of
        ListScheduledEvents gid  -> Get (sevEndpoint gid) withUserCount
        GetScheduledEvent gid ev -> Get (sevEndpoint gid /~ ev) withUserCount
        CreateScheduledEvent gid ev ->
            Post (sevEndpoint gid) (pure $ R.ReqBodyJson $ toJSON ev) mempty
        ModifyScheduledEvent gid evi ev -> Patch
            (sevEndpoint gid /~ evi)
            (pure $ R.ReqBodyJson $ toJSON ev)
            mempty
        DeleteScheduledEvent gid evi -> Delete (sevEndpoint gid /~ evi) mempty
        GetScheduledEventUsers gid evi (n, timing) ->
            let n' = max 1 (min maxScheduledEventUsersRequestNumber n)
                options =
                    "limit" R.=: n'
                        <> "with_member" R.=: True
                        <> scheduledEventUsersTimingToQuery timing
            in  Get (sevEndpoint gid /~ evi /: "users") options
      where
        withUserCount :: R.Option 'R.Https
        withUserCount = "with_user_count" R.=: True
